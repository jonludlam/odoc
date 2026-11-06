The driver in opam mode, on three packages installed in a switch. [opam] is
a stand-in that answers the commands the driver runs, for a switch in
[sw]. The driver reads the rest from the switch: the opam file of each
package, and the record of the files each one installed.

[pc] has a library [pc] with a module [C], and a page whose reference
[{!A.t}] points to [pa]. [pa] has a library [pa] with a module [A], which
uses [pc]. [pb] has a library [pb] with a module [B], which uses [pa]. So
[pa] depends on [pc], and [pb] on [pa]. [pc]'s documentation references [pa]
in its [odoc-config.sexp] and [x-extra-doc-deps] (like [eio] referencing
[eio_main]).

  $ cat src/pc/opam
  opam-version: "2.0"
  depends: [ "ocaml" "conf-thing" {os = "linux" & with-dev-setup} ]
  x-extra-doc-deps: [ "pa" ]
  $ cat src/pc/odoc-config.sexp
  (packages pa)
  $ cat src/pc/index.mld
  {0 pc}
  
  [pc] is used by {!A.t}.

The packages are compiled, then installed in the switch [sw] as opam
would. [install p] puts [p]'s files below [sw/lib/p] and [sw/doc/p], its opam
file below [.opam-switch/packages], and the record of the files it installed
in [.opam-switch/install/p.changes], which the driver reads to tell which
package a library belongs to.

  $ (cd src/pc && ocamlc -bin-annot -c c.mli c.ml && ocamlc -a -o c.cma c.cmo)
  $ (cd src/pa && ocamlc -bin-annot -I ../pc -c a.mli a.ml && ocamlc -a -o a.cma a.cmo)
  $ (cd src/pu && ocamlc -bin-annot -c u.mli u.ml && ocamlc -a -o u.cma u.cmo)
  $ (cd src/pb && ocamlc -bin-annot -I ../pa -I ../pc -c b.mli b.ml && ocamlc -a -o b.cma b.cmo)
  $ install () {
  >   p=$1; l=sw/lib/$p; d=sw/doc/$p
  >   mkdir -p $l $d/odoc-pages sw/.opam-switch/packages/$p.1.0 sw/.opam-switch/install
  >   [ -f src/$p/META ] && cp src/$p/META $l/ && cp src/$p/*.cm* src/$p/*.mli $l/ 2>/dev/null
  >   cp src/$p/opam sw/.opam-switch/packages/$p.1.0/opam
  >   [ -f src/$p/index.mld ] && cp src/$p/index.mld $d/odoc-pages/
  >   [ -f src/$p/odoc-config.sexp ] && cp src/$p/odoc-config.sexp $d/
  >   { echo 'opam-version: "2.0"'; echo 'added: ['
  >     (cd sw && find lib/$p doc/$p -type d | sed 's/.*/  "&" {"D"}/'
  >      find lib/$p doc/$p -type f | sed 's/.*/  "&" {"F:S0T0."}/')
  >     echo ']'; } > sw/.opam-switch/install/$p.changes
  > }
  $ for p in pc pa pb pm pu pg; do install $p; done
The switch is the one opam's environment selects, as [opam env] sets it.

  $ export FAKE_PREFIX=$PWD/sw OPAM_SWITCH_PREFIX=$PWD/sw PATH=$PWD/bin:$PATH
  $ mkdir bin && cp fake-opam bin/opam

There is no findlib configuration in the switch, so the driver sets findlib
up itself, with the switch's [lib] on its path. [OCAMLPATH], which dune sets
to its own install tree, is unset, so that only the switch is seen. The standard library is the
compiler's, which no package of this switch documents. Its directory below
[_odoc] is made empty instead, as an earlier run would have left it. The
compiler is outside the switch, so that directory is the standard library's
absolute path, [ocamlc -where], below [_odoc].

  $ export OCAMLFIND_CONF=$PWD/no-findlib.conf
  $ unset OCAMLPATH
  $ mkdir -p _odoc$(ocamlc -where) _odoc3$(ocamlc -where)

Case 1. Documenting [pb] should document what it depends on, [pa] and
[pc]. It should give no warning: [{!A.t}] should resolve, and every link should
be given the libraries its units recorded (D6).

A warning, or a package missing from the list, would be wrong.

  $ odoc_driver --odoc-dir _odoc --html-dir _html pb 2>&1 | grep -v '^\(Deciding\|Performing\|Starting\|Documentation\)' || true
  $ ls -d _html/p*
  _html/pa
  _html/pb
  _html/pc
  $ grep -o 'href="[^"]*A[^"]*"' _html/pc/index.html
  href="../pa/pa/A/index.html#type-t"

Case 2 (D1, D2). [B] should record its own library and the closure of what
it requires: [pa], [pb], [pc] and [stdlib].

  $ odoc_print _odoc/lib/pb/b.odoc | jq -c .libraries
  ["pa","pb","pc","stdlib"]

Case 3. Documenting [pc] alone should document [pa] too: [pc]'s opam file
names it in [x-extra-doc-deps], so ocaml-docs-ci installs it for [pc]'s
documentation, after [pc] is compiled and before [pc] is linked. So
[{!A.t}] should resolve here as well.

A warning that [A] is not found, or no [pa] in the list, would be wrong.

  $ odoc_driver --odoc-dir _odoc3 --html-dir _html3 pc 2>&1 | grep -v '^\(Deciding\|Performing\|Starting\|Documentation\)' || true
  $ ls -d _html3/p*
  _html3/pa
  _html3/pc
  $ grep -o 'href="[^"]*A[^"]*"' _html3/pc/index.html || true
  href="../pa/pa/A/index.html#type-t"

Case 4. A package's [odoc-config.sexp] may name a package that its opam
file lists neither as a dependency nor as a doc dep. ocaml-docs-ci does not
install that package for its documentation, and the driver does not wait
for it, so references into it may resolve in one build and not in another.
The same holds for a package whose library the config names. [pa]'s
config names the package [pz] and the library [pu], of the package [pu].
Documenting [pa] should warn about both.

No warning, or a warning for one only, would be wrong.

  $ cat src/pa/odoc-config.sexp
  (packages pz)
  (libraries pu)
  $ odoc_driver --odoc-dir _odoc5 --html-dir _html5 pa 2>&1 | grep -i 'odoc-config'
  odoc_driver: [WARNING] Package pa's odoc-config.sexp names pz, which is neither among its opam dependencies, direct or not, nor in its x-extra-doc-deps
  odoc_driver: [WARNING] Package pa's odoc-config.sexp names library pu, of pu, which is neither among its opam dependencies, direct or not, nor in its x-extra-doc-deps

Case 4b. A package's [odoc-config.sexp] may name a package that its opam
file depends on, but whose libraries none of its own libraries require.
[pg] has no library, and a page with the reference [{!A.t}]; its config
names [pa], and its opam file depends on [pa]. So documenting [pg] should
link it after [pa] is compiled, and [{!A.t}] should resolve.

A warning that [A] is not found, or no link to [pa]'s [A], would be wrong.

  $ cat src/pg/opam src/pg/odoc-config.sexp src/pg/index.mld
  opam-version: "2.0"
  depends: [ "pa" ]
  (packages pa)
  {0 pg}
  
  See {!A.t}.
  $ mkdir -p _odoc4b$(ocamlc -where)
  $ odoc_driver --odoc-dir _odoc4b --html-dir _html4b pg 2>&1 | grep -v '^\(Deciding\|Performing\|Starting\|Documentation\)' || true
  $ grep -o 'href="[^"]*A[^"]*"' _html4b/pg/index.html || true
  href="../pa/pa/A/index.html#type-t"

Case 5. A library may have no modules, as the compatibility libraries
[seq] and [bytes] have none. [pm] is such a package: it installs a META and
nothing else. Voodoo mode writes a page for the library, which says it has
no modules, and the standard build should too.

No [pm] directory under the package directory would be wrong.

  $ mkdir -p _odoc6$(ocamlc -where)
  $ odoc_driver --odoc-dir _odoc6 --html-dir _html6 pm 2>&1 | grep -v '^\(Deciding\|Performing\|Starting\|Documentation\)' || true
  $ ls _html6/pm
  index.html
  pm
  sherlodoc_db.js
  sidebar.json
  status.json

Case 6. A directory may hold an archive that no library of its META
declares, as the compiler's [ocamldoc] directory holds [odoc_info.cma].
Voodoo mode documents its modules, as a library named after the archive,
and the standard build should too. [pu]'s META declares no archive, and its
directory holds [u.cma].

No [u] directory, or [U] missing from it, would be wrong.

  $ mkdir -p _odoc7$(ocamlc -where)
  $ odoc_driver --odoc-dir _odoc7 --html-dir _html7 pu 2>&1 | grep -v '^\(Deciding\|Performing\|Starting\|Documentation\)' || true
  $ ls _html7/pu/u 2>&1
  U
  index.html

Case 7. The switch documented should be the one the environment selects,
as under [opam exec --switch], even when opam's default switch is another
and the driver was built in another. Here opam's default is [other], which
is empty, and [OCAMLFIND_CONF] is unset, so findlib's default configuration
would be that of the switch the driver was built in. Documenting [pc]
should document [pc] and [pa], with [pc]'s library, as in case 3.

An error, a missing package, or no [pc] directory under the package
directory would be wrong.

  $ mkdir -p _odoc8$(ocamlc -where)
  $ (unset OCAMLFIND_CONF; FAKE_DEFAULT=other odoc_driver --odoc-dir _odoc8 --html-dir _html8 pc 2>&1) | grep -v '^\(Deciding\|Performing\|Starting\|Documentation\)' || true
  odoc_driver: [ERROR] Error: Unknown/uninstalled packages: ["pc"]
  $ ls -d _html8/p*
  ls: _html8/p*: No such file or directory
  [1]
  $ ls _html8/pc/pc
  ls: _html8/pc/pc: No such file or directory
  [1]

Case 8. A switch may keep findlib's configuration in [etc] rather than
[lib], and findlib looks in [etc] first. The driver should read it, as in
case 7, and not set findlib up by hand, nor read the configuration of the
switch it was built in.

A log line saying findlib was set up by hand, or no [pc] directory under the
package directory, would be wrong.

  $ mkdir -p sw/etc _odoc9$(ocamlc -where)
  $ printf 'path="%s:%s"\ndestdir="%s"\n' $PWD/sw/lib $(ocamlc -where) $PWD/sw/lib > sw/etc/findlib.conf
  $ (unset OCAMLFIND_CONF; odoc_driver -v --odoc-dir _odoc9 --html-dir _html9 pc 2>&1) | grep 'by hand' || true
  $ ls -d _html9/p*
  _html9/pa
  _html9/pc
  $ ls _html9/pc/pc
  ls: _html9/pc/pc: No such file or directory
  [1]

Case 9. With [--remap], only the packages asked for are rendered. Links into
the others point at ocaml.org, so the driver should write nothing of theirs
but its [status.json]: no index, sidebar or search database. Documenting
[pb] with [--remap] should render [pb] only.

An index, sidebar or search database below [pa] or [pc] would be wrong.

  $ mkdir -p _odoc10$(ocamlc -where)
  $ odoc_driver --remap --odoc-dir _odoc10 --html-dir _html10 pb 2>&1 | grep -v '^\(Deciding\|Performing\|Starting\|Documentation\)' || true
  $ ls _html10/pa _html10/pb _html10/pc
  _html10/pa:
  status.json
  
  _html10/pb:
  index.html
  pb
  sherlodoc_db.js
  sidebar.json
  status.json
  
  _html10/pc:
  status.json

Case 10. A package may install files into another package's directory: [pv]
puts [v.cmi] in [pc]'s. The driver then finds [pc]'s library among [pv]'s
too, and warns that both provide it. [pc] should still be built once, by
[pc], so documenting both should compile [C] once.

[C] compiled twice would be wrong: the two packages would write the same
files at the same time.

  $ (cd src/pv && ocamlc -bin-annot -c v.mli v.ml)
  $ mkdir -p sw/.opam-switch/packages/pv.1.0 && cp src/pv/opam sw/.opam-switch/packages/pv.1.0/opam
  $ cp src/pv/v.cmi src/pv/v.cmti src/pv/v.mli sw/lib/pc/
  $ printf 'opam-version: "2.0"\nadded: [\n  "lib/pc/v.cmi" {"F:S0T0."}\n  "lib/pc/v.cmti" {"F:S0T0."}\n  "lib/pc/v.mli" {"F:S0T0."}\n]\n' > sw/.opam-switch/install/pv.changes
  $ mkdir -p _odoc11$(ocamlc -where)
  $ odoc_driver -v --odoc-dir _odoc11 --html-dir _html11 pc pv 2>&1 | grep -c 'Executing: .*odoc compile .*/c\.cmti'
  1
