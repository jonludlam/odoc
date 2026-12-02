The driver's side of the library scope (doc/scope_model.mld, section 2). The
spec makes assumptions about the driver; this test runs [odoc_driver_voodoo]
on two small packages and checks them.

[pc] has a library [pc] with a module [C]. It also has a library [pc.alias]
with no archive that requires [pc] (like [threads.posix] requiring
[threads]), and a library [pc.user] with a module [U] whose [val x : C.t]
uses [pc]; its META requires [pc.alias]. [pd] has a library [pd] with no
modules (like the compatibility libraries [seq] and [bytes]). [pa] has a
library [pa] with a module [A] whose [type t = C.t] uses [pc]; its META
requires [pc] and [pd].
[pb] has a library [pb] with a module [B] whose [val w : A.t] uses [pa];
its META requires [pa]. [pb] also has a page, [index.mld], with the
references [{!B.w}] and [{!A.t}].

  $ cat src/pb/META
  version = "1.0"
  requires = "pa"
  archive(byte) = "b.cma"
  $ cat src/pb/b.mli
  (** The module [B] of library [pb], which uses [pa]. *)
  
  val w : A.t
  $ cat src/pb/index.mld
  {0 pb}
  
  See {!B.w} and {!A.t}.

The packages are built as opam would install them. The voodoo driver reads
each package from [prep/universes/<universe>/<package>/<version>], as
ocaml.org's builder lays it out. It finds the libraries a package requires
with findlib, so they are also installed in a dune-style install tree, which
[OCAMLPATH] names; the driver takes a library's [.odoc] directory from where
it is installed below that tree, as it would below an opam switch.

  $ (cd src/pc && ocamlc -bin-annot -c c.mli c.ml && ocamlc -a -o c.cma c.cmo)
  $ (cd src/pc/user && ocamlc -bin-annot -I .. -c u.mli u.ml && ocamlc -a -o u.cma u.cmo)
  $ (cd src/pa && ocamlc -bin-annot -I ../pc -c a.mli a.ml && ocamlc -a -o a.cma a.cmo)
  $ (cd src/pe && ocamlc -bin-annot -I ../pc -c e.mli e.ml && ocamlc -a -o e.cma e.cmo)
  $ (cd src/pb && ocamlc -bin-annot -I ../pa -I ../pc -c b.mli b.ml && ocamlc -a -o b.cma b.cmo)
  $ for p in pd pc pa pb pe; do
  >   l=prep/universes/u/$p/1.0/lib/$p
  >   mkdir -p $l && cp -RL src/$p/* $l/ && rm -f $l/*.cmo $l/*/*.cmo $l/*.mld
  >   mkdir -p inst/_build/install/default/lib && cp -RL $l inst/_build/install/default/lib/
  > done
  $ mkdir -p prep/universes/u/pb/1.0/doc/pb/odoc-pages
  $ cp src/pb/index.mld prep/universes/u/pb/1.0/doc/pb/odoc-pages/
  $ export OCAMLPATH=$(pwd)/inst/_build/install/default/lib

The driver documents one package per run, dependencies first. The
standard library, which every library is compiled against, would be
documented by an earlier run for the package [ocaml]. Nothing here uses it,
so its directory is made empty instead.

  $ mkdir -p _odoc/lib/ocaml
  $ odoc_driver_voodoo --odoc-dir _odoc pd

Case 1 (D6). At the link of a unit, every library the unit recorded should
be given with [-L]. [U] recorded [pc.alias]: it was compiled against it.
[pc.alias] has no modules, and no [.odoc] directory of its own: its
directory is [pc]'s, which is built in the same run. So documenting [pc]
should give no warning that a library is missing.

A "Library pc.alias ... is not given with -L" warning would be wrong.

  $ odoc_driver_voodoo --odoc-dir _odoc pc

Case 1b. A package's occurrence table should count each use in its
implementations once. [pc.user]'s directory is below [pc]'s, and [U]'s
implementation uses [C.t] once:

  $ cat src/pc/user/u.ml
  let x : C.t = 0

So [C.t] should be used directly once. Twice would be wrong: [U] counted
once for [pc]'s directory and again for [pc.user]'s.

  $ occurrences_print _odoc/u/u/pc/1.0/occurrences-all.odoc-occurrences | sort
  C was used directly 0 times and indirectly 1 times
  C.t was used directly 1 times and indirectly 0 times

  $ odoc_driver_voodoo --odoc-dir _odoc pa

Case 2 (D6). At the link of a unit or a page, every library of each unit
whose paths are resolved should be given with [-L]. [pb]'s page has
references that reach [B] and [A], so its link should be given the
libraries they recorded, [pc] and [pd] among them, and documenting [pb]
should give no warning that a library is missing. [pd] has no modules, but
[A] still recorded it: it was compiled against it.

A "Library ... is not given with -L" warning would be wrong.

  $ odoc_driver_voodoo --odoc-dir _odoc pb

Case 3 (D1, D2). A unit records the libraries it was compiled with: its own,
and the closure of what that library requires. So [B] should record [pa], [pb],
[pc] and [pd], and [stdlib].

A list without [pa], [pc] or [pd] would be wrong.

  $ odoc_print _odoc/lib/pb/b.odoc | jq -c .libraries
  ["pa","pb","pc","pd","stdlib"]

Case 4 (D1). [pe]'s META has two [requires]: [pc], and, under the predicate
[-ppx_driver], [pd]. The second is the form a ppx rewriter uses for what a
program that runs it needs, as [ppx_deriving.show] does. The compiler reads
a library's META under [ppx_driver], so the stanza does not apply: [E] was
compiled against [pc] alone. So [E] should record [pc], [pe] and [stdlib].

A list with [pd] and not [pc] would be wrong, and so would a warning that
[C] is not found.

  $ cat src/pe/META
  version = "1.0"
  requires = "pc"
  requires(-ppx_driver) = "pd"
  archive(byte) = "e.cma"
  $ odoc_driver_voodoo --odoc-dir _odoc pe
  $ odoc_print _odoc/lib/pe/e.odoc | jq -c .libraries
  ["pc","pe","stdlib"]

Case 5. ocaml-docs-ci documents a package in a switch holding only its
dependencies, and a switch of dune-only packages has no ocamlfind, so no
findlib configuration. The driver should find the same libraries without
one, here those that [OCAMLPATH] names. So a run with no configuration
should give no warning, and [B] should record the same libraries as in
case 3.

A warning, or a list differing from case 3, would be wrong.

  $ export OCAMLFIND_CONF=$PWD/no-findlib.conf
  $ mkdir -p _odoc2/lib/ocaml
  $ for p in pd pc pa pb; do odoc_driver_voodoo --odoc-dir _odoc2 $p; done
  $ odoc_print _odoc2/lib/pb/b.odoc | jq -c .libraries
  ["pa","pb","pc","pd","stdlib"]

Case 6. A library may be installed in the compiler's library directory (like
the standard library, [unix], and [threads]), with [directory = "+"] in its
META. [ps] is such a package, with a module [S]: [S] is in [lib/ocaml],
and its META is in [lib/ocaml/ps]. Findlib resolves [+] to the compiler's
standard library directory (here [CAMLLIB]), which is the installed copy
rather than the voodoo-prep copy. The driver should document the prepared
copy and write [S]'s [.odoc] file under [lib/ocaml], where dependent
packages expect it.

An [.odoc] file anywhere else, or none, would be wrong.

  $ (cd src/ps && ocamlc -bin-annot -c s.mli s.ml && ocamlc -a -o s.cma s.cmo)
  $ for root in prep/universes/u/ps/1.0 inst/_build/install/default; do
  >   mkdir -p $root/lib/ocaml/ps && cp src/ps/s.cm* src/ps/s.mli $root/lib/ocaml/ && cp src/ps/META $root/lib/ocaml/ps/
  > done
  $ CAMLLIB=$PWD/inst/_build/install/default/lib/ocaml odoc_driver_voodoo --odoc-dir _odoc6 ps
  $ find _odoc6 -name 's.odoc'
  _odoc6/lib/ocaml/s.odoc

Case 7. A package's [odoc-config.sexp] may name a package it does not
depend on, as eio's names eio_main, so that its pages can refer to it.
ocaml-docs-ci links the package after that one is compiled. [pg] has only a
page, which refers to [{!E.y}], and its config names [pe], compiled in
case 4. [pe]'s libraries should be in [pg]'s scope, so the reference should
resolve, with no warning.

A warning that [E] is not found would be wrong.

  $ mkdir -p prep/universes/u/pg/1.0/doc/pg/odoc-pages
  $ printf '{0 pg}\n\nSee {!E.y}.\n' > prep/universes/u/pg/1.0/doc/pg/odoc-pages/index.mld
  $ printf '(packages pe)\n' > prep/universes/u/pg/1.0/doc/pg/odoc-config.sexp
  $ odoc_driver_voodoo --odoc-dir _odoc --html-dir _html pg

Case 8. Two libraries may claim one archive, by its name without the
extension: [compiler-libs.toplevel] has [ocamltoplevel.cma], and
[compiler-libs.native-toplevel] has [ocamltoplevel.cmxa]. A module of that
archive belongs to one of them, and every mode should pick the same one,
whatever order it lists the libraries in. [pi]'s META gives [i.cma] to
[pi] and [i.cmxa] to [pi.native]. [I] should be documented in [pi], the
library with the bytecode archive.

[I] in [pi.native] would be wrong.

  $ cat src/pi/META
  version = "1.0"
  archive(byte) = "i.cma"
  package "native" (
    archive(native) = "i.cmxa"
  )
  $ (cd src/pi && ocamlc -bin-annot -c i.mli i.ml && ocamlc -a -o i.cma i.cmo)
  $ mkdir -p prep/universes/u/pi/1.0/lib/pi && cp src/pi/META src/pi/i.cm* src/pi/i.mli prep/universes/u/pi/1.0/lib/pi/
  $ odoc_driver_voodoo --odoc-dir _odoc --html-dir _html pi
  $ ls _html/u/u/pi/1.0/doc | grep '^pi'
  pi

Case 9. A toplevel add-on declares its archive for the toplevel only, as
[num-top] does: [archive(byte,toploop)]. [pt] is such a package. Its
library should be found by its META, and documented as [pt], not named
after its archive.

A library called [t_top] would be wrong.

  $ cat src/pt/META
  version = "1.0"
  archive(byte,toploop) = "t_top.cma"
  $ (cd src/pt && ocamlc -bin-annot -c t.mli t.ml && ocamlc -a -o t_top.cma t.cmo)
  $ mkdir -p prep/universes/u/pt/1.0/lib/pt && cp src/pt/META src/pt/t.cm* src/pt/t_top.cma src/pt/t.mli prep/universes/u/pt/1.0/lib/pt/
  $ odoc_driver_voodoo --odoc-dir _odoc --html-dir _html pt
  $ ls _html/u/u/pt/1.0/doc | grep '^\(pt\|t_top\)$'
  pt

Case 10. A package that ships no [index.mld] gets a landing page from the
driver, as [pa] does. Each package's [page-index.odoc] should be in its own
pages directory, [doc/<pkg>], where [-P] points for that package.

A [doc/doc] directory would be wrong: every package without its own
[index.mld] would write the same file there.

  $ find _odoc/doc -maxdepth 2 -name page-index.odoc | sort
  _odoc/doc/pa/page-index.odoc
  _odoc/doc/pb/page-index.odoc
  _odoc/doc/pc/page-index.odoc
  _odoc/doc/pd/page-index.odoc
  _odoc/doc/pe/page-index.odoc
  _odoc/doc/pg/page-index.odoc
  _odoc/doc/pi/page-index.odoc
  _odoc/doc/pt/page-index.odoc

Case 11. ocaml-docs-ci documents the compiler in a switch with nothing else
installed, and findlib then has no copy of the compiler's METAs. Those are
in voodoo-prep's copy, below [lib/ocaml/<lib>], as [ps]'s is. The driver
should find them there. So [ps]'s library should be documented as [ps], with
[CAMLLIB] naming a directory with no METAs.

A library named after the archive, [s], would be wrong.

  $ mkdir -p emptycamllib
  $ CAMLLIB=$PWD/emptycamllib odoc_driver_voodoo --odoc-dir _odoc11 --html-dir _html11 ps
  $ ls _html11/u/u/ps/1.0/doc
  index.html
  index.html.json
  index.js
  ps
  sherlodoc_db.js
  sidebar.json

Case 12 (D1). A library may be installed but never documented, as
[findlib.internal] is when ocamlfind's documentation is not built. [pj]
requires [pf], which is installed and has a module, but [pf] has no [.odoc]
directory. A library with no units is left out of a unit's libraries, so [J]
should record [pj] and [stdlib] only, and the link should give no warning
that a library is missing. A warning that [F] is not found is right: [pf] is
not documented.

A list with [pf], or a warning that [pf] is not given with [-L], would be
wrong: compile and link would disagree about [pf].

  $ (cd src/pf && ocamlc -bin-annot -c f.mli f.ml && ocamlc -a -o f.cma f.cmo)
  $ (cd src/pj && ocamlc -bin-annot -I ../pf -c j.mli j.ml && ocamlc -a -o j.cma j.cmo)
  $ for p in pf pj; do
  >   mkdir -p inst/_build/install/default/lib/$p && cp src/$p/META src/$p/*.cm* src/$p/*.mli inst/_build/install/default/lib/$p/
  > done
  $ mkdir -p prep/universes/u/pj/1.0/lib/pj && cp src/pj/META src/pj/j.* prep/universes/u/pj/1.0/lib/pj/
  $ odoc_driver_voodoo --odoc-dir _odoc pj
  _odoc/lib/pj/j.odoc: File "_odoc/lib/pj/j.odoc":
  _odoc/lib/pj/j.odoc: Warning: Couldn't find the following modules:
  _odoc/lib/pj/j.odoc:   F
  _odoc/lib/pj/j.odoc: 
  $ odoc_print _odoc/lib/pj/j.odoc | jq -c .libraries
  ["pj","stdlib"]

Case 13. A module's files may be capitalised, as [Q.mli] and [Q.ml] are in
[pq]. odoc looks up an implementation by the module's name uncapitalised. So
the implementation should be in [impl-q.odoc], and [Q]'s page should link to
its source.

[impl-Q.odoc], or no source link, would be wrong.

  $ (cd src/pq && ocamlc -bin-annot -c Q.mli Q.ml && ocamlc -a -o q.cma Q.cmo)
  $ mkdir -p prep/universes/u/pq/1.0/lib/pq && cp src/pq/META src/pq/Q.* src/pq/q.cma prep/universes/u/pq/1.0/lib/pq/ && rm prep/universes/u/pq/1.0/lib/pq/Q.cmo
  $ odoc_driver_voodoo --odoc-dir _odoc --html-dir _html pq
  $ find _odoc/lib/pq -name '*.odoc' | sort
  _odoc/lib/pq/impl-q.odoc
  _odoc/lib/pq/q.odoc
  $ grep -c 'class="source_link"' _html/u/u/pq/1.0/doc/pq/Q/index.html
  1

Case 14. A package's library may have an alias with no archive of its own,
which shares the library's directory, as [pc.alias] does. [pw] has a library
[pw], an alias [pw.alias] of it, and [pw.user], in [user/], which requires
the alias. [pw]'s page refers to [{!/pw.alias/W.t}], a path through the
alias. The alias's directory is [pw]'s, below [lib/pw], so the reference
should resolve, with no warning.

A warning that [/pw.alias/W] is not found would be wrong: the alias would
have been given a directory below the prepared copy, where no [.odoc] file
is.

  $ cat src/pw/META
  version = "1.0"
  archive(byte) = "w.cma"
  package "alias" (
    requires = "pw"
  )
  package "user" (
    directory = "user"
    requires = "pw.alias"
    archive(byte) = "v.cma"
  )
  $ (cd src/pw && ocamlc -bin-annot -c w.mli w.ml && ocamlc -a -o w.cma w.cmo)
  $ (cd src/pw/user && ocamlc -bin-annot -I .. -c v.mli v.ml && ocamlc -a -o v.cma v.cmo)
  $ l=prep/universes/u/pw/1.0/lib/pw; mkdir -p $l/user && cp src/pw/META src/pw/w.* $l/ && cp src/pw/user/v.* $l/user/ && rm $l/*.cmo $l/user/*.cmo
  $ mkdir -p prep/universes/u/pw/1.0/doc/pw/odoc-pages && cp src/pw/index.mld prep/universes/u/pw/1.0/doc/pw/odoc-pages/
  $ odoc_driver_voodoo --odoc-dir _odoc pw

Case 15. ocaml-docs-ci links a package in a switch without the packages its
[odoc-config.sexp] names: they are compiled in other runs, and only their
output is there. [pk] is compiled, and is in neither the prepared nor the
installed files of [pn]'s run. [pn] has only a page, which refers to
[{!K.k}], and its config names [pk]. So [pk]'s library should be in [pn]'s
scope, and the reference should resolve, with no warning.

A warning that [K] is not found, or no link to [K], would be wrong.

  $ (cd src/pk && ocamlc -bin-annot -c k.mli k.ml && ocamlc -a -o k.cma k.cmo)
  $ mkdir -p prep/universes/u/pk/1.0/lib/pk && cp src/pk/META src/pk/k.* prep/universes/u/pk/1.0/lib/pk/ && rm prep/universes/u/pk/1.0/lib/pk/k.cmo
  $ odoc_driver_voodoo --odoc-dir _odoc pk

Compiling [pk] wrote a manifest of its libraries next to its pages, which is
how [pn]'s run should find [pk]'s library, its directory and what it requires:

  $ cat _odoc/doc/pk/libraries.sexp
  (libraries (pk (dir lib/pk/) (requires stdlib)))
  $ mkdir -p prep/universes/u/pn/1.0/doc/pn/odoc-pages
  $ printf '{0 pn}\n\nSee {!K.k}.\n' > prep/universes/u/pn/1.0/doc/pn/odoc-pages/index.mld
  $ printf '(packages pk)\n' > prep/universes/u/pn/1.0/doc/pn/odoc-config.sexp
  $ odoc_driver_voodoo --odoc-dir _odoc --html-dir _html pn
  $ grep -o 'href="[^"]*K[^"]*"' _html/u/u/pn/1.0/doc/index.html
  href="../../../pk/1.0/doc/pk/K/index.html#val-k"

Case 16. A later run may link against a package that is not installed, from
its manifest alone, as in case 15. Its units may have recorded libraries that
have no [.odoc] directory: an alias such as [pw.alias], which [V] recorded,
or a library with no modules, such as [pz]. [py]'s module [Y] was compiled
against [pz], which was installed then. [pr] has only a page, which refers to
[{!V.x}] and [{!Y.y}], and its config names [pw] and [py]. Neither they nor
[pz] are installed for [pr]'s run. Both references should resolve, and the
link should give no warning that a library is missing.

A warning that [pw.alias] or [pz] is not given with [-L] would be wrong.

  $ mkdir -p prep/universes/u/pz/1.0/lib/pz inst2/lib/pz && cp src/pz/META prep/universes/u/pz/1.0/lib/pz/ && cp src/pz/META inst2/lib/pz/
  $ OCAMLPATH=$OCAMLPATH:$PWD/inst2/lib odoc_driver_voodoo --odoc-dir _odoc pz
  $ (cd src/py && ocamlc -bin-annot -c y.mli y.ml && ocamlc -a -o y.cma y.cmo)
  $ l=prep/universes/u/py/1.0/lib/py; mkdir -p $l && cp src/py/META src/py/y.* $l/ && rm $l/y.cmo
  $ OCAMLPATH=$OCAMLPATH:$PWD/inst2/lib odoc_driver_voodoo --odoc-dir _odoc py
  $ odoc_print _odoc/lib/py/y.odoc | jq -c .libraries
  ["py","pz","stdlib"]

[pw]'s and [pz]'s manifests should list [pw.alias] and [pz], although
neither has a [.odoc] directory:

  $ cat _odoc/doc/pw/libraries.sexp _odoc/doc/pz/libraries.sexp
  (libraries (pw (dir lib/pw/) (requires stdlib))
   (pw.alias (dir lib/pw/) (requires pw stdlib))
   (pw.user (dir lib/pw/user/) (requires pw.alias stdlib)))
  (libraries (pz (dir lib/pz/) (requires stdlib)))
  $ mkdir -p prep/universes/u/pr/1.0/doc/pr/odoc-pages
  $ printf '{0 pr}\n\nSee {!V.x} and {!Y.y}.\n' > prep/universes/u/pr/1.0/doc/pr/odoc-pages/index.mld
  $ printf '(packages pw py)\n' > prep/universes/u/pr/1.0/doc/pr/odoc-config.sexp
  $ odoc_driver_voodoo --odoc-dir _odoc pr

Case 17. A library may share a directory with a documented one but own no
module of its own, as [pi.native] shares [pi]'s in case 8, and
[compiler-libs.native-toplevel] shares [compiler-libs.toplevel]'s. A unit
compiled against it records it, since its directory has [.odoc] files. [pl]
requires [pi.native], and was compiled with [pi] installed. [po] has only a
page, which refers to [{!L.l}], and its config names [pl]. Neither [pl] nor
[pi] is installed for [po]'s run. [pi]'s manifest should list [pi.native],
and [po]'s link should give no warning that a library is missing.

No [pi.native] in the manifest, or a warning that it is not given with
[-L], would be wrong.

  $ odoc_driver_voodoo --odoc-dir _odoc17 pi
  $ cat _odoc17/doc/pi/libraries.sexp
  (libraries (pi (dir lib/pi/) (requires stdlib))
   (pi.native (dir lib/pi/) (requires stdlib)))
  $ (cd src/pl && ocamlc -bin-annot -I ../pi -c l.mli l.ml && ocamlc -a -o l.cma l.cmo)
  $ l=prep/universes/u/pl/1.0/lib/pl; mkdir -p $l && cp src/pl/META src/pl/l.* $l/ && rm $l/l.cmo
  $ mkdir -p _odoc17/lib/ocaml
  $ i=inst/_build/install/default/lib/pi; mkdir -p $i && cp src/pi/META src/pi/i.cm* src/pi/i.mli $i/
  $ odoc_driver_voodoo --odoc-dir _odoc17 pl
  $ odoc_print _odoc17/lib/pl/l.odoc | jq -c .libraries
  ["pi.native","pl","stdlib"]
  $ rm -r inst/_build/install/default/lib/pi
  $ mkdir -p prep/universes/u/po/1.0/doc/po/odoc-pages
  $ printf '{0 po}\n\nSee {!L.l}.\n' > prep/universes/u/po/1.0/doc/po/odoc-pages/index.mld
  $ printf '(packages pl)\n' > prep/universes/u/po/1.0/doc/po/odoc-config.sexp
  $ odoc_driver_voodoo --odoc-dir _odoc17 po

Case 18. A META may declare a library in a directory that is not installed,
as [ph]'s [ph.extra] points at [../ph-extra]. Nothing can be documented
there, and a later run should not take [ph.extra] to be [ph]'s: another
package may provide it. So [ph]'s manifest should list [ph] alone.

[ph.extra] in the manifest would be wrong.

  $ (cd src/ph && ocamlc -bin-annot -c h.mli h.ml && ocamlc -a -o h.cma h.cmo)
  $ l=prep/universes/u/ph/1.0/lib/ph; mkdir -p $l && cp src/ph/META src/ph/h.* $l/ && rm $l/h.cmo
  $ odoc_driver_voodoo --odoc-dir _odoc ph
  $ cat _odoc/doc/ph/libraries.sexp
  (libraries (ph (dir lib/ph/) (requires stdlib)))
