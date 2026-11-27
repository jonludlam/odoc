A library's [.odoc] files may sit in a subdirectory of another library's
directory when a driver mirrors the switch layout (e.g. findlib puts [lwt]
in [lib/lwt] and [lwt.unix] in [lib/lwt/unix]). Here [p] is in [h/p] and
[p.sub] (which requires [p]) is in [h/p/sub]. The directories overlap, so
[odoc link] is called with [--custom-layout].

  $ cat p/p.mli
  type t
  $ cat sub/other.mli
  type t
  $ cat sub/sub.mli
  (** See {!//Other}. *)
  type t
  $ (cd p && ocamlc -bin-annot -c p.mli)
  $ (cd sub && ocamlc -bin-annot -I ../p -c other.mli sub.mli)
  $ odoc compile -o h/p/p.odoc --parent-id pkg/p -L p:h/p p/p.cmti
  $ odoc compile -o h/p/sub/other.odoc --parent-id pkg/sub -L p:h/p -L p.sub:h/p/sub sub/other.cmti
  $ odoc compile -o h/p/sub/sub.odoc --parent-id pkg/sub -L p:h/p -L p.sub:h/p/sub sub/sub.cmti

A unit belongs to the library with the deepest [-L] directory containing it:
[Sub] is in [p.sub], even though [h/p] also contains it. So [{!//Other}]
(a reference under the current library) should resolve to [Other] in
[p.sub] regardless of the order of [-L] options. A warning that [//Other]
is not found would be wrong: it would mean [Other] was looked up under
[h/p].

The reference is printed as [odoc_print] gives it: it should be
[`Resolved], to the root [Other] below the page [pkg/sub], [p.sub]'s parent
id. An unresolved one, printed as written ([`Any_path] with
[`TCurrentPackage]), would be wrong.

  $ odoc link --custom-layout -L p:h/p -L p.sub:h/p/sub h/p/sub/sub.odoc
  File "sub.mli", line 1, characters 8-18:
  Warning: Failed to resolve reference //Other Path '//Other' not found
  $ odoc_print h/p/sub/sub.odocl | jq -c '.. | objects | select(has("`Reference")) | .["`Reference"][0]'
  {"`Any_path":["`TCurrentPackage",["Other"]]}
  $ odoc link --custom-layout -L p.sub:h/p/sub -L p:h/p h/p/sub/sub.odoc
  $ odoc_print h/p/sub/sub.odocl | jq -c '.. | objects | select(has("`Reference")) | .["`Reference"][0]'
  {"`Resolved":{"`Identifier":{"`Root":[{"Some":{"`Page":[{"Some":{"`Page":["None","pkg"]}},"sub"]}},"Other"]}}}
