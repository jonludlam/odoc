(** Build a set of packages, compiling independent packages in parallel. *)

val compile_package : Odoc_unit.pkg -> unit
(** Compile one package: its libraries, each after the libraries it requires,
    and then its pages. This is what {!all} does for each package. Voodoo mode
    does it on its own, since ocaml-docs-ci gives that mode one package per job,
    and earlier jobs compiled the dependencies. *)

val all :
  html_dir:Fpath.t ->
  remaps:(string * string) list ->
  generate_json:bool ->
  warnings_tags:string list ->
  Odoc_unit.pkg list ->
  unit
(** Build the packages: compile each, then link and render it.

    A package is compiled once every package it depends on
    ({!Odoc_unit.pkg.deps}) is ready, and independent packages are built in
    parallel. Within a package, each library is compiled once, after the
    package's libraries among its transitive dependencies
    ({!Odoc_unit.lib.lib_includes}).

    A package with doc deps ({!Odoc_unit.pkg.doc_deps}) is split as on
    ocaml.org: it is compiled first, then its doc deps are compiled, and finally
    it is linked. A split package is ready once compiled; other packages are
    ready once linked and rendered.

    Unnamed packages (such as the top-level index) are built last. Fails before
    building anything if the package dependency graph contains a cycle. *)
