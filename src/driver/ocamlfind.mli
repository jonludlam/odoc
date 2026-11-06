(** Queries over findlib for the libraries installed in the target switch.

    A library here is a findlib package, e.g. [fmt] or [tyxml.functor]. Findlib
    is initialised from the switch's [findlib.conf], or manually if none exists,
    so results reflect the switch being documented. *)

val add_path : Fpath.t -> unit
(** Search a directory before the configured ones. Voodoo mode adds the
    directories that hold the METAs of the package it documents. Must be called
    before any other query. *)

val ocaml_stdlib : unit -> string
(** The compiler's library directory as seen by findlib, resolved by
    [directory = "+"] in META files. *)

val libraries_of_meta : Fpath.t -> string list
(** The libraries a [META] file defines, as findlib reads it: the library named
    after the file, [<name>/META] or [META.<name>], and its sub-libraries.
    Private libraries are left out. *)

val all : unit -> string list
(** Every library findlib knows. *)

val get_dir : string -> (Fpath.t, [> `Msg of string ]) result
(** The directory a library's objects are installed in. An error for a library
    that is not installed. *)

val archives : string -> string list
(** The archive files of a library, for example [["fmt.cma"; "fmt.cmxa"]]. A
    library with no archive is either virtual or an alias for the libraries it
    requires. *)

val direct_deps : string -> (Util.StringSet.t, [> `Msg of string ]) result
(** The libraries a library requires directly: its [META] [requires] field under
    the [ppx_driver] predicate, plus [stdlib]. The field is read as written, so
    a requirement on a library that is not installed is kept. An error for a
    library that is not installed. *)
