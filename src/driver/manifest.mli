(** The libraries of a package that a run compiled, written where a later run
    can find them.

    A later run may link a package that refers to this one, in a switch where
    this one is not installed: ocaml-docs-ci links a package after compiling, in
    other runs, the packages its [odoc-config.sexp] names, and installs only its
    output. Findlib does not know those libraries there, and the layout does not
    name them, since a directory can hold several libraries. So the driver
    writes, after compiling a package, [<odoc-dir>/doc/<pkg>/libraries.sexp]:

    {v
    (libraries
     (mtime (dir lib/mtime/) (requires stdlib))
     (mtime.clock (dir lib/mtime/clock/) (requires mtime stdlib)))
    v}

    Each directory is relative to the odoc directory. *)

type lib = {
  name : string;
  dir : Fpath.t;  (** Of its [.odoc] files, relative to the odoc directory. *)
  requires : string list;  (** As its META declares them. *)
}

type t = { file : Fpath.t; libs : lib list }
(** A package's manifest, and the file it is written to. *)

val v : odoc_dir:Fpath.t -> pkg:string -> lib list -> t

val write : t -> unit

val read_all : odoc_dir:Fpath.t -> (string * lib) list
(** Every library a manifest below [odoc_dir] lists, with its package. *)
