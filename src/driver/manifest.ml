open Sexplib0

type lib = { name : string; dir : Fpath.t; requires : string list }
type t = { file : Fpath.t; libs : lib list }

let file_name = "libraries.sexp"

let v ~odoc_dir ~pkg libs =
  { file = Fpath.(odoc_dir / "doc" / pkg / file_name); libs }

let sexp_of_lib { name; dir; requires } =
  Sexp.List
    [
      Atom name;
      List [ Atom "dir"; Atom (Fpath.to_string dir) ];
      List (Atom "requires" :: List.map (fun r -> Sexp.Atom r) requires);
    ]

let lib_of_sexp = function
  | Sexp.List
      [
        Atom name;
        List [ Atom "dir"; Atom dir ];
        List (Atom "requires" :: requires);
      ] -> (
      match Fpath.of_string dir with
      | Ok dir ->
          Some
            {
              name;
              dir;
              requires =
                List.filter_map
                  (function Sexp.Atom r -> Some r | List _ -> None)
                  requires;
            }
      | Error _ -> None)
  | _ -> None

let write t =
  let sexp = Sexp.List (Atom "libraries" :: List.map sexp_of_lib t.libs) in
  match
    Result.bind
      (Bos.OS.Dir.create (Fpath.parent t.file))
      (fun _ -> Bos.OS.File.write t.file (Sexp.to_string_hum sexp ^ "\n"))
  with
  | Ok () -> ()
  | Error (`Msg msg) ->
      Logs.err (fun m -> m "Error writing %a: %s" Fpath.pp t.file msg)

let read file =
  match Bos.OS.File.read file with
  | Error (`Msg msg) ->
      Logs.debug (fun m -> m "No manifest %a: %s" Fpath.pp file msg);
      []
  | Ok s -> (
      match Sexplib.Sexp.of_string s with
      | Sexp.List (Atom "libraries" :: libs) -> List.filter_map lib_of_sexp libs
      | _ | (exception (Failure _ | Sexplib.Sexp.Parse_error _)) ->
          Logs.warn (fun m -> m "Ignoring %a: not a manifest" Fpath.pp file);
          [])

let read_all ~odoc_dir =
  match Bos.OS.Dir.contents Fpath.(odoc_dir / "doc") with
  | Error _ -> []
  | Ok dirs ->
      (* Sorted, so that the first manifest to list a library is the same in
         every run. *)
      List.sort Fpath.compare dirs
      |> List.concat_map (fun dir ->
             let pkg = Fpath.basename dir in
             List.map (fun lib -> (pkg, lib)) (read Fpath.(dir / file_name)))
