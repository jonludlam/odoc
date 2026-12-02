let json ~html_dir ~pkg ?(redirections = Hashtbl.create 0) () =
  let files =
    let lib_dir = Odoc_unit.pkg_dir pkg in
    let lib_dir = Fpath.( // ) html_dir lib_dir in
    let files =
      Bos.OS.Dir.fold_contents
        ~elements:(`Sat (fun x -> Ok (Fpath.has_ext "html" x)))
        (fun path acc ->
          `String
            (Fpath.to_string (Fpath.rem_prefix lib_dir path |> Option.get))
          :: acc)
        [] lib_dir
      |> function
      | Ok e -> e
      | Error (`Msg err) ->
          Logs.err (fun m ->
              m "Got an error while collecting files for status.json: %s" err);
          []
    in
    `List files
  in
  let name = `String pkg.Packages.name in
  let version = `String pkg.Packages.version in
  let failed = `Bool false in
  let redirections =
    Hashtbl.fold
      (fun old_path new_path acc ->
        `Assoc
          [
            ("old_path", `String (Fpath.to_string old_path));
            ("new_path", `String (Fpath.to_string new_path));
          ]
        :: acc)
      redirections []
  in
  let redirections = `List redirections in
  `Assoc
    [
      ("name", name);
      ("version", version);
      ("files", files);
      ("failed", failed);
      ("redirections", redirections);
    ]

let file ~html_dir ~pkg ?(redirections = Hashtbl.create 0) () =
  let dir = Fpath.(html_dir // Odoc_unit.pkg_dir pkg) in
  (* A package that renders nothing, as one remapped with [--remap], has no
     directory yet. *)
  let result =
    Result.bind (Bos.OS.Dir.create dir) (fun _ ->
        let json = json ~html_dir ~pkg ~redirections () in
        let json = Yojson.Safe.pretty_to_string json in
        Bos.OS.File.write Fpath.(dir / "status.json") json)
  in
  match result with
  | Ok () -> ()
  | Error (`Msg msg) ->
      Logs.err (fun m ->
          m "Error when generating status.json for %s: %s" pkg.name msg)
