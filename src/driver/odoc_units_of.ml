open Odoc_unit

type indices_style = Voodoo | Normal of { toplevel_content : string option }

(* Everything known about libraries and packages: those being built, any
   other that is installed ({!Installed}), and, failing that, any that an
   earlier run compiled and listed in a manifest ({!Manifest}), and the layout
   convention (see [Odoc_unit.lib_obj_dir]). Paths are absolute. *)
type known = {
  installed : Installed.t;
  odoc_root : Fpath.t;  (** the odoc directory *)
  packages : Util.StringSet.t;  (** the packages being built *)
  building : Util.StringSet.t;  (** the libraries being built *)
  lib_dir : string -> Fpath.t option;
      (** library -> directory of its [.odoc] files *)
  lib_pkg : string -> string option;  (** library -> package providing it *)
  requires : string -> Util.StringSet.t;  (** direct META requires *)
  manifest_libs : string -> Util.StringSet.t;
      (** package -> the libraries its manifest lists *)
  in_manifest : string -> bool;
      (** listed in a manifest, so documented, or with no modules *)
}

let known ~installed ~odoc_dir (pkgs : Packages.t list) =
  let own =
    List.fold_left
      (fun acc (pkg : Packages.t) ->
        List.fold_left
          (fun acc (lib : Packages.libty) ->
            (* The first package to claim a name keeps it, as in [libs_of],
               so that a name means one directory (D7). *)
            if Util.StringMap.mem lib.lib_name acc then acc
            else Util.StringMap.add lib.lib_name (pkg, lib) acc)
          acc pkg.libraries)
      Util.StringMap.empty pkgs
  in
  let building =
    Util.StringMap.fold
      (fun l _ acc -> Util.StringSet.add l acc)
      own Util.StringSet.empty
  in
  let packages =
    List.fold_left
      (fun acc (p : Packages.t) -> Util.StringSet.add p.name acc)
      Util.StringSet.empty pkgs
  in
  let own_or f g lib =
    match Util.StringMap.find_opt lib own with
    | Some (pkg, l) -> f pkg l
    | None -> g lib
  in
  let manifests =
    lazy
      (List.fold_left
         (fun acc (pkg, (l : Manifest.lib)) ->
           if Util.StringMap.mem l.name acc then acc
           else Util.StringMap.add l.name (pkg, l) acc)
         Util.StringMap.empty
         (Manifest.read_all ~odoc_dir))
  in
  let manifest lib = Util.StringMap.find_opt lib (Lazy.force manifests) in
  let lib_dir =
    own_or
      (fun _ l -> Some Fpath.(odoc_dir // lib_obj_dir l))
      (fun lib ->
        match Installed.find installed lib with
        | Some l ->
            Some
              Fpath.(
                odoc_dir
                // Packages.Lib.rel_dir ~roots:(Installed.roots installed) l.dir)
        | None ->
            Option.map
              (fun (_, (m : Manifest.lib)) -> Fpath.(odoc_dir // m.dir))
              (manifest lib))
  in
  let lib_pkg =
    own_or
      (fun (pkg : Packages.t) _ -> Some pkg.name)
      (fun lib ->
        match Installed.package installed lib with
        | Some p -> Some p
        | None -> Option.map fst (manifest lib))
  in
  let requires =
    own_or
      (fun _ (l : Packages.libty) -> l.lib_deps)
      (fun lib ->
        match (Installed.find installed lib, manifest lib) with
        | None, Some (_, m) -> Util.StringSet.of_list m.requires
        | _ -> Installed.requires installed lib)
  in
  let manifest_libs p =
    Util.StringMap.fold
      (fun name (p', _) acc ->
        if p' = p then Util.StringSet.add name acc else acc)
      (Lazy.force manifests) Util.StringSet.empty
  in
  {
    installed;
    odoc_root = odoc_dir;
    packages;
    building;
    lib_dir;
    lib_pkg;
    requires;
    manifest_libs;
    in_manifest = (fun lib -> Option.is_some (manifest lib));
  }

(* Where a package's pages are, by convention. *)
let pkg_pages_dir known name = Fpath.(known.odoc_root / "doc" / name)

(* Context for constructing odoc units: known libraries and packages, output
   directories, and whether unselected packages are remapped. *)
type ctx = {
  known : known;
  dirs : dirs;
  remap : bool;
  selected : Util.StringSet.t;
}

(* The packages the run was asked for, rather than pulled in as
   dependencies. Their warnings are reported and their pages rendered. *)
let selected ctx (pkg : Packages.t) = Util.StringSet.mem pkg.name ctx.selected

(* Walk [names] and, transitively, the dependencies of any library that does
   not satisfy [keep], collecting those that do. A dropped library is replaced
   by its dependencies, which is how aliases are resolved ([num] forwards to
   [num.core], [threads.posix] to [threads]). *)
let close known ~keep names =
  let rec go seen acc = function
    | [] -> acc
    | l :: todo when Util.StringSet.mem l seen -> go seen acc todo
    | l :: todo ->
        let seen = Util.StringSet.add l seen in
        if keep l then go seen (Util.StringSet.add l acc) todo
        else go seen acc (Util.StringSet.elements (known.requires l) @ todo)
  in
  go Util.StringSet.empty Util.StringSet.empty (Util.StringSet.elements names)

(* The libraries a list of requires actually names, among those we know the
   directory of. *)
let resolve known names =
  close known ~keep:(fun l -> Option.is_some (known.lib_dir l)) names

(* A library and its transitive dependencies: what it requires and, in turn,
   what those require. This is what the compiler saw when building it. *)
let with_transitive_deps known lib =
  let rec go acc = function
    | [] -> acc
    | l :: todo when Util.StringSet.mem l acc -> go acc todo
    | l :: todo ->
        let deps = resolve known (known.requires l) in
        go (Util.StringSet.add l acc) (Util.StringSet.elements deps @ todo)
  in
  go Util.StringSet.empty [ lib ]

(* Each library with the directory of its [.odoc] files, for [-L]. [odoc
   compile] writes the names into the units, so that a later [odoc link]
   resolving into a unit knows which libraries it could see. *)
let named_dirs_of known libs =
  Util.StringSet.fold
    (fun l acc ->
      match known.lib_dir l with Some d -> (l, d) :: acc | None -> acc)
    libs []
  |> List.sort_uniq compare

(* A library with no modules of its own: either one with no archive (e.g.
   [seq], [bytes], or aliases such as [threads.posix] and [mtime.clock.os]),
   or one whose installed directory contains no [.cmi] files (e.g.
   [stdlib-shims]). Since nothing documents it, its [.odoc] directory may never
   exist, but a unit compiled against it still records it and any link reading
   that unit needs it in [-L] (D6). *)
let without_modules known lib =
  match Installed.find known.installed lib with
  | None -> false
  | Some { archives = []; dir; _ } ->
      (* A META may point a library at a directory that is not installed. *)
      Bos.OS.Dir.exists dir = Ok true
  | Some { dir; _ } -> (
      match Bos.OS.Dir.contents ~rel:true dir with
      | Ok files -> not (List.exists (Fpath.has_ext ".cmi") files)
      | Error _ -> false)

let built_or_building ~building name dir =
  Util.StringSet.mem name building || Bos.OS.Dir.exists dir = Ok true

(* Libraries to pass via [-L] for [libs]: each library and its transitive
   dependencies, keeping those being built in this run, already built on disk,
   without modules, or listed in a manifest from an earlier run. Any other
   library forwards to its dependencies (e.g. an alias like [threads.posix]
   forwarding to [threads], or an installed but undocumented library like
   [findlib.internal] contributing nothing). Both compilation and linking use
   this function so every library recorded at compile time is also passed at
   link time (D1, D6 in doc/scope_model.mld). *)
let documented known libs =
  Util.StringSet.fold
    (fun lib acc -> Util.StringSet.union (with_transitive_deps known lib) acc)
    libs Util.StringSet.empty
  |> close known ~keep:(fun l ->
         match known.lib_dir l with
         | Some dir ->
             built_or_building ~building:known.building l dir
             || without_modules known l || known.in_manifest l
         | None -> false)

(* The reference scope of a package, shared by all its units. [-L] is each of
   its own libraries and each library its [odoc-config.sexp] names, directly or
   through a named package, all with their transitive dependencies: a page's
   reference can reach a unit of any of those libraries, and linking it needs
   every library that unit recorded (D6 in doc/scope_model.mld). [-P] is the
   package itself, the packages providing those libraries, and the packages
   named in the config file. *)
let scope_of known (pkg : Packages.t) : scope =
  let { Global_config.deps = { packages = cfg_pkgs; libraries = cfg_libs } } =
    pkg.config
  in
  (* The libraries of a package the config names: those this run builds, or,
     for a package an earlier run built (voodoo mode builds one package per
     run), those its installed files hold, or its manifest lists when it is
     not installed. *)
  let libs_of_pkg p =
    let in_run =
      Util.StringSet.filter
        (fun lib -> known.lib_pkg lib = Some p)
        known.building
    in
    if Util.StringSet.mem p known.packages then in_run
    else
      Util.StringSet.union in_run
        (Util.StringSet.union
           (Util.StringSet.of_list
              (Installed.libs_of_package known.installed p))
           (known.manifest_libs p))
  in
  let named =
    List.fold_left
      (fun acc (lib : Packages.libty) -> Util.StringSet.add lib.lib_name acc)
      (Util.StringSet.of_list cfg_libs)
      pkg.libraries
  in
  let named =
    List.fold_left
      (fun acc p -> Util.StringSet.union (libs_of_pkg p) acc)
      named cfg_pkgs
  in
  let libs = documented known named in
  let pkgs =
    Util.StringSet.fold
      (fun lib acc ->
        match known.lib_pkg lib with
        | Some p -> Util.StringSet.add p acc
        | None -> acc)
      libs
      (Util.StringSet.add pkg.name (Util.StringSet.of_list cfg_pkgs))
  in
  let lib_roots = named_dirs_of known libs in
  let page_roots =
    Util.StringSet.fold
      (fun p acc ->
        let dir = pkg_pages_dir known p in
        if built_or_building ~building:known.packages p dir then (p, dir) :: acc
        else acc)
      pkgs []
  in
  { page_roots; lib_roots }

(* The driver writes no pages of its own for a package it only remaps. *)
let writes_pages ctx (pkg : Packages.t) = (not ctx.remap) || selected ctx pkg

let index_of ~dirs (pkg : Packages.t) : index =
  {
    index_file = Fpath.(dirs.index_dir / pkg.name / Odoc.index_filename);
    sidebar_file = Fpath.(dirs.index_dir / pkg.name / Odoc.sidebar_filename);
    html_dir = doc_dir pkg;
  }

(* [rel_dir] is the unit's parent id, which fixes its identifier and URL.
   [obj_dir] is where its [.odoc]/[.odocl] files go; for modules this is the
   library's mirrored object directory, for pages it is [rel_dir]. *)
let make_unit ctx ~name ~kind ~rel_dir ~obj_dir ~input_file ~enable_warnings
    ~to_output ~stash_input : _ t =
  let to_output = to_output || not ctx.remap in
  (* If we haven't got active remapping, we output everything *)
  let ( // ) = Fpath.( // ) in
  let ( / ) = Fpath.( / ) in
  let name = String.uncapitalize_ascii name in
  (* odoc uncapitalises the output filename *)
  let odoc_file = ctx.dirs.odoc_dir // obj_dir / (name ^ ".odoc") in
  let odocl_file = ctx.dirs.odocl_dir // obj_dir / (name ^ ".odocl") in
  let input_copy =
    if stash_input then Some (ctx.dirs.odoc_dir // obj_dir / (name ^ ".cmti"))
    else None
  in
  {
    parent_id = Odoc.Id.of_fpath rel_dir;
    input_file;
    input_copy;
    odoc_file;
    odocl_file;
    kind;
    to_output;
    enable_warnings;
  }

let of_intf ctx (pkg : Packages.t) (lib : Packages.libty)
    (m : Packages.modulety) : intf t =
  let intf = m.m_intf in
  let kind =
    `Intf { hidden = m.m_hidden; hash = intf.mif_hash; deps = intf.mif_deps }
  in
  let name = intf.mif_path |> Fpath.rem_ext |> Fpath.basename in
  make_unit ctx ~name ~kind ~rel_dir:(lib_dir pkg lib)
    ~obj_dir:(lib_obj_dir lib) ~input_file:intf.mif_path
    ~enable_warnings:(selected ctx pkg) ~to_output:(selected ctx pkg)
    ~stash_input:(lib.archive_name = None)

let of_impl ctx (pkg : Packages.t) lib (impl : Packages.impl) : impl t option =
  match impl.mip_src_info with
  | None -> None
  | Some { src_path } ->
      let src_id =
        Fpath.(src_lib_dir pkg lib / filename src_path) |> Odoc.Id.of_fpath
      in
      (* odoc looks an implementation up by its module's name uncapitalised,
         and [make_unit] uncapitalises only the first letter, here [i]. *)
      let name =
        "impl-"
        ^ (impl.mip_path |> Fpath.rem_ext |> Fpath.basename
         |> String.uncapitalize_ascii)
      in
      Some
        (make_unit ctx ~name
           ~kind:(`Impl { src_id; src_path })
           ~rel_dir:(lib_dir pkg lib) ~obj_dir:(lib_obj_dir lib)
           ~input_file:impl.mip_path ~enable_warnings:false
           ~to_output:(selected ctx pkg) ~stash_input:false)

let of_lib ctx (pkg : Packages.t) (lib : Packages.libty) : Odoc_unit.lib =
  let units =
    List.concat_map
      (fun (m : Packages.modulety) ->
        let i = of_intf ctx pkg lib m in
        let impl = Option.bind m.m_impl (of_impl ctx pkg lib) in
        (i :> module_unit) :: (Option.to_list impl :> module_unit list))
      lib.modules
  in
  let lib_includes =
    named_dirs_of ctx.known
      (documented ctx.known (Util.StringSet.singleton lib.lib_name))
  in
  let page =
    if writes_pages ctx pkg then
      Some (Landing_pages.library ~dirs:ctx.dirs ~pkg lib)
    else None
  in
  {
    lib_name = lib.lib_name;
    pkgname = Some pkg.name;
    lib_includes;
    units;
    page;
  }

(* Every library of the run. A library name is a findlib name, so one package
   provides it. Two that claim the same name are a broken switch: keep the
   first, as findlib does, and say so. *)
let libs_of ctx (pkgs : Packages.t list) =
  List.fold_left
    (fun acc (pkg : Packages.t) ->
      List.fold_left
        (fun acc (lib : Packages.libty) ->
          match Util.StringMap.find_opt lib.lib_name acc with
          | Some (other : Odoc_unit.lib) ->
              Logs.warn (fun m ->
                  m "Library '%s' is provided by both '%s' and '%s'"
                    lib.lib_name
                    (Option.value ~default:"" other.pkgname)
                    pkg.name);
              acc
          | None -> Util.StringMap.add lib.lib_name (of_lib ctx pkg lib) acc)
        acc pkg.libraries)
    Util.StringMap.empty pkgs

(* A page of the package's documentation: the parent id follows its path below
   the doc directory, and so does the file. *)
let of_doc ctx (pkg : Packages.t) ~kind ~name ~rel_path ~file ~enable_warnings
    ~to_output =
  let rel_dir = Fpath.(doc_dir pkg // parent rel_path |> normalize) in
  make_unit ctx ~name ~kind ~rel_dir ~obj_dir:(page_obj_dir pkg rel_dir)
    ~input_file:file ~enable_warnings ~to_output ~stash_input:false

let of_mld ctx (pkg : Packages.t) (mld : Packages.mld) : mld t =
  of_doc ctx pkg ~kind:`Mld
    ~name:("page-" ^ (mld.mld_path |> Fpath.rem_ext |> Fpath.basename))
    ~rel_path:mld.mld_rel_path ~file:mld.mld_path
    ~enable_warnings:(selected ctx pkg) ~to_output:(selected ctx pkg)

let of_md ctx (pkg : Packages.t) (md : Packages.md) : md t option =
  if Fpath.has_ext ".md" md.md_path then
    Some
      (of_doc ctx pkg ~kind:`Md
         ~name:("page-" ^ (md.md_path |> Fpath.rem_ext |> Fpath.basename))
         ~rel_path:md.md_rel_path ~file:md.md_path
         ~enable_warnings:(selected ctx pkg) ~to_output:(selected ctx pkg))
  else (
    Logs.debug (fun m ->
        m "Skipping non-markdown doc file %a" Fpath.pp md.md_path);
    None)

let of_asset ctx (pkg : Packages.t) (asset : Packages.asset) : asset t =
  of_doc ctx pkg ~kind:`Asset
    ~name:("asset-" ^ Fpath.basename asset.asset_path)
    ~rel_path:asset.asset_rel_path ~file:asset.asset_path ~enable_warnings:false
    ~to_output:true

(* The landing pages the driver writes for a package: one for the package
   (unless it ships its own index.mld) and one for the sources. The page of a
   library is made with the library, in [of_lib], since it lists the library's
   modules. *)
let landing_pages ctx (pkg : Packages.t) : mld t list =
  if not (writes_pages ctx pkg) then []
  else
    let has_index_page =
      List.exists
        (fun (mld : Packages.mld) ->
          Fpath.equal (Fpath.normalize mld.mld_rel_path) (Fpath.v "index.mld"))
        pkg.mlds
    in
    let has_sources =
      List.exists
        (fun (lib : Packages.libty) ->
          List.exists
            (fun (m : Packages.modulety) ->
              match m.m_impl with
              | Some { mip_src_info = Some _; _ } -> true
              | _ -> false)
            lib.modules)
        pkg.libraries
    in
    (if has_index_page then []
     else [ Landing_pages.package ~dirs:ctx.dirs ~pkg ])
    @ if has_sources then [ Landing_pages.src ~dirs:ctx.dirs ~pkg ] else []

(* The libraries of a package that a later run, in which it is not installed,
   may need to name with [-L]: those whose [.odoc] directory this package
   fills, and those with no modules, such as an alias of one of its libraries
   or a library like [seq]. A unit records them although some own no [.odoc]
   file: [compiler-libs.native-toplevel] shares [compiler-libs.toplevel]'s
   directory. So these are what [documented] keeps once the package is
   built. A library with modules in a directory nothing fills, such as
   [findlib.internal], is left out. *)
let manifest_of known (pkg : Packages.t) (libs : Odoc_unit.lib list) =
  let norm d = Fpath.(normalize (to_dir_path d)) in
  let filled =
    List.filter_map
      (fun (lib : Packages.libty) ->
        if
          lib.modules <> []
          && List.exists
               (fun (l : Odoc_unit.lib) -> l.lib_name = lib.lib_name)
               libs
        then Option.map norm (known.lib_dir lib.lib_name)
        else None)
      pkg.libraries
    |> Fpath.Set.of_list
  in
  Util.StringSet.of_list
    (List.map (fun (l : Packages.libty) -> l.lib_name) pkg.libraries
    @ Installed.libs_of_package known.installed pkg.name)
  |> Util.StringSet.elements
  |> List.filter_map (fun name ->
         match known.lib_dir name with
         | Some dir
           when Fpath.Set.mem (norm dir) filled || without_modules known name ->
             Option.map
               (fun dir ->
                 {
                   Manifest.name;
                   dir;
                   requires = Util.StringSet.elements (known.requires name);
                 })
               (Fpath.rem_prefix known.odoc_root dir)
         | _ -> None)
  |> Manifest.v ~odoc_dir:known.odoc_root ~pkg:pkg.name

let of_package ctx libs (pkg : Packages.t) : Odoc_unit.pkg =
  (* A library another package also claims is built by the one [libs_of]
     kept, and only by it. *)
  let libs =
    List.filter_map
      (fun (lib : Packages.libty) ->
        match Util.StringMap.find_opt lib.lib_name libs with
        | Some (l : Odoc_unit.lib) when l.pkgname = Some pkg.name -> Some l
        | _ -> None)
      pkg.libraries
  in
  let pages =
    (landing_pages ctx pkg :> page list)
    @ (List.map (of_mld ctx pkg) pkg.mlds :> page list)
    @ (List.filter_map (of_md ctx pkg) pkg.other_docs :> page list)
    @ (List.map (of_asset ctx pkg) pkg.assets :> page list)
  in
  let p : Odoc_unit.pkg =
    {
      pkgname = Some pkg.name;
      scope = scope_of ctx.known pkg;
      index = None;
      libs;
      pages;
      deps =
        List.concat_map
          (fun (l : Odoc_unit.lib) ->
            List.filter_map (fun (n, _) -> ctx.known.lib_pkg n) l.lib_includes)
          libs
        |> List.filter (( <> ) pkg.name)
        |> List.sort_uniq String.compare;
      doc_deps = pkg.doc_deps;
      manifest = Some (manifest_of ctx.known pkg libs);
    }
  in
  (* The index, sidebar and search database serve the package's rendered
     pages, so a package that renders none, as one remapped with [--remap],
     has none. *)
  if List.exists Odoc_unit.is_output (Odoc_unit.all_units p) then
    { p with index = Some (index_of ~dirs:ctx.dirs pkg) }
  else p

(* The top-level index belongs to no package; its scope is every package and
   library we know of. *)
let toplevel known (pkgs : Packages.t list) (page : mld t) : Odoc_unit.pkg =
  let scope =
    {
      page_roots =
        List.map
          (fun (p : Packages.t) -> (p.name, pkg_pages_dir known p.name))
          pkgs;
      lib_roots = named_dirs_of known known.building;
    }
  in
  {
    pkgname = None;
    scope;
    index = None;
    libs = [];
    pages = [ (page :> page) ];
    deps = [];
    doc_deps = [];
    manifest = None;
  }

let packages ~installed ~dirs ~remap ~selected ~indices_style
    (pkgs : Packages.t list) : pkg list =
  let known = known ~installed ~odoc_dir:dirs.odoc_dir pkgs in
  let ctx = { known; dirs; remap; selected } in
  let libs = libs_of ctx pkgs in
  let built = List.map (of_package ctx libs) pkgs in
  match indices_style with
  | Normal { toplevel_content = None } ->
      built
      @ [
          toplevel known pkgs
            (Landing_pages.package_list ~dirs ~remap ~selected pkgs);
        ]
  | Normal { toplevel_content = Some content } ->
      let content ppf = Format.fprintf ppf "%s" content in
      let page =
        Landing_pages.make_index ~dirs ~rel_dir:(Fpath.v "./")
          ~obj_dir:(Fpath.v "./") ~enable_warnings:true ~content
      in
      built @ [ toplevel known pkgs page ]
  | Voodoo -> built
