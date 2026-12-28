module Names = Manifest.Name.Map

type package = { directory : Path.t; name : Manifest.Name.t }
type t = { root : Path.t; packages : package Names.t; current : package option }

type error =
  | Not_in_a_package of Path.t
  | Invalid_manifest of { path : Path.t; reason : Manifest.error }
  | No_members of { workspace : Path.t }
  | Member_not_found of { workspace : Path.t; member : Path.t }
  | Invalid_member_name of { workspace : Path.t; member : Path.t }
  | Member_is_a_workspace of { workspace : Path.t; member : Path.t }
  | Same_name of {
      workspace : Path.t;
      name : Manifest.Name.t;
      first : Path.t;
      second : Path.t;
    }
  | No_such_package of { name : Manifest.Name.t; project : t }

let ( let* ) = Result.bind
let main_file_in directory = Path.(directory / "src/main.clm")
let main_file { directory; _ } = main_file_in directory
let manifest_in directory = Path.(directory / Manifest.file_name)

(* The first of a directory and those above it that has a `clam.toml`. *)
let rec nearest_manifest directory =
  if Fs.exists (manifest_in directory) then Some directory
  else Path.parent directory |> Option.and_then nearest_manifest

let read_manifest directory =
  let path = manifest_in directory in
  Manifest.parse (Fs.read path)
  |> Result.map_error (fun reason -> Invalid_manifest { path; reason })

(* Workspaces *)

let name_of_directory root member =
  Path.file_name member
  |> Option.and_then Manifest.Name.of_string
  |> Option.to_result
       ~none:(Invalid_member_name { workspace = manifest_in root; member })

(* One with no manifest has its root module, so that a member that is misspelt is
   an error. *)
let read_member root member =
  let workspace = manifest_in root in
  let directory = Path.join root member in
  if Fs.exists (manifest_in directory) then
    let* manifest = read_manifest directory in
    match manifest with
    | Package { name } -> Ok { directory = member; name }
    | Workspace _ -> Error (Member_is_a_workspace { workspace; member })
  else if Fs.exists (main_file_in directory) then
    let* name = name_of_directory root member in
    Ok { directory = member; name }
  else Error (Member_not_found { workspace; member })

let add_member root packages member =
  let* package = read_member root member in
  match Names.find_opt package.name packages with
  | None -> Ok (Names.add package.name package packages)
  | Some first ->
      Error
        (Same_name
           {
             workspace = manifest_in root;
             name = package.name;
             first = first.directory;
             second = member;
           })

let read_members root ({ members } : Manifest.workspace) =
  match members with
  | [] -> Error (No_members { workspace = manifest_in root })
  | _ :: _ ->
      members
      |> List.fold ~init:(Ok Names.empty) (fun packages member ->
          let* packages = packages in
          add_member root packages member)

type containing = { root : Path.t; workspace : Manifest.workspace }

let rec workspace_above directory =
  match Path.parent directory |> Option.and_then nearest_manifest with
  | None -> Ok None
  | Some root -> (
      let* manifest = read_manifest root in
      match manifest with
      | Workspace workspace -> Ok (Some { root; workspace })
      | Package _ -> workspace_above root)

let is_in directory path =
  Option.is_some (Path.strip_prefix ~prefix:directory path)

(* The member of a workspace that a path is in. With the members `a` and `a/b`,
   `a/b/src` is in both, and the innermost one is `a/b`. *)
let innermost_member path { root; workspace } =
  workspace.members
  |> List.filter (fun member -> is_in (Path.join root member) path)
  |> List.fold ~init:None (fun innermost member ->
      match innermost with
      | Some other when not (is_in other member) -> innermost
      | Some _ | None -> Some member)

let all_packages packages =
  Names.bindings packages |> List.map (fun (_, package) -> package)

let project_of_workspace { root; workspace } ~current =
  let* packages = read_members root workspace in
  let is_current { directory; _ } =
    Option.equal Path.equal (Some directory) current
  in
  Ok
    {
      root;
      packages;
      current = List.find_opt is_current (all_packages packages);
    }

let project_of_package root ({ name } : Manifest.package) =
  let package = { directory = Path.here; name } in
  { root; packages = Names.singleton name package; current = Some package }

(* A package that is found first can still belong to a workspace above it:

     ws/clam.toml          members = ["app", "app/tool"]
     ws/app/clam.toml      a package
     ws/app/tool/src/main.clm

   From `ws/app`, the package `app` is a member. From `ws/app/tool`, which has
   no manifest of its own, `app` is found first as well, but [from] is in the
   member `app/tool`. In both cases the project is `ws`. If neither holds, the
   package is a project of its own. *)
let find ~from =
  match nearest_manifest from with
  | None -> Error (Not_in_a_package from)
  | Some directory -> (
      let* manifest = read_manifest directory in
      match manifest with
      | Workspace workspace ->
          let containing = { root = directory; workspace } in
          project_of_workspace containing
            ~current:(innermost_member from containing)
      | Package package -> (
          let* above = workspace_above directory in
          let membership =
            Option.bind above (fun containing ->
                innermost_member from containing
                |> Option.map (fun member -> (containing, member)))
          in
          match membership with
          | Some (containing, member)
            when is_in directory (Path.join containing.root member) ->
              project_of_workspace containing ~current:(Some member)
          | Some _ | None -> Ok (project_of_package directory package)))

let select name ({ packages; current; _ } as project) =
  match (name, current) with
  | Some name, _ ->
      Names.find_opt name packages
      |> Option.to_result ~none:(No_such_package { name; project })
      |> Result.map (fun package -> [ package ])
  | None, Some package -> Ok [ package ]
  | None, None -> Ok (all_packages packages)

(* Errors *)

let pp_name ppf name = Format.fprintf ppf "`%s`" (Manifest.Name.to_string name)

let pp_names ppf packages =
  let names =
    List.map (fun { name; _ } -> Format.asprintf "%a" pp_name name) packages
  in
  Format.pp_print_string ppf
  @@
  match List.rev names with
  | [] -> ""
  | [ only ] -> only
  | [ second; first ] -> Format.asprintf "%s and %s" first second
  | last :: others ->
      Format.asprintf "%s, and %s" (String.concat ", " (List.rev others)) last

let pp_error ppf = function
  | Not_in_a_package directory ->
      Format.fprintf ppf
        {|cannot find `%s` in `%a` or any directory above it
    = help: name a file to build, or create a package with `clam init`|}
        Manifest.file_name Path.pp directory
  | Invalid_manifest { path; reason } ->
      Format.fprintf ppf "%a: %a" Path.pp path Manifest.pp_error reason
  | No_members { workspace } ->
      Format.fprintf ppf "%a: the workspace has no members" Path.pp workspace
  | Member_not_found { workspace; member } ->
      Format.fprintf ppf "%a: cannot find `%a` of the member `%a`" Path.pp
        workspace Path.pp (main_file_in member) Path.pp member
  | Invalid_member_name { workspace; member } ->
      Format.fprintf ppf
        {|%a: the directory of the member `%a` is not a valid package name
    = note: %s
    = help: name the package in `%a`|}
        Path.pp workspace Path.pp member Manifest.Name.rule Path.pp
        (manifest_in member)
  | Member_is_a_workspace { workspace; member } ->
      Format.fprintf ppf "%a: the member `%a` is a workspace, not a package"
        Path.pp workspace Path.pp member
  | Same_name { workspace; name; first; second } ->
      Format.fprintf ppf
        {|%a: two members are named %a
    = note: they are `%a` and `%a`|}
        Path.pp workspace pp_name name Path.pp first Path.pp second
  | No_such_package { name; project } ->
      Format.fprintf ppf
        {|cannot find a package named %a
    = note: found %a|}
        pp_name name pp_names
        (all_packages project.packages)
