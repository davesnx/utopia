(** Static asset resolution, serving, and bootstrap/stylesheet path discovery.
*)

let read_file file =
  In_channel.with_open_bin file (fun channel -> In_channel.input_all channel)

let contains_path_traversal path =
  path |> String.split_on_char '/'
  |> List.exists (fun segment -> segment = "..")

let normalize_asset_path path =
  if String.length path > 0 && path.[0] = '/' then
    String.sub path 1 (String.length path - 1)
  else path

let generated_asset_root () =
  let executable_path =
    if Filename.is_relative Sys.executable_name then
      Filename.concat (Sys.getcwd ()) Sys.executable_name
    else Sys.executable_name
  in
  try
    let root = executable_path |> Unix.realpath |> Filename.dirname in
    if Filename.basename root = "_utopia" then Some root else None
  with Unix.Unix_error _ -> None

let source_asset_root_from_generated_root root =
  let marker = Filename.concat "_build" "default" ^ "/" in
  let marker_len = String.length marker in
  let root_len = String.length root in
  let rec find index =
    if index + marker_len > root_len then None
    else if String.sub root index marker_len = marker then Some index
    else find (index + 1)
  in
  match find 0 with
  | None -> None
  | Some index ->
      let prefix = String.sub root 0 index in
      let suffix =
        String.sub root (index + marker_len) (root_len - index - marker_len)
      in
      let candidate = Filename.concat prefix suffix in
      if Sys.file_exists candidate && Sys.is_directory candidate then
        Some candidate
      else None

let asset_roots () =
  match generated_asset_root () with
  | None -> [ "."; "_utopia"; "_build/default/_utopia" ]
  | Some root ->
      let generated_roots =
        match source_asset_root_from_generated_root root with
        | Some source_root ->
            [
              Filename.dirname source_root;
              Filename.dirname root;
              source_root;
              root;
            ]
        | None -> [ Filename.dirname root; root ]
      in
      generated_roots @ [ "."; "_utopia"; "_build/default/_utopia" ]

let first_existing_asset relative_path =
  let relative_path = normalize_asset_path relative_path in
  asset_roots ()
  |> List.find_map (fun root ->
      let candidate = Filename.concat root relative_path in
      if Sys.file_exists candidate && not (Sys.is_directory candidate) then
        Some candidate
      else None)

let content_type_for_asset path =
  match Filename.extension path with
  | ".js" -> "application/javascript; charset=utf-8"
  | ".css" -> "text/css; charset=utf-8"
  | ".json" -> "application/json; charset=utf-8"
  | ".map" -> "application/json; charset=utf-8"
  | ".wasm" -> "application/wasm"
  | ".svg" -> "image/svg+xml"
  | ".png" -> "image/png"
  | ".ico" -> "image/x-icon"
  | ".woff2" -> "font/woff2"
  | ".woff" -> "font/woff"
  | _ -> "application/octet-stream"

let serve_asset target =
  if contains_path_traversal target then
    Dream.respond ~status:`Bad_Request "Invalid asset path"
  else
    match first_existing_asset target with
    | None -> Dream.respond ~status:`Not_Found "Asset not found"
    | Some file ->
        let body = read_file file in
        Dream.respond
          ~headers:[ ("Content-Type", content_type_for_asset file) ]
          body

let bootstrap_module_paths = [ "/dist/client_entry_melange.js" ]
let dev_overlay_module_path = "/dist/Utopia_dev_client.js"
let stylesheet_paths = [ "/output.css" ]

let available_bootstrap_module_paths ~dev_mode () =
  let dev_modules =
    if dev_mode then
      [ dev_overlay_module_path ]
      |> List.filter (fun path -> first_existing_asset path <> None)
    else []
  in
  let base_modules =
    bootstrap_module_paths
    |> List.filter (fun path -> first_existing_asset path <> None)
  in
  dev_modules @ base_modules

let available_stylesheet_paths () =
  stylesheet_paths
  |> List.filter (fun path -> first_existing_asset path <> None)

let available_direct_asset_paths () =
  available_stylesheet_paths () |> List.map normalize_asset_path

(* SSG static file helpers — used by the server to serve pre-rendered pages *)
let ssg_output_dir = "_utopia/static"

let static_output_relative_path target =
  let normalized = Utopia_route_match.normalize_target target in
  if contains_path_traversal normalized then None
  else if normalized = "" then Some (ssg_output_dir ^ "/index.html")
  else Some (ssg_output_dir ^ "/" ^ normalized ^ ".html")

let read_static_html target =
  match static_output_relative_path target with
  | None -> None
  | Some relative_path -> (
      match first_existing_asset relative_path with
      | None -> None
      | Some path -> Some (read_file path))
