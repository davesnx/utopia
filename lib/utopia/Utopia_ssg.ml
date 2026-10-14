(** Static site generation: task collection, parallel rendering, and asset
    copying. *)

open Utopia_types

type ssg_page = {
  route : string;
  source_file : string;
  segments : route_segment list;
  params : (string * param_kind) list;
  paths : (unit -> (string * string) list list) option;
}

type ssg_task = {
  page : ssg_page;
  request_target : string;
  substituted_params : (string * string) list;
  output_path : string;
  display : string;
}

type render_fn = ssg_task -> React.element Lwt.t
(** Callback producing the HTML document element for a given SSG task. The
    server provides this to decouple SSG from the rendering pipeline. *)

let ensure_directory path =
  let parts = String.split_on_char '/' path in
  let rec build_path current = function
    | [] -> ()
    | segment :: rest ->
        let next = if current = "" then segment else current ^ "/" ^ segment in
        if next <> "" && not (Sys.file_exists next) then Sys.mkdir next 0o755;
        build_path next rest
  in
  build_path "" parts

let write_file path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

let ssg_output_path route =
  if route = "" then Utopia_assets.ssg_output_dir ^ "/index.html"
  else Utopia_assets.ssg_output_dir ^ "/" ^ route ^ ".html"

let substitute_route_params segments params =
  segments
  |> List.map (fun seg ->
      match seg with
      | Static s -> s
      | Param (name, _) -> (
          match List.assoc_opt name params with Some v -> v | None -> name))
  |> String.concat "/"

let collect_tasks static_pages =
  static_pages
  |> List.concat_map (fun (page : ssg_page) ->
      if page.params = [] then
        let output = ssg_output_path page.route in
        let request_target =
          if page.route = "" then "/" else "/" ^ page.route
        in
        [
          {
            page;
            request_target;
            substituted_params = [];
            output_path = output;
            display = Printf.sprintf "%s -> %s" ("/" ^ page.route) output;
          };
        ]
      else
        match page.paths with
        | None ->
            Printf.eprintf
              "  warning: %s is static with params but no paths\n%!"
              page.source_file;
            []
        | Some get_paths ->
            get_paths ()
            |> List.map (fun params ->
                let route_str = substitute_route_params page.segments params in
                let output = ssg_output_path route_str in
                {
                  page;
                  request_target = "/" ^ route_str;
                  substituted_params = params;
                  output_path = output;
                  display = Printf.sprintf "/%s -> %s" route_str output;
                }))

let render_task_to_html ~render task =
  let open Lwt.Syntax in
  Lwt_main.run
    (let* element = render task in
     let* html, subscribe =
       ReactServerDOM.render_html
         ~bootstrapModules:
           (Utopia_assets.available_bootstrap_module_paths ~dev_mode:false ())
         element
     in
     let buffer = Buffer.create (String.length html + 1024) in
     Buffer.add_string buffer html;
     let* () =
       subscribe (fun chunk ->
           Buffer.add_string buffer chunk;
           Lwt.return_unit)
     in
     Lwt.return (Buffer.contents buffer))

let copy_asset relative_path =
  let relative = Utopia_assets.normalize_asset_path relative_path in
  match Utopia_assets.first_existing_asset relative_path with
  | Some source ->
      let dest = Utopia_assets.ssg_output_dir ^ "/" ^ relative in
      ensure_directory (Filename.dirname dest);
      write_file dest (Utopia_assets.read_file source);
      Printf.printf "  copied %s\n%!" relative
  | None -> ()

(* The bundle is split: the bootstrap module imports chunks and per-module files
   that sit next to it. Without them the exported page does not hydrate. *)
let bundle_sibling_paths bootstrap_path =
  match Utopia_assets.first_existing_asset bootstrap_path with
  | None -> []
  | Some file ->
      Sys.readdir (Filename.dirname file)
      |> Array.to_list |> List.sort String.compare
      |> List.map (fun name -> Filename.dirname bootstrap_path ^ "/" ^ name)

let asset_paths () =
  let rec dedupe seen = function
    | [] -> List.rev seen
    | path :: rest when List.mem path seen -> dedupe seen rest
    | path :: rest -> dedupe (path :: seen) rest
  in
  let bootstrap_paths =
    Utopia_assets.available_bootstrap_module_paths ~dev_mode:false ()
  in
  dedupe []
    (Utopia_assets.available_stylesheet_paths ()
    @ bootstrap_paths
    @ List.concat_map bundle_sibling_paths bootstrap_paths)

let copy_assets () = asset_paths () |> List.iter copy_asset
let ssg_max_workers = 8

let run_tasks_parallel ~render tasks =
  let task_array = Array.of_list tasks in
  let total = Array.length task_array in
  let num_workers = min ssg_max_workers (max 1 total) in
  let render_ssg_task task =
    let html = render_task_to_html ~render task in
    write_file task.output_path html
  in
  if num_workers <= 1 then Array.iter render_ssg_task task_array
  else
    let chunk_size = (total + num_workers - 1) / num_workers in
    let render_chunk start =
      let stop = min (start + chunk_size) total in
      for j = start to stop - 1 do
        render_ssg_task task_array.(j)
      done
    in
    let child_pids =
      Array.init (num_workers - 1) (fun i ->
          let pid = Unix.fork () in
          if pid = 0 then (
            render_chunk ((i + 1) * chunk_size);
            exit 0)
          else pid)
    in
    render_chunk 0;
    let rec wait_for pid =
      try Unix.waitpid [] pid
      with Unix.Unix_error (Unix.EINTR, _, _) -> wait_for pid
    in
    let worker_failed = ref false in
    Array.iter
      (fun pid ->
        match wait_for pid with
        | _, Unix.WEXITED 0 -> ()
        | _, Unix.WEXITED code ->
            worker_failed := true;
            Printf.eprintf "SSG worker exited with code %d\n%!" code
        | _, Unix.WSIGNALED signal ->
            worker_failed := true;
            Printf.eprintf "SSG worker killed by signal %d\n%!" signal
        | _, Unix.WSTOPPED _ -> ())
      child_pids;
    (* A missing page must fail the export, not leave a site with holes. *)
    if !worker_failed then exit 1

let run ~static_pages ~render =
  if static_pages = [] then (
    Printf.printf "SSG: no static pages found\n%!";
    exit 0);
  Printf.printf "SSG: rendering %d static page(s)\n%!"
    (List.length static_pages);
  ensure_directory Utopia_assets.ssg_output_dir;
  copy_assets ();
  let tasks = collect_tasks static_pages in
  (* Pre-create all output directories to avoid race conditions *)
  tasks
  |> List.iter (fun t -> ensure_directory (Filename.dirname t.output_path));
  run_tasks_parallel ~render tasks;
  tasks |> List.iter (fun t -> Printf.printf "  %s\n%!" t.display);
  Printf.printf "SSG: rendered %d page(s) to %s/\n%!" (List.length tasks)
    Utopia_assets.ssg_output_dir
