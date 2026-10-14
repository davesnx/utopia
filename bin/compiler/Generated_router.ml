open Utopia_types

type layout = {
  source_file : string;
  dir : string;
  segments : route_segment list;
}

type node = Route of Routes.route_entry | Group of layout * node list

let pages_module = "Router_pages"

let layout_of_source_file source_file =
  let relative = Names.strip_pages_prefix source_file in
  let dir = Filename.dirname relative in
  {
    source_file;
    dir = (if dir = "." then "" else dir);
    segments = Routes.directory_segments source_file;
  }

let route_name (entry : Routes.route_entry) =
  Names.route_constructor_name_of_source entry.source_file

let layout_name layout =
  Names.route_constructor_name_of_source layout.source_file

let rec drop count list =
  match list with
  | _ :: rest when count > 0 -> drop (count - 1) rest
  | _ -> list

let render_segment = function
  | Static segment -> String.lowercase_ascii segment
  | Param (name, Single) -> Printf.sprintf ":%s<string>" name
  | Param (name, (Catch_all | Optional_catch_all)) ->
      Printf.sprintf ":%s<string...>" name

let path_of_segments segments =
  "/" ^ String.concat "/" (List.map render_segment segments)

let is_strict_ancestor ~ancestor dir =
  if ancestor = "" then dir <> ""
  else String.starts_with ~prefix:(ancestor ^ "/") dir

let layouts_of_entries entries =
  entries
  |> List.concat_map (fun (entry : Routes.route_entry) -> entry.layouts)
  |> List.sort_uniq String.compare
  |> List.map layout_of_source_file

let deepest = function
  | [] -> None
  | first :: rest ->
      Some
        (List.fold_left
           (fun best candidate ->
             if String.length candidate.dir > String.length best.dir then
               candidate
             else best)
           first rest)

(* The root layout (directory "") is not a group: it goes on [Router.make]. *)
let build_tree entries =
  let layouts = layouts_of_entries entries in
  let owner_of (entry : Routes.route_entry) =
    entry.layouts |> List.map layout_of_source_file |> List.rev |> function
    | [] -> None
    | deepest :: _ -> Some deepest
  in
  let parent_of layout =
    layouts
    |> List.filter (fun candidate ->
        is_strict_ancestor ~ancestor:candidate.dir layout.dir)
    |> deepest
  in
  let same_layout left right =
    Option.equal (fun a b -> a.dir = b.dir) left right
  in
  let rec children owner =
    let routes =
      entries
      |> List.filter (fun entry -> same_layout (owner_of entry) owner)
      |> List.sort (fun (left : Routes.route_entry) right ->
          String.compare left.source_file right.source_file)
      |> List.map (fun entry -> Route entry)
    in
    let groups =
      layouts
      |> List.filter (fun layout -> same_layout (parent_of layout) owner)
      |> List.sort (fun left right -> String.compare left.dir right.dir)
      |> List.map (fun layout -> Group (layout, children (Some layout)))
    in
    routes @ groups
  in
  let root = List.find_opt (fun layout -> layout.dir = "") layouts in
  (root, children root)

let line_directive file = Printf.sprintf "# 1 \"%s\"\n" (String.escaped file)

let page_attachments (entry : Routes.route_entry) =
  let name = route_name entry in
  let loader =
    if entry.static then ""
    else
      Printf.sprintf " ~loader:%s.%s_loader ~loaderAs_:before" pages_module name
  in
  Printf.sprintf "~page:%s.%s%s" pages_module name loader

let route_expression ~name ~entry ~path =
  Printf.sprintf "Router.route %s %s ~path:%S" name (page_attachments entry)
    path

(* The router route ids of one entry: an optional catch-all has two. *)
let route_ids (entry : Routes.route_entry) =
  let name = route_name entry in
  match List.rev (Routes.directory_segments entry.source_file) with
  | Param (_, Optional_catch_all) :: _ -> [ name ^ "_empty"; name ]
  | _ -> [ name ]

let route_expressions ~owner_segments (entry : Routes.route_entry) =
  let segments = Routes.directory_segments entry.source_file in
  let relative = drop (List.length owner_segments) segments in
  let name = route_name entry in
  match List.rev relative with
  | Param (slug, Optional_catch_all) :: rest_rev ->
      let prefix = List.rev rest_rev in
      [
        route_expression ~name:(name ^ "_empty") ~entry
          ~path:(path_of_segments prefix);
        route_expression ~name ~entry
          ~path:(path_of_segments (prefix @ [ Param (slug, Catch_all) ]));
      ]
  | _ -> [ route_expression ~name ~entry ~path:(path_of_segments relative) ]

let rec emit_nodes buffer ~owner_segments nodes =
  nodes
  |> List.iter (fun node ->
      match node with
      | Route (entry : Routes.route_entry) ->
          Buffer.add_string buffer (line_directive entry.source_file);
          route_expressions ~owner_segments entry
          |> List.iter (fun expression ->
              Buffer.add_string buffer (expression ^ ";\n"))
      | Group (layout, children) ->
          let relative = drop (List.length owner_segments) layout.segments in
          Buffer.add_string buffer (line_directive layout.source_file);
          Printf.bprintf buffer "Router.group ~path:%S ~layout:%s.%s\n[\n"
            (path_of_segments relative)
            pages_module (layout_name layout);
          emit_nodes buffer ~owner_segments:layout.segments children;
          Buffer.add_string buffer "];\n")

let generate_manifest entries =
  let root, top = build_tree entries in
  let buffer = Buffer.create 1024 in
  let attachment label = function
    | Some module_name ->
        Printf.sprintf " ~%s:%s.%s" label pages_module module_name
    | None -> ""
  in
  Printf.bprintf buffer
    "Router.make ~basePath:\"/\" ~error:%s.App_error%s ~notFound:%s.Not_found\n\
     [\n"
    pages_module
    (attachment "layout" (Option.map layout_name root))
    pages_module;
  emit_nodes buffer ~owner_segments:[] top;
  Buffer.add_string buffer "]\n";
  Buffer.contents buffer

let param_labels params =
  params
  |> List.map (fun (name, kind) ->
      match kind with
      | Optional_catch_all -> Printf.sprintf "?%s:_" name
      | Single | Catch_all -> Printf.sprintf "~%s:_" name)
  |> String.concat " "

let with_labels labels = if labels = "" then "" else labels ^ " "

let layout_params layout =
  layout.segments
  |> List.filter_map (function
    | Param (name, kind) -> Some (name, kind)
    | Static _ -> None)

let layout_adapter layout =
  let module_name =
    Names.compiled_page_module_name_of_source layout.source_file
  in
  Printf.sprintf
    {|module %s = struct
  let[@react.component] make %s~children () =
    Utopia_rsc.wrap_raw_inner_html_element
      (%s.make (%s.makeProps ~children ()))
end
|}
    (layout_name layout)
    (with_labels (param_labels (layout_params layout)))
    module_name module_name

(* Without a root error policy the generated registry has a non-generalizable
   error type and does not compile. Utopia has no application errors yet, so the
   policy is [unit]. *)
let app_error_adapter =
  {|module App_error = struct
  let status () = RouterRuntime.Status.InternalServerError

  let[@react.component] make ~error:(_ : unit RouterRuntime.Error.t) () =
    React.string "Internal Server Error"
end
|}

let not_found_adapter = function
  | Some source_file ->
      let module_name = Names.compiled_page_module_name_of_source source_file in
      Printf.sprintf
        {|module Not_found = struct
  let[@react.component] make ~error:_ () =
    Utopia_rsc.wrap_raw_inner_html_element
      (%s.make (%s.makeProps ()))
end
|}
        module_name module_name
  | None ->
      {|module Not_found = struct
  let[@react.component] make ~error:_ () = React.string "Route not found"
end
|}

let page_body (entry : Routes.route_entry) =
  let module_name =
    Names.compiled_page_module_name_of_source entry.source_file
  in
  match entry.kind with
  | Markdown_page ->
      Printf.sprintf
        {|React.createElement "main" []
      [
        Utopia_markdown.element_of_doc
          (Utopia_markdown.doc_of_string %S);
      ]|}
        (Option.value entry.markdown_body ~default:"")
  | Code_page ->
      let props = if entry.static then "()" else "~before ()" in
      Printf.sprintf
        "Utopia_rsc.wrap_raw_inner_html_element\n\
        \      (%s.make (%s.makeProps %s))"
        module_name module_name props

let page_adapter (entry : Routes.route_entry) =
  let name = route_name entry in
  let labels = with_labels (param_labels entry.params) in
  let before = if entry.static then "" else "~before " in
  let loader =
    if entry.static then ""
    else
      Printf.sprintf
        {|
module %s_loader = struct
  let load %s() =
    Lwt.return
      (RouterRuntime.Loader.Data
         (%s.before (Utopia_request_context.get_request ())))
end
|}
        name labels
        (Names.compiled_page_module_name_of_source entry.source_file)
  in
  Printf.sprintf
    {|module %s = struct
  let[@react.component] make %s%s() =
    %s
end
%s|}
    name labels before (page_body entry) loader

let expression_to_string expression =
  Format.asprintf "%a" Ppxlib.Pprintast.expression expression

(* Page metadata by router route id. The document function uses it because
   decision 3 keeps utopia's own [<head>] rendering. *)
let page_metadata_entries (entry : Routes.route_entry) =
  let metadata =
    match (entry.kind, entry.markdown_frontmatter) with
    | Code_page, _ when entry.has_metadata ->
        Some
          (Names.compiled_page_module_name_of_source entry.source_file
          ^ ".metadata")
    | Markdown_page, Some _ ->
        let frontmatter =
          Generated_routes.expr_of_option
            Generated_routes.expr_of_frontmatter_object
            entry.markdown_frontmatter
        in
        Some
          (Printf.sprintf
             "(fun _ -> Utopia_server.metadata_of_markdown \
              (Utopia_markdown.page_metadata_of_frontmatter (%s)))"
             (expression_to_string frontmatter))
    | _ -> None
  in
  match metadata with
  | None -> []
  | Some metadata ->
      route_ids entry
      |> List.map (fun name -> Printf.sprintf "    (%S, %s);" name metadata)

let page_metadata_table entries =
  Printf.sprintf
    "let page_metadata : (string * ((string * string) list -> \
     Utopia_types.metadata)) list =\n\
    \  [\n\
     %s\n\
    \  ]\n"
    (entries |> List.concat_map page_metadata_entries |> String.concat "\n")

let generate_pages entries ~not_found_file =
  let sections =
    [
      "(* Generated by utopia. Adapters between app files and Router.make. *)\n";
    ]
    @ [ app_error_adapter ]
    @ List.map layout_adapter (layouts_of_entries entries)
    @ [ not_found_adapter not_found_file ]
    @ List.map page_adapter entries
    @ [ page_metadata_table entries ]
  in
  String.concat "\n" sections
