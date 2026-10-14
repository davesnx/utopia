(** Server runtime: route resolution, request handling, SSR/RSC streaming, and
    CLI entry points.

    This module provides the framework types and entry points consumed by
    generated server code. User-facing page and API modules are compiled into
    generated registries that plug into the runtime via
    {!run_generated_routes_server_cli}. *)

open Utopia_types

(** {1 Param values} *)

type param_value = Utopia_route_match.param_value =
  | One of string
  | Many of string list

(** {1 Generated route descriptors} *)

type markdown_payload = {
  markdown_body : string;
  frontmatter_object : Utopia_markdown.frontmatter_object option;
  page_metadata : Utopia_markdown.page_metadata;
}

type generated_route = {
  route : string;
  matcher : string;
  params : (string * param_kind) list;
  layouts : string list;
  kind : page_kind;
  source_file : string;
  render : (unit -> React.element) option;
  metadata : ((string * string) list -> metadata) option;
  layout_renderers : (React.element -> React.element) list;
  router_shell : string -> React.element;
  router_tree : unit -> React.element;
  router_subtree : string -> React.element option;
  markdown : markdown_payload option;
  static : bool;
  paths : (unit -> (string * string) list list) option;
}

type generated_api_route = {
  route : string;
  matcher : string;
  params : (string * param_kind) list;
  middlewares : (Dream.handler -> Dream.handler) list;
  source_file : string;
  handler : Dream.handler;
}

type generated_not_found_registry = {
  not_found_layouts : string list;
  not_found_render : unit -> React.element;
}

type generated_registry = {
  page_renders : (string * (unit -> React.element)) list;
  page_metadata : (string * ((string * string) list -> metadata)) list;
  page_paths : (string * (unit -> (string * string) list list)) list;
  layout_infos : (string * Utopia_route_builder.layout_info) list;
  api_handlers : (string * Dream.handler) list;
  api_middlewares : (string * (Dream.handler -> Dream.handler)) list;
}

(** {1 Module types} *)

module type Api_handler = sig
  val handler : Dream.request -> Dream.response Lwt.t
end

module type Api_middleware = sig
  val middleware : Dream.handler -> Dream.handler
end

module type Generated_routes_server = sig
  val get_all : unit -> page_route_meta list

  module Markdown : sig
    type entry = {
      route : string;
      matcher : string;
      source_file : string;
      body : string;
      frontmatter : Utopia_markdown.frontmatter_object option;
    }

    val get_all : unit -> entry list
  end

  module Api : sig
    val get_all : unit -> api_route_meta list
  end

  val page_renders : (string * (unit -> React.element)) list
  val page_metadata : (string * ((string * string) list -> metadata)) list
  val page_paths : (string * (unit -> (string * string) list list)) list
  val layout_infos : (string * Utopia_route_builder.layout_info) list
  val api_handlers : (string * Dream.handler) list
  val api_middlewares : (string * (Dream.handler -> Dream.handler)) list
  val not_found_page : generated_not_found_registry option
end

(** {1 Request context} *)

module Request_context = Utopia_request_context

(** {1 Generated route constructors} *)

module Generated_route : sig
  val code :
    route:string ->
    matcher:string ->
    params:(string * param_kind) list ->
    source_file:string ->
    layouts:string list ->
    render:(unit -> React.element) ->
    metadata:((string * string) list -> metadata) option ->
    layout_renderers:(React.element -> React.element) list ->
    router_shell:(string -> React.element) ->
    router_tree:(unit -> React.element) ->
    router_subtree:(string -> React.element option) ->
    ?static:bool ->
    ?paths:(unit -> (string * string) list list) option ->
    unit ->
    generated_route

  val markdown :
    route:string ->
    matcher:string ->
    params:(string * param_kind) list ->
    source_file:string ->
    layouts:string list ->
    metadata:((string * string) list -> metadata) option ->
    layout_renderers:(React.element -> React.element) list ->
    router_shell:(string -> React.element) ->
    router_tree:(unit -> React.element) ->
    router_subtree:(string -> React.element option) ->
    markdown:markdown_payload ->
    ?static:bool ->
    unit ->
    generated_route
end

module Generated_api_route : sig
  val make :
    route:string ->
    matcher:string ->
    params:(string * param_kind) list ->
    middlewares:(Dream.handler -> Dream.handler) list ->
    source_file:string ->
    handler:Dream.handler ->
    unit ->
    generated_api_route
end

module Generated_not_found_registry : sig
  val make :
    layouts:string list ->
    render:(unit -> React.element) ->
    unit ->
    generated_not_found_registry
end

module Generated_registry : sig
  val make :
    page_renders:(string * (unit -> React.element)) list ->
    page_metadata:(string * ((string * string) list -> metadata)) list ->
    page_paths:(string * (unit -> (string * string) list list)) list ->
    layout_infos:(string * Utopia_route_builder.layout_info) list ->
    api_handlers:(string * Dream.handler) list ->
    api_middlewares:(string * (Dream.handler -> Dream.handler)) list ->
    unit ->
    generated_registry
end

(** {1 Markdown payload} *)

val metadata_of_markdown : Utopia_markdown.page_metadata -> metadata
(** Convert markdown frontmatter metadata to a Page metadata value. Used by the
    generated [Router_pages] module. *)

val make_markdown_payload :
  markdown_body:string ->
  frontmatter_object:Utopia_markdown.frontmatter_object option ->
  page_metadata:Utopia_markdown.page_metadata ->
  unit ->
  markdown_payload

(** {1 Markdown frontmatter} *)

val markdown_frontmatter :
  path:string -> Utopia_markdown.frontmatter_object option
(** Look up the frontmatter object for a markdown page by concrete request path.
    Returns [None] when the path does not match a markdown route or no valid
    frontmatter exists. *)

(** {1 API response helpers} *)

val respond :
  ?status:Dream.status ->
  ?headers:(string * string) list ->
  string ->
  Dream.response Lwt.t
(** Build a JSON response. Adds [Content-Type: application/json] unless headers
    already include a Content-Type. *)

(** {1 API param accessors} *)

val matched_api_params : Dream.request -> (string * param_value) list
(** Retrieve matched API route params from the request. *)

val api_param_single_exn : Dream.request -> string -> string
(** Extract a single-segment API param. Raises [Failure] if missing or wrong
    shape. *)

val api_param_many_exn : Dream.request -> string -> string list
(** Extract a catch-all API param. Raises [Failure] if missing, wrong shape, or
    empty. *)

val api_param_optional_many : Dream.request -> string -> string list
(** Extract an optional catch-all API param. Returns [[]] if absent. *)

(** {1 CLI entry points} *)

val start_generated :
  pages:generated_route list ->
  api_routes:generated_api_route list ->
  router:(React.element, 'error) RouterServer.Server.t ->
  page_metadata:(string * ((string * string) list -> metadata)) list ->
  lookup_server_function:(string -> ReactServerDOM.server_function option) ->
  ?dev_mode:bool ->
  unit ->
  unit
(** Start the server with pre-resolved route descriptors. [router] serves every
    page request. [page_metadata] maps a router route id to the Page metadata
    function of that route. *)

val run_generated_cli :
  pages:generated_route list ->
  api_routes:generated_api_route list ->
  router:(React.element, 'error) RouterServer.Server.t ->
  page_metadata:(string * ((string * string) list -> metadata)) list ->
  lookup_server_function:(string -> ReactServerDOM.server_function option) ->
  unit ->
  unit
(** CLI entry point: parses [--ssg] and [--dev] from [Sys.argv], then either
    runs SSG or starts the server. *)

val run_generated_routes_server_cli :
  (module Generated_routes_server) ->
  router:(React.element, 'error) RouterServer.Server.t ->
  page_metadata:(string * ((string * string) list -> metadata)) list ->
  lookup_server_function:(string -> ReactServerDOM.server_function option) ->
  unit ->
  unit
(** Registry-based CLI entry point. Resolves pages and API routes from the
    generated {!Generated_routes_server} module and its companion registry, then
    delegates to {!run_generated_cli}. [router] is the generated
    [RouterRegistry.server]. This is the entry point used by the generated
    [server_main.ml]. *)

val ssg_generated :
  router:(React.element, 'error) RouterServer.Server.t ->
  page_metadata:(string * ((string * string) list -> metadata)) list ->
  generated_route list ->
  unit
(** SSG entry point: resolve routes, render each static page through [router]
    with the document the server uses, write it to [_utopia/static/], and exit.
    A page whose request is not answered with status 200 (redirect, not found,
    error) fails the export. Called by {!run_generated_cli} when [--ssg] is
    present. *)
