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

type generated_route = {
  route : string;
  matcher : string;
  params : (string * param_kind) list;
  layouts : string list;
  kind : page_kind;
  source_file : string;
  frontmatter : Utopia_markdown.frontmatter_object option;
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
      frontmatter : Utopia_markdown.frontmatter_object option;
    }

    val get_all : unit -> entry list
  end

  module Api : sig
    val get_all : unit -> api_route_meta list
  end

  val page_paths : (string * (unit -> (string * string) list list)) list
  val api_handlers : (string * Dream.handler) list
  val api_middlewares : (string * (Dream.handler -> Dream.handler)) list
end

(** {1 Request context} *)

module Request_context = Utopia_request_context

(** {1 Generated route constructors} *)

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

(** {1 Markdown metadata} *)

val metadata_of_markdown : Utopia_markdown.page_metadata -> metadata
(** Convert markdown frontmatter metadata to a Page metadata value. Used by the
    generated [Router_pages] module. *)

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
