(** Route discovery, parsing, and validation for the app directory.

    Scans the filesystem for page, layout, API, and not-found files, parses
    their paths into typed route segments, and produces route metadata consumed
    by code generation and diagnostics. *)

open Utopia_types

val app_directory : string
(** The conventional app directory name (["app"]). *)

val app_api_directory : string
(** The conventional API subdirectory (["app/api"]). *)

val api_directory : string
(** The legacy standalone API directory name (["api"]). *)

type route_entry = {
  route : string;
  matcher : string;
  conflict_key : string;
  params : (string * param_kind) list;
  layouts : string list;
  kind : page_kind;
  source_file : string;
  has_metadata : bool;
  static : bool;
  has_paths : bool;
  before_export_origin : Analysis.origin option;
  paths_export_origin : Analysis.origin option;
  markdown_frontmatter : Utopia_markdown.frontmatter_object option;
  markdown_body : string option;
  route_schema_source : string option;
  route_schema_has_params : bool;
  route_schema_module : string option;
  route_schema_has_query : bool;
  route_schema_has_hash : bool;
}
(** Full metadata for a discovered page route. *)

type route_signature = {
  route : string;
  matcher : string;
  conflict_key : string;
  params : (string * param_kind) list;
}
(** The core route shape without file-specific metadata. *)

type api_route_entry = {
  route : string;
  matcher : string;
  conflict_key : string;
  params : (string * param_kind) list;
  middlewares : string list;
  source_file : string;
  module_name : string;
}
(** Metadata for a discovered API route handler. *)

type app_file_collection = {
  page_files : string list;
  api_files : string list;
  not_found_file : string option;
  errors : string list;
}
(** Result of scanning the app directory for recognized file types. *)

val is_identifier_char : char -> bool
(** Whether a character is valid in a route identifier. *)

val parse_param_segment : string -> (route_segment, string) result
(** Parse a bracket-delimited param segment (e.g. ["[id]"], ["[...slug]"]). *)

val normalize_path_segments : string -> string list
(** Split a path into segments, filtering empties and the app directory prefix.
*)

val route_of_segments : route_segment list -> string
(** Render a segment list as a display route string. *)

val validate_segment_rules :
  route_segment list -> ((string * param_kind) list, string) result
(** Validate structural rules (catch-all must be last, no duplicate params) and
    return the param list on success. *)

val is_not_found_file : string -> bool
(** Whether a file is a not-found page ([not-found.{ml,re,mlx,md}]). *)

val route_signature_of_file :
  source_file:string -> string -> (route_signature, string) result
(** Parse a single file path into a route signature. *)

val collect_app_files : string list -> app_file_collection
(** Classify app directory files into pages, API routes, not-found, and errors.
*)

val app_route_entries_of_files : string list -> route_entry list * string list
(** Parse page files into route entries. Returns entries and any parse errors.
*)

val not_found_layouts_of_app_files : string list -> string list
(** Determine the layout chain for the not-found page. *)

val attach_markdown_payloads :
  route_entry list -> route_entry list * string list
(** Read and attach markdown body/frontmatter to markdown route entries. Returns
    updated entries and any parse errors. *)

val app_api_route_entries_of_files :
  string list -> api_route_entry list * string list
(** Parse API handler files into API route entries. Returns entries and any
    parse errors. *)

val reserved_api_namespace_errors : route_entry list -> string list
(** Check for page routes that collide with the reserved [api/] namespace. *)

val api_param_kind_conflicts : api_route_entry list -> string list
(** Check for API routes where param kind (single vs catch-all) conflicts with
    an existing page route for the same segment. *)

val find_api_conflicts : api_route_entry list -> api_route_entry list list
(** Find groups of API routes that share the same conflict key. *)

val pp_route : string -> string
(** Pretty-print a route for display (adds leading [/]). *)

val directory_segments : string -> route_segment list
(** Route segments of the directory that holds an app file (for example
    [app/notes/[id]/layout.mlx] gives [Static "notes"; Param ("id", Single)]).
    Raises [Invalid_argument] on an unparsable segment: use it on files that
    already passed route parsing. *)

val layout_route_path : string -> string
(** Compute the route path prefix that a layout file applies to. *)
