(** Static asset resolution, serving, and bootstrap/stylesheet path discovery.
*)

val read_file : string -> string
(** Read the entire contents of a file as a string. *)

val contains_path_traversal : string -> bool
(** Check whether a path contains [".."] traversal segments. *)

val normalize_asset_path : string -> string
(** Strip a leading slash from an asset path. *)

val first_existing_asset : string -> string option
(** Search all asset roots for a file matching the given relative path. Returns
    the first existing file path, or [None]. *)

val content_type_for_asset : string -> string
(** Determine the Content-Type header value for a file based on its extension.
*)

val serve_asset : string -> Dream.response Lwt.t
(** Dream handler: serve a static asset by target path. Returns 400 for path
    traversal attempts, 404 if not found. *)

val bootstrap_module_paths : string list
(** Default client bootstrap JavaScript module paths. *)

val dev_overlay_module_path : string
(** Path to the dev overlay client module. *)

val stylesheet_paths : string list
(** Default stylesheet paths. *)

val available_bootstrap_module_paths : dev_mode:bool -> unit -> string list
(** Resolve bootstrap module paths that exist on disk. Includes the dev overlay
    module when [~dev_mode] is true. *)

val available_stylesheet_paths : unit -> string list
(** Resolve stylesheet paths that exist on disk. *)

val available_direct_asset_paths : unit -> string list
(** Normalized paths of available stylesheets (for direct asset matching). *)

val ssg_output_dir : string
(** Output directory for SSG pre-rendered pages. *)

val static_output_relative_path : string -> string option
(** Compute the relative file path for a pre-rendered static page. Returns
    [None] if the target contains path traversal. *)

val read_static_html : string -> string option
(** Read pre-rendered static HTML for a given target path, if it exists. *)
