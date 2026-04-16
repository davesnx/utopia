(** Static site generation: task collection, parallel rendering, and asset
    copying.

    SSG is decoupled from the server's rendering pipeline via a [render_fn]
    callback. The server provides the callback that produces a [React.element]
    for each task; this module handles normalization, HTML streaming,
    parallelization, and file output. *)

open Utopia_types

type ssg_page = {
  route : string;
  source_file : string;
  segments : route_segment list;
  params : (string * param_kind) list;
  paths : (unit -> (string * string) list list) option;
}
(** Minimal route info for SSG task collection. *)

type ssg_task = {
  page : ssg_page;
  request_target : string;
  substituted_params : (string * string) list;
  output_path : string;
  display : string;
}
(** A single SSG render task with output path and display info. *)

type render_fn = ssg_task -> React.element
(** Callback producing a React element for a given SSG task. The element is
    subsequently normalized via {!Utopia_rsc.normalize_model_element} and
    streamed to HTML by [ReactServerDOM.render_html]. *)

val ensure_directory : string -> unit
(** Recursively create directories for a path. *)

val write_file : string -> string -> unit
(** Write a string to a file, overwriting if it exists. *)

val ssg_output_path : string -> string
(** Compute the output file path for a route (e.g. ["about"] becomes
    ["_utopia/static/about.html"]). *)

val collect_tasks : ssg_page list -> ssg_task list
(** Expand static pages into concrete render tasks. Pages without params produce
    one task; pages with params expand via their [paths] function. *)

val copy_assets : unit -> unit
(** Copy stylesheets and bootstrap modules into the SSG output directory. *)

val run_tasks_parallel : render:render_fn -> ssg_task list -> unit
(** Render tasks in parallel using up to 8 forked worker processes. *)

val run : static_pages:ssg_page list -> render:render_fn -> unit
(** Full SSG pipeline: copy assets, collect tasks, pre-create output
    directories, render in parallel, and print a summary. Exits with code 0 if
    no static pages are found. *)
