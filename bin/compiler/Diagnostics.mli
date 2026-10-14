(** Compiler diagnostics: conflict detection, static analysis, and error
    reporting.

    Analyzes route entries for conflicts, detects metadata and static exports
    via lexical scanning, and reports errors to stderr. *)

val find_route_conflicts :
  Routes.route_entry list -> (string * Routes.route_entry list) list
(** Find groups of routes that share the same conflict key. Returns pairs of
    [(conflict_key, conflicting_entries)] for groups with more than one entry.
*)

val report_route_conflicts : (string * Routes.route_entry list) list -> unit
(** Print route conflict diagnostics to stderr. *)

val report_route_parse_errors : string list -> unit
(** Print route parse errors to stderr. *)

val report_route_schema_errors : string list -> unit
(** Print route schema validation errors to stderr. *)

val detect_metadata_for_entry : Routes.route_entry -> Routes.route_entry
(** Scan a route entry's source file for a [metadata] export and set
    [has_metadata] accordingly. *)

val detect_static_for_entry : Routes.route_entry -> Routes.route_entry
(** Determine whether a route is static (no [let before] export) and set
    [static] accordingly. Also detects [let paths] exports. *)

val report_missing_paths : Routes.route_entry list -> bool
(** Warn about static routes with params but no [let paths] export. Returns
    [true] if any warnings were emitted. *)

val report_unknown_param_accesses : Routes.route_entry list -> bool
(** Warn about [Params.] accesses for param names not in the route's param list.
    Returns [true] if any warnings were emitted. *)

val router_manifest_errors : Routes.route_entry list -> string list
(** Check the constraints [server-reason-react.router-gen] enforces, before the
    manifest is generated, so errors name [app/] files: route params that clash
    with generated router labels, and layouts inside catch-all directories. *)

val report_router_manifest_errors : string list -> unit
(** Print router manifest diagnostics to stderr. *)
