(** URL route type with construction, parsing, and query/hash support. *)

module Query : sig
  type t = (string * string) list

  val empty : t
end

module Params : sig
  type value = One of string | Many of string list
  type t = (string * value) list

  val one : string -> value
  val many : string list -> value

  val find : string -> t -> value option
  (** Find a param by name. *)

  val find_one : string -> t -> string option
  (** Find a single-valued param by name. *)

  val find_many : string -> t -> string list option
  (** Find a multi-valued (catch-all) param by name. *)

  val segments_exn :
    route:string ->
    name:string ->
    kind:Utopia_types.param_kind ->
    t ->
    string list
  (** Extract param segments, raising [Invalid_argument] on shape mismatches.
      Returns a list of path segments for the named parameter. *)
end

module Hash : sig
  type t = string
end

module Nonempty : sig
  type 'a t = { head : 'a; tail : 'a list }

  val make : ?tail:'a list -> head:'a -> unit -> 'a t
  val to_list : 'a t -> 'a list
  val of_list : 'a list -> 'a t option
end

type t [@@deriving json, rsc]
(** An immutable URL route value. *)

val make : pathname:string -> ?query:Query.t -> ?hash:string -> unit -> t
(** Construct a route from a pathname, optional query, and optional hash. *)

val from_segments :
  segments:string list -> ?query:Query.t -> ?hash:string -> unit -> t
(** Construct a route from pre-split path segments. *)

val of_href : string -> t
(** Parse a raw href string into a route. *)

val path_segments : t -> string list
(** Split the pathname into decoded path segments. *)

val query_entries : t -> (string * string) list
(** Parse the query string into key-value pairs. *)

val hash : t -> string option
(** Extract the hash fragment, if present. *)

val href : t -> string
(** The full href string (pathname + query + hash). *)

val pathname : t -> string
(** The normalized pathname portion. *)

val request_path : t -> string
(** The pathname + query string (no hash). *)

val equal : t -> t -> bool
(** Compare two routes by their full href. *)

val same_pathname : t -> t -> bool
(** Compare two routes by pathname only (ignoring query and hash). *)

val same_request_path : t -> t -> bool
(** Compare two routes by request path (pathname + query, ignoring hash). *)
