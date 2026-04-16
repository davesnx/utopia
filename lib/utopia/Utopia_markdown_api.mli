(** Platform-aware markdown frontmatter access.

    On the server, delegates to the route-based frontmatter registry. On the
    client, always returns [None]. *)

type frontmatter_value =
  | Null
  | Bool of bool
  | Number of float
  | String of string
  | List of frontmatter_value list
  | Object of (string * frontmatter_value) list
      (** A YAML-like frontmatter value. *)

type frontmatter_object = (string * frontmatter_value) list
(** A frontmatter key-value mapping. *)

val frontmatter : path:string -> frontmatter_object option
(** Look up the frontmatter object for a page at the given path. Returns [None]
    if no markdown page matches or no frontmatter exists. *)
