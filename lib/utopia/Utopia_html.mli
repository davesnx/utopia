(** HTML page construction and SEO metadata rendering. *)

val server_dev_mode : bool ref
(** Mutable flag set at server startup to enable dev-mode features in rendered
    pages. *)

val html_page :
  title:string ->
  meta:Utopia_types.metadata ->
  body:React.element ->
  React.element
(** Construct a full HTML page element with head (charset, viewport, title,
    metadata, stylesheets) and body. *)

val html_page_with_head :
  head:React.element ->
  title:string ->
  meta:Utopia_types.metadata ->
  body:React.element ->
  React.element
(** Like {!html_page}, with [head] appended to the [<head>] children. The router
    document hook passes its resolved metadata element here. *)
