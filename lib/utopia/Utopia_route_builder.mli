(** Router tree construction from route metadata and layout render functions.

    Builds the tree of nested {!Utopia_router_route} components that enables
    client-side navigation with diff-based subtree updates. *)

type layout_info = { path : string; render : React.element -> React.element }
(** A resolved layout: its route path and render function. *)

type router_functions = {
  shell : string -> React.element;
  tree : unit -> React.element;
  subtree : string -> React.element option;
}
(** The three rendering functions produced by {!build_router}. *)

val build_router :
  matcher:string ->
  make_page:(unit -> React.element) ->
  layouts:layout_info list ->
  router_functions
(** Build a router from a page's matcher, render function, and resolved layouts.
    Returns a {!router_functions} with [shell] (full page with router wrapper),
    [tree] (component tree for RSC model), and [subtree] (diff fragment from a
    parent route). *)
