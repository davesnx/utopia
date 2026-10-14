(** React element tree rewrites: stripping client component wrappers for HTML
    rendering, and raw innerHTML handling. *)

val html_renderable_element : React.element -> React.element
(** Strip client component wrappers to produce a tree suitable for HTML
    rendering. Client components are replaced by their SSR fallback. *)

val wrap_raw_inner_html_element : React.element -> React.element
(** Process an element tree for raw innerHTML handling. Used by generated route
    code to wrap page and layout render output. *)
