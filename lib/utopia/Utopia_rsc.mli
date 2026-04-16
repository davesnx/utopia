(** React Server Component model normalization.

    Rewrite React element trees for HTML rendering (stripping client component
    wrappers) or RSC model serialization (normalizing client component props for
    the router). *)

val html_renderable_element : React.element -> React.element
(** Strip client component wrappers to produce a tree suitable for HTML
    rendering. Client components are replaced by their SSR fallback. *)

val normalize_model_element : React.element -> React.element
(** Normalize a React element tree for RSC model serialization. Recursively
    processes client component props for router-aware components. *)

val normalize_model_value : React.model_value -> React.model_value
(** Normalize a model value, recursively processing nested elements. *)

val wrap_raw_inner_html_element : React.element -> React.element
(** Process an element tree for raw innerHTML handling. Used by generated route
    code to wrap page and layout render output. *)
