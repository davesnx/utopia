(** React element tree rewrite for raw innerHTML handling. *)

val wrap_raw_inner_html_element : React.element -> React.element
(** Process an element tree for raw innerHTML handling. Used by generated route
    code to wrap page and layout render output. *)
