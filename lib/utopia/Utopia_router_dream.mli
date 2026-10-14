(** Dream handler for page requests, over [RouterServer]. *)

val accepts_react_component : Dream.request -> bool
(** Whether the [Accept] header asks for an RSC navigation response. *)

val stream_html :
  code:int ->
  headers:(string * string) list ->
  dev_mode:bool ->
  React.element ->
  Dream.response Lwt.t
(** Stream a document element with the bootstrap modules. *)

val handler :
  router:(React.element, 'error) RouterServer.Server.t ->
  dev_mode:bool ->
  document:
    ((React.element, 'error) RouterServer.ServerEngine.full ->
    head:React.element ->
    React.element ->
    React.element) ->
  Dream.request ->
  Dream.response Lwt.t
(** Serve a document or RSC navigation request. Runs inside
    {!Utopia_request_context.with_render_context}, including the streamed body,
    so loaders and server components read the request. [document] builds the
    HTML document of a full response from the matched route. *)
