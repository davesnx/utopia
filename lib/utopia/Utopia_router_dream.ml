(* Thin Dream handler over [RouterServer]. Trimmed from server-reason-react
   demo/dream-router/DreamRouter.ml at e29bb8c (draft PR #403, branch
   fix/router-utopia-feedback). Dropped: the demo request context, action
   handlers and route list. [Utopia_request_context] and [Utopia_server] own
   those. Replace this file when the upstream Dream adapter package ships. *)

let warn message = prerr_endline ("[utopia.server] " ^ message)

let accepts_react_component request =
  match Dream.header request "Accept" with
  | Some value ->
      let needle = "application/react.component" in
      let needle_len = String.length needle in
      let value_len = String.length value in
      let rec loop index =
        if index + needle_len > value_len then false
        else if String.sub value index needle_len = needle then true
        else loop (index + 1)
      in
      loop 0
  | None -> false

(* The router hides exception details from clients and keeps only this id.
   The log line is how an id found in a response maps to its cause. *)
let diagnostic_id exn =
  let id = string_of_int (Random.bits ()) in
  warn
    (Printf.sprintf "internal error %s: %s\n%s" id (Printexc.to_string exn)
       (Printexc.get_backtrace ()));
  id

let () = Random.self_init ()
let revision () = string_of_int (Random.bits ())

let write_chunk stream chunk =
  let open Lwt.Syntax in
  let* () = Dream.write stream chunk in
  Dream.flush stream

(* A development client bundle warns about missing keys on every element unless
   the payload carries the development-only validation fields. *)
let env ~dev_mode = if dev_mode then `Dev else `Prod

let stream_html ~code ~headers ~dev_mode element =
  Dream.stream ~code ~headers (fun stream ->
      let open Lwt.Syntax in
      let* html, subscribe =
        ReactServerDOM.render_html ~env:(env ~dev_mode)
          ~bootstrapModules:
            (Utopia_assets.available_bootstrap_module_paths ~dev_mode ())
          element
      in
      let* () = write_chunk stream html in
      let* () = subscribe (write_chunk stream) in
      Dream.flush stream)

let stream_model ~code ~headers ~dev_mode ~location model =
  let headers =
    headers
    @ [ ("X-Content-Type-Options", "nosniff"); ("X-Location", location) ]
  in
  Dream.stream ~code ~headers (fun stream ->
      let open Lwt.Syntax in
      let* () =
        ReactServerDOM.render_model_value ~env:(env ~dev_mode)
          ~subscribe:(write_chunk stream) model
      in
      Dream.flush stream)

let respond ~dev_mode (reply : RouterServer.Adapter.reply) =
  let code = reply.status and headers = reply.headers in
  match reply.body with
  | Empty -> Dream.respond ~code ~headers ""
  | Html element -> stream_html ~code ~headers ~dev_mode element
  | Model { location; model } ->
      stream_model ~code ~headers ~dev_mode ~location model

let document_request target : RouterServer.ServerEngine.request =
  let pathname, query = Dream.split_target target in
  let search = if String.equal query "" then "" else "?" ^ query in
  { pathname; search; hash = ""; kind = Document; navigation = None }

let server_request request : RouterServer.ServerEngine.request =
  let target = Dream.target request in
  let document = document_request target in
  if accepts_react_component request then
    {
      document with
      kind = Rsc;
      navigation =
        Some
          {
            from = Dream.header request "Router-Navigation-From";
            registry = Dream.header request "Router-Registry";
            base_revision = Dream.header request "Router-Base-Revision";
          };
    }
  else document

(* [document] only runs for a full document outcome. *)
let reply ~router ~document ~target
    (engine_request : RouterServer.ServerEngine.request) =
  let open Lwt.Syntax in
  let* outcome =
    RouterServer.Server.run router ~diagnosticId:diagnostic_id ~revision
      engine_request
  in
  let document =
    match outcome with
    | RouterServer.ServerEngine.Full full -> document full
    | _ -> fun ~head:_ children -> children
  in
  Lwt.return
    (RouterServer.Adapter.reply router ~target ~pageCacheCapacity:0 ~document
       ~kind:engine_request.kind outcome)

(* [with_render_context] wraps the whole handler, including the [Dream.stream]
   callbacks created inside it, so loaders and components read the request
   through [Utopia_request_context]. *)
let handler ~router ~dev_mode ~document request =
  Utopia_request_context.with_render_context request (fun () ->
      let open Lwt.Syntax in
      let* reply =
        reply ~router ~document ~target:(Dream.target request)
          (server_request request)
      in
      respond ~dev_mode reply)
