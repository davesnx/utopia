open! Melange_json.Primitives;

let reportDevError = (operation, message, stack, context) =>
  switch%platform () {
  | Client =>
    ignore(
      [%mel.raw
        {|
      (function() {
        if (typeof window !== 'undefined' && window.__utopia_dev_report_error) {
          window.__utopia_dev_report_error({
            operation: operation,
            message: message,
            stack: stack || null,
            context: context || null
          });
        }
      })()
    |}
      ],
    )
  | Server => ()
  };

let reportServerActionError = (actionId, phase, message) =>
  reportDevError(
    "server_action",
    message,
    None,
    Some("action=" ++ actionId ++ " phase=" ++ phase),
  );

/* Upstream types encodeReply as Js.Promise.t(string), but React returns a
   FormData when the arguments contain one. */
let%browser_only encodedReplyIsFormData = (reply: string): bool => [%mel.raw
  {js|
    (function(reply) {
      return typeof FormData !== "undefined" && reply instanceof FormData;
    })(reply)
  |js}
];

let%browser_only toBodyInit = (reply: string): Fetch.BodyInit.t => [%mel.raw
  {js| reply |js}
];

/* createFromReadableStream returns a React thenable whose .then returns
   undefined, so .catch on it yields undefined instead of a Promise. */
let%browser_only adoptThenable =
                 (thenable: Js.Promise.t('a)): Js.Promise.t('a) => [%mel.raw
  {js| Promise.resolve(thenable) |js}
];

let callServer = (id, args) =>
  switch%platform () {
  | Client =>
    ReactServerDOMEsbuild.encodeReply(args)
    |> Js.Promise.catch(err => {
         let msg = [%mel.raw
           {| String(err && err.message ? err.message : err) |}
         ];
         reportServerActionError(id, "encodeReply", msg);
         Js.Promise.reject(
           [%mel.raw
             {| err instanceof Error ? err : new Error(String(err)) |}
           ],
         );
       })
    |> Js.Promise.then_(body => {
         let isFormData = encodedReplyIsFormData(body);
         let commonHeaders = [|
           ("Accept", "application/react.action"),
           ("ACTION_ID", id),
           ("X-Action-ID", id),
         |];
         let headers =
           Fetch.HeadersInit.makeWithArray(
             if (isFormData) {
               commonHeaders;
             } else {
               Array.append(
                 commonHeaders,
                 [|("Content-Type", "text/plain;charset=utf-8")|],
               );
             },
           );
         let init =
           Fetch.RequestInit.make(
             ~method_=Post,
             ~headers,
             /* FormData replies need the browser-generated multipart boundary. */
             ~body=toBodyInit(body),
             (),
           );
         Fetch.fetchWithInit("", init)
         |> Js.Promise.catch(err => {
              let msg = [%mel.raw
                {| String(err && err.message ? err.message : err) |}
              ];
              reportServerActionError(id, "fetch", msg);
              Js.Promise.reject(
                [%mel.raw
                  {| err instanceof Error ? err : new Error(String(err)) |}
                ],
              );
            })
         |> Js.Promise.then_(response =>
              adoptThenable(
                ReactServerDOMEsbuild.createFromReadableStream(
                  Fetch.Response.body(response),
                ),
              )
              |> Js.Promise.catch(err => {
                   let msg = [%mel.raw
                     {| String(err && err.message ? err.message : err) |}
                   ];
                   reportServerActionError(id, "decode", msg);
                   Js.Promise.reject(
                     [%mel.raw
                       {| err instanceof Error ? err : new Error(String(err)) |}
                     ],
                   );
                 })
            );
       })
  | Server => failwith("callServer isn't supported on the server")
  };
