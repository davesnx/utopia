The router libraries and the router-gen executable come from the pinned
server-reason-react. Phases that emit a router manifest need them.

  $ ocamlfind query -format '%p' server-reason-react.router server-reason-react.router-native server-reason-react.rsc-native server-reason-react.react-server-dom-esbuild
  server-reason-react.router
  server-reason-react.router-native
  server-reason-react.rsc-native
  server-reason-react.react-server-dom-esbuild

  $ server-reason-react.router-gen --help 2>&1 | head -1
  router-gen --mode <handles|interface|registry> --source <manifest>

A missing library fails the query.

  $ ocamlfind query server-reason-react.router-missing
  ocamlfind: Package `server-reason-react.router-missing' not found
  [2]
