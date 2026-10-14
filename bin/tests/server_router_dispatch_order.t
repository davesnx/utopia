Utopia answers dev events, assets, API routes and server functions before it
hands a request to the router. Each kind of request has its own path here.

  $ mkdir -p app/home app/api/ping _utopia/static
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/home/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> {React.string("router page")} </div>;
  > EOF
  $ cat > app/api/ping/route.ml <<'EOF'
  > let handler _request = Utopia_server.respond {|{"ping":"pong"}|}
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ printf "body { color: black; }\n" > output.css
  $ printf "<html><body>pre-rendered</body></html>" > _utopia/static/home.html

A server in development mode serves the dev event stream. The stream stays open,
so curl stops after one second.
  $ PORT=8141 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe --dev > dev-server.log 2>&1 &
  $ dev_pid=$!
  $ curl -s -o /dev/null --retry 10 --retry-connrefused --retry-delay 1 http://127.0.0.1:8141/home
  $ curl -i -s -m 1 http://127.0.0.1:8141/_utopia/dev-events | rg 'HTTP/1.1 200 OK|Content-Type: text/event-stream'
  HTTP/1.1 200 OK
  Content-Type: text/event-stream
  $ kill $dev_pid 2>/dev/null || true
  $ wait $dev_pid 2>/dev/null || true

  $ PORT=8142 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!

An asset:
  $ curl -i -s --retry 5 --retry-connrefused --retry-delay 1 http://127.0.0.1:8142/output.css | rg "HTTP/1.1 200 OK|Content-Type: text/css; charset=utf-8"
  HTTP/1.1 200 OK
  Content-Type: text/css; charset=utf-8

An API route, and an unknown path under api, which never reaches the router:
  $ curl -s http://127.0.0.1:8142/api/ping
  {"ping":"pong"}
  $ curl -i -s http://127.0.0.1:8142/api/nothing | rg 'HTTP/1.1 404 Not Found|api_not_found'
  HTTP/1.1 404 Not Found
  {"error":"API route not found","code":"api_not_found","path":"/api/nothing"}

A server function call (POST) on a page path:
  $ curl -s -X POST http://127.0.0.1:8142/home
  Missing X-Action-ID header

A pre-rendered page comes before the router for document requests:
  $ curl -s http://127.0.0.1:8142/home
  <html><body>pre-rendered</body></html>

A navigation request for the same path goes to the router:
  $ curl -i -s -H 'Accept: application/react.component' http://127.0.0.1:8142/home | rg -o 'Router-Response: full|router page'
  Router-Response: full
  router page

The router handles every other path:
  $ rm _utopia/static/home.html
  $ curl -s http://127.0.0.1:8142/home | rg -o '<div>router page</div>'
  <div>router page</div>
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
