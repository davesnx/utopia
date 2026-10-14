The request context wraps the whole router handler, including the streamed
response. A `before` loader and a component that renders while the response
streams both read the request headers. A navigation request reads them too.

  $ mkdir -p app _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/page.re <<'EOF'
  > let before = request => Dream.header(request, "X-Loader");
  > 
  > [@react.component]
  > let make = (~before) => {
  >   let render = Utopia_server.Request_context.get_header("X-Render");
  >   <div>
  >     {React.string(
  >        "loader="
  >        ++ Option.value(before, ~default="none")
  >        ++ " render="
  >        ++ Option.value(render, ~default="none"),
  >      )}
  >   </div>;
  > };
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ PORT=8146 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!
  $ curl -s --retry 5 --retry-connrefused --retry-delay 1 -H 'X-Loader: one' -H 'X-Render: two' http://127.0.0.1:8146/ | rg -o 'loader=[a-z]+ render=[a-z]+'
  loader=one render=two
  loader=one render=two
  $ curl -s -H 'X-Loader: three' -H 'X-Render: four' -H 'Accept: application/react.component' http://127.0.0.1:8146/ | rg -o 'loader=[a-z]+ render=[a-z]+'
  loader=three render=four
  $ ! rg -q 'no request context' server.log
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
