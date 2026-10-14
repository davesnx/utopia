The router redirects a path with a trailing slash to the canonical path with
308, and matches static segments case-sensitively.

  $ mkdir -p app/about _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/about/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> {React.string("about")} </div>;
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ PORT=8143 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!
  $ curl -i -s --retry 5 --retry-connrefused --retry-delay 1 http://127.0.0.1:8143/about/ | rg -o 'HTTP/1.1 308|Location: \S+'
  HTTP/1.1 308
  Location: /about
  $ curl -i -s 'http://127.0.0.1:8143/about/?a=1' | rg -o 'HTTP/1.1 308|Location: \S+'
  HTTP/1.1 308
  Location: /about?a=1
  $ curl -i -s http://127.0.0.1:8143/about | rg 'HTTP/1.1'
  HTTP/1.1 200 OK
  $ curl -i -s http://127.0.0.1:8143/About | rg 'HTTP/1.1'
  HTTP/1.1 404 Not Found
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
