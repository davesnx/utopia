A `before` loader that raises answers 500 with the default error page, inside the
root layout. The response carries no exception text. The server logs the
exception under a diagnostic id.

  $ mkdir -p app _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/layout.re <<'EOF'
  > [@react.component]
  > let make = (~children) => <div className="shell"> children </div>;
  > EOF
  $ cat > app/page.re <<'EOF'
  > let before = _request => failwith("secret loader failure");
  > [@react.component]
  > let make = (~before as _) => <div> {React.string("home")} </div>;
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ PORT=8147 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!
  $ curl -s -o /dev/null --retry 5 --retry-connrefused --retry-delay 1 http://127.0.0.1:8147/missing
  $ curl -i -s http://127.0.0.1:8147/ > response.txt
  $ rg -o 'HTTP/1.1 500 Internal Server Error|<div class="shell">Internal Server Error</div>' response.txt
  HTTP/1.1 500 Internal Server Error
  <div class="shell">Internal Server Error</div>
  $ ! rg -q 'secret loader failure' response.txt
  $ rg -o '\[utopia.server\] internal error [0-9]+: Failure\("secret loader failure"\)' server.log | sed 's/error [0-9]*:/error ID:/'
  [utopia.server] internal error ID: Failure("secret loader failure")
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
