Without a not-found file, an unknown route answers 404 with the text utopia
used before, inside the root layout and the document.

  $ mkdir -p app _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/layout.re <<'EOF'
  > [@react.component]
  > let make = (~children) => <div className="shell"> children </div>;
  > EOF
  $ cat > app/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> {React.string("home")} </div>;
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ PORT=8144 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!
  $ curl -i -s --retry 5 --retry-connrefused --retry-delay 1 http://127.0.0.1:8144/nothing > response.txt
  $ rg -o 'HTTP/1.1 404 Not Found|<title>Not Found</title>|<div class="shell">Route not found</div>' response.txt
  HTTP/1.1 404 Not Found
  <title>Not Found</title>
  <div class="shell">Route not found</div>
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
