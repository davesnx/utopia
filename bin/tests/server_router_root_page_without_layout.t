A root page without a root layout renders straight into the document. The old
router wrapped it in a pass-through layout; the router has no such wrapper.

  $ mkdir -p app/about _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/page.re <<'EOF'
  > let before = _request => ();
  > [@react.component]
  > let make = (~before as _) => <div> {React.string("home")} </div>;
  > EOF
  $ cat > app/about/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> {React.string("about")} </div>;
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ PORT=8123 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!
  $ curl -s --retry 5 --retry-connrefused --retry-delay 1 http://127.0.0.1:8123 | rg -o '<body>.*<div>home</div>'
  <body><div id="ssr-query-param" style="display:none"></div><div>home</div>
  $ curl -s http://127.0.0.1:8123/about | rg -o '<div>about</div>'
  <div>about</div>
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
