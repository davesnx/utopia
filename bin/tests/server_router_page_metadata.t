The document head carries the Page metadata of the matched route: a title and
meta tags from a metadata function that reads the route params, and the pathname
as the title of a page without metadata.

  $ mkdir -p app/plain "app/posts/[slug]" _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > "app/posts/[slug]/page.re" <<'EOF'
  > let before = _request => ();
  > let metadata = params => {
  >   let slug = List.assoc("slug", params);
  >   Utopia_types.make_metadata(
  >     ~title="Post " ++ slug,
  >     ~description="About " ++ slug,
  >     (),
  >   );
  > };
  > [@react.component]
  > let make = (~before as _) => <div> {React.string("post")} </div>;
  > EOF
  $ cat > app/plain/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> {React.string("plain")} </div>;
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ PORT=8145 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!
  $ curl -s --retry 5 --retry-connrefused --retry-delay 1 http://127.0.0.1:8145/posts/first | rg -o '<title>[^<]*</title>|<meta name="description" content="[^"]*"'
  <title>Post first</title>
  <meta name="description" content="About first"
  $ curl -s http://127.0.0.1:8145/plain | rg -o '<title>[^<]*</title>'
  <title>/plain</title>
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
