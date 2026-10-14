A static page that reads markdown frontmatter exports it. The exported page
shows the same frontmatter as the live dev server. The dev server renders the
page; without --dev it would serve the exported file.

  $ mkdir -p app/docs _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/page.ml <<'EOF'
  > let makeProps () = ()
  > let make () =
  >   match Utopia_markdown_api.frontmatter ~path:"/docs" with
  >   | Some [ (_, Utopia_markdown_api.String title) ] ->
  >       React.string ("card: " ^ title)
  >   | _ -> React.string "no frontmatter"
  > EOF
  $ cat > app/docs/page.md <<'EOF'
  > ---
  > heading: Hello Card
  > ---
  > 
  > # Docs
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ _build/default/_utopia/server_main.exe --ssg > /dev/null
  $ rg -m1 -o 'card: Hello Card|no frontmatter' _utopia/static/index.html
  card: Hello Card
  $ PORT=8148 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe --dev > server.log 2>&1 &
  $ server_pid=$!
  $ curl -s --retry 5 --retry-connrefused --retry-delay 1 http://127.0.0.1:8148/ | rg -m1 -o 'card: Hello Card|no frontmatter'
  card: Hello Card
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
