The router does not allow a group path that holds a catch-all segment, so a
layout inside a catch-all directory fails at compile time and names the file.

  $ mkdir -p "app/docs/[...slug]" "app/help/[[...path]]" _utopia
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ printf "let before request = request\nlet page = ()\n" > "app/docs/[...slug]/page.ml"
  $ printf "let layout = ()\n" > "app/docs/[...slug]/layout.ml"
  $ printf "let before request = request\nlet page = ()\n" > "app/help/[[...path]]/page.ml"
  $ printf "let layout = ()\n" > "app/help/[[...path]]/layout.ml"
  $ utopia.compiler 2>&1 | rg -F 'catch-all directory'
      - app/docs/[...slug]/layout.ml: a layout cannot live in a catch-all directory; move it above the catch-all segment
      - app/help/[[...path]]/layout.ml: a layout cannot live in a catch-all directory; move it above the catch-all segment
  $ test ! -f _utopia/Router_manifest.ml
