The router reserves some labels for its own generated arguments. A route param
with one of those names fails at compile time and names the app file.

  $ mkdir -p "app/notes/[children]" _utopia
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ printf "let before request = request\nlet page = ()\n" > "app/notes/[children]/page.ml"
  $ utopia.compiler 2>&1 | rg -F 'reserved router label'
      - app/notes/[children]/page.ml: parameter 'children' is a reserved router label; rename the segment
  $ test ! -f _utopia/Router_manifest.ml

A param named like the loader result clashes when the page has a `before` export.

  $ mkdir -p "app/posts/[before]"
  $ printf "let before request = request\nlet page = ()\n" > "app/posts/[before]/page.ml"
  $ utopia.compiler 2>&1 | rg -F 'loader result'
      - app/posts/[before]/page.ml: parameter 'before' clashes with the `before` loader result; rename the segment
