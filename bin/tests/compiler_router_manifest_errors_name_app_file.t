router-gen reads `# line` directives, so a manifest error names the app file
that declares the offending route, not the generated manifest.

Both pages pass the utopia pre-checks. The router rejects them because the
param at the first position has two names.

  $ mkdir -p "app/[id]" "app/[slug]/edit" _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ printf "let before request = request\nlet[@react.component] make ~before:_ () = React.null\n" > "app/[id]/page.ml"
  $ printf "let before request = request\nlet[@react.component] make ~before:_ () = React.null\n" > "app/[slug]/edit/page.ml"
  $ utopia.compiler > /dev/null
  $ export UTOPIA_ROOT="$(dirname "$OPAM_SWITCH_PREFIX")"
  $ export OCAMLPATH="$UTOPIA_ROOT/_build/install/default/lib"
  $ dune build --root . _utopia/Router.ml
  File "app/[slug]/edit/page.ml", line 1, characters 0-150:
  Error: router: route prefix parameters differ between /:id<string> and /:slug<string>/edit
  [1]
