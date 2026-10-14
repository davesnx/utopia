The generated router builds on both sides: the registry and the page adapters
natively, the router handles for the browser. Nothing serves from them yet.
The fixture covers a static page, a loader page, a markdown page, a catch-all,
an optional catch-all, a layout with a param and a route group.

  $ mkdir -p app/about app/guide "app/docs/[...slug]" "app/help/[[...path]]" "app/teams/[team]" "app/(marketing)/pricing" _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ printf "let[@react.component] make ~children () = children\n" > app/layout.ml
  $ printf "let[@react.component] make ~children () = children\n" > "app/teams/[team]/layout.ml"
  $ printf "let[@react.component] make ~children () = children\n" > "app/(marketing)/layout.ml"
  $ printf "let[@react.component] make () = React.string \"missing\"\n" > app/not-found.ml
  $ printf "let before request = request\nlet[@react.component] make ~before:_ () = React.null\n" > app/page.ml
  $ printf "let[@react.component] make () = React.null\n" > app/about/page.ml
  $ printf "# Guide\n" > app/guide/page.md
  $ printf "let before request = request\nlet[@react.component] make ~before:_ () = React.null\n" > "app/docs/[...slug]/page.ml"
  $ printf "let before request = request\nlet[@react.component] make ~before:_ () = React.null\n" > "app/help/[[...path]]/page.ml"
  $ printf "let paths () = [ [ (\"team\", \"core\") ] ]\nlet[@react.component] make () = React.null\n" > "app/teams/[team]/page.ml"
  $ printf "let[@react.component] make () = React.null\n" > "app/(marketing)/pricing/page.ml"
  $ utopia.compiler > /dev/null

An optional catch-all becomes two routes that share one adapter.

  $ grep -F 'Help_path_page' _utopia/Router_manifest.ml
  Router.route Help_path_page_empty ~page:Router_pages.Help_path_page ~loader:Router_pages.Help_path_page_loader ~loaderAs_:before ~path:"/help";
  Router.route Help_path_page ~page:Router_pages.Help_path_page ~loader:Router_pages.Help_path_page_loader ~loaderAs_:before ~path:"/help/:path<string...>";

  $ export UTOPIA_ROOT="$(dirname "$OPAM_SWITCH_PREFIX")"
  $ export OCAMLPATH="$UTOPIA_ROOT/_build/install/default/lib"
  $ dune build --root . _utopia/RouterRegistry.ml _utopia/Router.ml
  $ grep -o 'Endpoint.make ~id:"[A-Za-z_]*"' _build/default/_utopia/RouterRegistry.ml
  Endpoint.make ~id:"About_page"
  Endpoint.make ~id:"Docs_slug_page"
  Endpoint.make ~id:"Guide_page"
  Endpoint.make ~id:"Help_path_page_empty"
  Endpoint.make ~id:"Help_path_page"
  Endpoint.make ~id:"Page"
  Endpoint.make ~id:"Marketing_pricing_page"
  Endpoint.make ~id:"Teams_team_page"
  $ dune build --root . _utopia/server_main.exe
  $ dune build --root . _utopia/target/_utopia/Router.re.js
  $ test -f _build/default/_utopia/target/_utopia/Router.re.js
