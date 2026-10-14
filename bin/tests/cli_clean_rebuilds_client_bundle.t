`utopia clean --build-outputs` deletes the client bundle. The next build has to
make it again, even when no input changed. A stub node stands in for esbuild.
Like the real script, it writes into the source tree from dune's build
directory.

  $ mkdir -p app bin _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ printf '{"name":"utopia-test","private":true}\n' > package.json
  $ printf "let[@react.component] make () = React.string \"home\"\n" > app/page.ml
  $ printf '#!/bin/sh\nmkdir -p ../../_utopia/dist\necho js > ../../_utopia/dist/bootstrap.js\n' > bin/node
  $ chmod +x bin/node
  $ export PATH="$PWD/bin:$PATH"
  $ export UTOPIA_ROOT="$(dirname "$OPAM_SWITCH_PREFIX")"
  $ export OCAMLPATH="$UTOPIA_ROOT/_build/install/default/lib"
  $ utopia.compiler > /dev/null
  $ dune build --root . _utopia/.esbuild_stamp 2> /dev/null
  $ test -f _utopia/dist/bootstrap.js && echo first-build
  first-build

  $ utopia clean --build-outputs > /dev/null
  $ test ! -e _utopia/dist && echo cleaned
  cleaned
  $ utopia.compiler > /dev/null
  $ dune build --root . _utopia/.esbuild_stamp 2> /dev/null
  $ test -f _utopia/dist/bootstrap.js && echo rebuilt
  rebuilt
