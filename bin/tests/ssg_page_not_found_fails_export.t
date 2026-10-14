A static page whose request the router does not answer with 200 fails the
export. The path "a/b" gives the target /blog/a/b, which no route matches, so
the router answers with the not-found page. A static file cannot carry that
status, so SSG reports the target and the status, and exits with a failure.

  $ mkdir -p "app/blog/[slug]" _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > 'app/blog/[slug]/page.ml' <<'EOF'
  > let paths () = [ [ ("slug", "ok") ]; [ ("slug", "a/b") ] ]
  > let makeProps () = ()
  > let make () = React.string "blog post"
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ _build/default/_utopia/server_main.exe --ssg > /dev/null 2> ssg.err
  [1]
  $ rg -o 'SSG: /blog/a/b answered 404; only 200 pages can be exported' ssg.err
  SSG: /blog/a/b answered 404; only 200 pages can be exported
  $ test -f _utopia/static/blog/ok.html && echo ok-rendered
  ok-rendered
  $ test ! -f _utopia/static/blog/a/b.html && echo no-file-for-404
  no-file-for-404
