A static page whose client component calls Utopia.useRouter exports: SSG
renders through the router, so the hook finds its provider and reads the
pathname of the page being exported.

  $ mkdir -p app/where _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/where/page.re <<'EOF2'
  > module Where = {
  >   [@react.client.component]
  >   let make = (~label: string) => {
  >     let router = Utopia.useRouter();
  >     <p> {React.string(label ++ router.path)} </p>;
  >   };
  > };
  > let metadata = _ => Utopia_types.make_metadata(~title="Where", ());
  > [@react.component]
  > let make = () => <Where label="path: " />;
  > EOF2
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ _build/default/_utopia/server_main.exe --ssg
  SSG: rendering 1 static page(s)
    /where -> _utopia/static/where.html
  SSG: rendered 1 page(s) to _utopia/static/
  $ rg -o '<title>[^<]*</title>|path: /where' _utopia/static/where.html
  <title>Where</title>
  path: /where
