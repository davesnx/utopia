  $ mkdir -p app _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/page.md <<'EOF'
  > ---
  > title: Full Metadata
  > description: Markdown description
  > keywords:
  >   - ocaml
  >   - rsc
  > authors:
  >   - Ada Lovelace
  > canonical: https://example.test/full
  > robots:
  >   index: false
  >   follow: true
  >   no_archive: true
  > open_graph:
  >   title: OG Title
  >   description: OG Description
  >   url: https://example.test/og
  >   site_name: Utopia Site
  >   locale: en_US
  >   og_type: article
  >   images:
  >     - url: /og.png
  >       alt: OG Alt
  >       width: 1200
  >       height: 630
  > twitter:
  >   card: summary_large_image
  >   title: Twitter Title
  >   description: Twitter Description
  >   site: '@utopia'
  >   creator: '@ada'
  >   images:
  >     - /twitter.png
  > icons:
  >   - href: /favicon.ico
  >     rel: icon
  >     sizes: 32x32
  >     mime_type: image/x-icon
  > verification:
  >   google: google-token
  > ---
  > 
  > # Body
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ PORT=8127 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!
  $ curl -s --retry 5 --retry-connrefused --retry-delay 1 http://127.0.0.1:8127/ > response.html
  $ rg -q '<title>Full Metadata</title>' response.html
  $ rg -q '<meta name="description" content="Markdown description"' response.html
  $ rg -q '<meta name="keywords" content="ocaml, rsc"' response.html
  $ rg -q '<meta name="author" content="Ada Lovelace"' response.html
  $ rg -q '<link rel="canonical" href="https://example.test/full"' response.html
  $ rg -q '<meta name="robots" content="noindex, follow, noarchive"' response.html
  $ rg -q '<meta property="og:title" content="OG Title"' response.html
  $ rg -q '<meta property="og:image" content="/og.png"' response.html
  $ rg -q '<meta property="og:image:width" content="1200"' response.html
  $ rg -q '<meta name="twitter:card" content="summary_large_image"' response.html
  $ rg -q '<meta name="twitter:image" content="/twitter.png"' response.html
  $ rg -q '<link rel="icon" href="/favicon.ico" sizes="32x32" type="image/x-icon"' response.html
  $ rg -q '<meta name="google-site-verification" content="google-token"' response.html
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
