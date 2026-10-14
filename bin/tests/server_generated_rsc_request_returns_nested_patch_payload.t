  $ mkdir -p app/about/team app/about/history _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/layout.re <<'EOF'
  > [@react.component]
  > let make = (~children) => <div className="shell"> children </div>;
  > EOF
  $ cat > app/about/layout.re <<'EOF'
  > [@react.component]
  > let make = (~children) => <section className="about"> children </section>;
  > EOF
  $ cat > app/about/team/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> <h1> {React.string("Team")} </h1> </div>;
  > EOF
  $ cat > app/about/history/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> <h1> {React.string("History")} </h1> </div>;
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build @melange _utopia/server_main.exe > /dev/null
  $ PORT=8108 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!
  $ curl -s -D headers.txt -o /dev/null --retry 5 --retry-connrefused --retry-delay 1 -H 'Accept: application/react.component' http://127.0.0.1:8108/about/team
  $ registry=$(grep -oP 'Router-Registry: \K\S+' headers.txt)
  $ curl -i -s -H 'Accept: application/react.component' -H "Router-Registry: $registry" -H 'Router-Base-Revision: 1' -H 'Router-Navigation-From: /about/team' http://127.0.0.1:8108/about/history > response.txt
  $ rg -o 'HTTP/1.1 200 OK|Content-Type: application/react.component|Router-Response: patch|X-Location: /about/history|"replaceFrom":"[^"]*"|"payload":\["\$","div",null,\{"children":\["\$","h1",null,\{"children":"History"\}\]\}\]' response.txt
  HTTP/1.1 200 OK
  Content-Type: application/react.component
  Router-Response: patch
  X-Location: /about/history
  "replaceFrom":"7:group:0"
  "payload":["$","div",null,{"children":["$","h1",null,{"children":"History"}]}]

The patch replaces the page inside the about group. Neither layout is sent:
  $ ! rg -q 'className":"about"|className":"shell"' response.txt
  $ ! rg -q 'Async exception|InnerHtml does not exist in RSC' server.log
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
