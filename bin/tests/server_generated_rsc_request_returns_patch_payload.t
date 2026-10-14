  $ mkdir -p app/home app/about _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/layout.re <<'EOF'
  > [@react.component]
  > let make = (~children) => <div className="shell"> children </div>;
  > EOF
  $ cat > app/home/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> <h1> {React.string("Home")} </h1> </div>;
  > EOF
  $ cat > app/about/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> <h1> {React.string("About")} </h1> </div>;
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build @melange _utopia/server_main.exe > /dev/null
  $ PORT=8106 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!

The client sends the registry it was built from, the revision it shows and the
location it navigates from. The registry value comes from any earlier response.
  $ curl -s -D headers.txt -o /dev/null --retry 5 --retry-connrefused --retry-delay 1 -H 'Accept: application/react.component' http://127.0.0.1:8106/home
  $ registry=$(grep -oP 'Router-Registry: \K\S+' headers.txt)
  $ curl -i -s -H 'Accept: application/react.component' -H "Router-Registry: $registry" -H 'Router-Base-Revision: 1' -H 'Router-Navigation-From: /home' http://127.0.0.1:8106/about > response.txt
  $ rg -o 'HTTP/1.1 200 OK|Content-Type: application/react.component|Router-Response: patch|X-Location: /about|"baseRevision":"1"|"replaceFrom":"4:root"|"payload":\["\$","div",null,\{"children":\["\$","h1",null,\{"children":"About"\}\]\}\]' response.txt
  HTTP/1.1 200 OK
  Content-Type: application/react.component
  Router-Response: patch
  X-Location: /about
  "baseRevision":"1"
  "replaceFrom":"4:root"
  "payload":["$","div",null,{"children":["$","h1",null,{"children":"About"}]}]

The patch carries only the page. The root layout stays mounted on the client:
  $ ! rg -q 'shell' response.txt
  $ ! rg -q 'Async exception|InnerHtml does not exist in RSC' server.log
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
