  $ mkdir -p app/home _utopia
  $ printf "(lang dune 3.8)\n(using melange 0.1)\n" > dune-project
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ cat > app/home/page.re <<'EOF'
  > [@react.component]
  > let make = () => <div> {React.string("hello")} </div>;
  > EOF
  $ utopia.compiler > /dev/null
  $ dune build _utopia/server_main.exe > /dev/null
  $ PORT=8102 HOST=127.0.0.1 NO_LOG=1 _build/default/_utopia/server_main.exe > server.log 2>&1 &
  $ server_pid=$!
  $ curl -i -s --retry 5 --retry-connrefused --retry-delay 1 -H 'Accept: application/react.component' http://127.0.0.1:8102/home > response.txt
  $ rg -o 'HTTP/1.1 200 OK|Content-Type: application/react.component|Router-Response: full|Cache-Control: private, no-store|Vary: Accept|X-Content-Type-Options: nosniff|X-Location: /home' response.txt
  HTTP/1.1 200 OK
  Content-Type: application/react.component
  Router-Response: full
  Cache-Control: private, no-store
  Vary: Accept
  X-Content-Type-Options: nosniff
  X-Location: /home
  $ rg -o '"canonicalUrl":"/home"|"status":200|"matches":\[\{"routeId":"Home_page","parameters":\[\]\}\]|"payload":\["\$","div",null,\{"children":"hello"\}\]' response.txt
  "canonicalUrl":"/home"
  "status":200
  "matches":[{"routeId":"Home_page","parameters":[]}]
  "payload":["$","div",null,{"children":"hello"}]
  $ kill $server_pid 2>/dev/null || true
  $ wait $server_pid 2>/dev/null || true
