# Router Internals

## Architecture Overview

Utopia keeps the filesystem work: it scans `app/`, checks conventions and writes code. The `server-reason-react` (SRR) router matches requests, renders, and navigates in the browser.

```
Compiler                       Server                         Client
─────────────                  ─────────────                  ─────────────
app/ filesystem                Dream request handler          RouterClientRoot
    │                              │                              │
    ▼                              ▼                              ▼
Router_manifest.ml             Utopia_server.route_request    Utopia.useRouter()
Router_pages.ml                    │                          Utopia.Router.Link
    │                              ▼                              │
    ▼                          Utopia_router_dream.handler        ▼
Router.ml (router-gen)             │                          RouterReact.useNavigation
RouterRegistry.ml (router-gen)     ▼
                               RouterServer.Server.run
                               RouterServer.Adapter.reply
```

### Key source files

| File | Layer | Role |
|------|-------|------|
| `bin/compiler/Routes.ml` | Compiler | Filesystem scanning, route signature parsing |
| `bin/compiler/Generated_router.ml` | Compiler | Writes `Router_manifest.ml` and `Router_pages.ml` |
| `bin/compiler/Generated_routes.ml` | Compiler | Writes `Routes.ml`, `Routes_client.ml` (typed route builders), `Routes_server.ml` |
| `lib/utopia/Utopia_server.mlx` | Server | Request dispatch, API routes, server functions, document function |
| `lib/utopia/Utopia_router_dream.ml` | Server | Thin Dream handler over `RouterServer` |
| `lib/utopia/Utopia_request_context.ml` | Server | Request and cookie access for loaders, components and server functions |
| `lib/utopia/Utopia_html.mlx` | Server | The document: `<html>`, `<head>`, metadata tags |
| `lib/utopia/Utopia_route.ml` | Shared | `Route.t`: URL parsing and constructors |
| `lib/utopia/Utopia.re` | Shared | Public API: `useRouter`, `Router.Link`, `Route`, `Metadata` |
| `lib/utopia/esbuild.config.mjs` | Client build | Bundles the client entry and the client components of libraries |

`Utopia_router.re`, `Utopia_router_route.re`, `Utopia_router_link.re`, `Utopia_route_builder.mlx` and the `route_entry` code of `Utopia_server.mlx` are the old router. No request path and no export uses them. Generated `Routes_server` still references them through the page descriptors. They go in the deletion phase.

## Route Discovery and Code Generation

### Filesystem scanning

The compiler (`bin/compiler/compiler.ml`) scans `app/` for page and layout files. Directory names give route segments:

- `app/about/page.re` is `/about`
- `app/users/[id]/page.re` is `/users/:id<string>`
- `app/blog/[...slug]/page.re` is `/blog/:slug<string...>`
- `app/docs/[[...slug]]/page.re` is two routes: `/docs` and `/docs/:slug<string...>`, with one shared adapter

### Generated `Router_manifest.ml`

One printed `Router.make` expression. Every route and group carries a `# 1 "app/..."` line directive, so an error from `router-gen` names the `app/` file. Directories with a `layout.*` become `Router.group`. The root layout is `~layout` on `Router.make`. The root not-found page is `~notFound`: the `not-found.*` file, or a generated page with the text `Route not found`.

Dune rules run `server-reason-react.router-gen` on the manifest:

- `--mode handles` writes `Router.ml`: route types, `useRoute`, `useNavigation`, and a link per route. It is compiled for the browser and the server.
- `--mode registry` writes `RouterRegistry.ml`: the server matcher, `RouterRegistry.server`.

`router-gen` rejects routes it cannot accept, for example `app/[id]/page` next to `app/[slug]/edit/page`. Its error names the `app/` file through the line directive. Utopia adds no pre-check for these.

### Generated `Router_pages.ml`

Adapters between app files and the manifest. The router calls an adapter with every path param and loader result as labelled arguments. User pages do not take them, so the adapter forwards only `~before` (and `~children` for layouts). It also holds `page_metadata`: Page metadata by route id, for the document function. See "Router Pages Adapter" in `plan/primitives.md`.

### Generated `Routes.ml`, `Routes_client.ml`, `Routes_server.ml`

`Routes_client` keeps the typed route builders (`Routes.About.route`, `Routes.of_route`). They build `Utopia.Route.t` values. `Routes_server` and the page and layout registries are used by SSG (to list the static pages and their `paths`), API routes and the dev route index. Page requests do not use them.

## Server-Side Request Handling

### Request dispatch (`route_request`)

`Utopia_server.route_request` handles each request in this order:

1. Dev endpoints (`/_utopia/dev-events`), dev mode only.
2. Assets (`/target/`, `/dist/`, stylesheets).
3. API routes (paths under `api/`). An unknown path under `api/` answers with a JSON 404 and never reaches the router.
4. `POST`: server function call. The client posts to the current URL, so this works on any path.
5. In production, pre-rendered HTML in `_utopia/static/` for a document request.
6. The router: `Utopia_router_dream.handler`.

### The router handler

`Utopia_router_dream.handler` is a trimmed copy of the demo handler in SRR (`demo/dream-router/DreamRouter.ml`, commit `e29bb8c`). For one request it:

1. Wraps everything in `Utopia_request_context.with_render_context`, including the `Dream.stream` callbacks. A `before` loader and a component that renders while the body streams both read the request.
2. Builds a `RouterServer.ServerEngine.request`. `Accept: application/react.component` makes it an RSC navigation (`Rsc`); anything else is a document request. The headers `Router-Navigation-From`, `Router-Registry` and `Router-Base-Revision` give the navigation facts.
3. Runs `RouterServer.Server.run`: match, decode, run loaders, resolve the plan. An exception inside a loader or a render becomes an error response that carries only a diagnostic id. The id and the exception go to stderr (`[utopia.server] internal error <id>: ...`).
4. Passes the outcome to `RouterServer.Adapter.reply`, which gives status, headers and body. Utopia writes the body with its bootstrap modules.

The page cache is off (`pageCacheCapacity` is 0). Back and forward fetch the page again.

### Responses

| Request | Outcome | Response |
|---------|---------|----------|
| Document | `Full` | 200 (or the status of the plan) with the HTML document |
| Document | `Redirect` / `PermanentRedirect` | 303 / 308 with `Location` |
| Document, path ends with `/` | `PermanentRedirect` | 308 to the path without the slash |
| RSC | `Full` | `Router-Response: full`, the whole tree |
| RSC | `Patch` | `Router-Response: patch`, only the page, to graft at `replaceFrom` |
| RSC | `ReloadRequired` | 409: the client was built from another route table; it reloads |

Every response has `Vary: Accept`. RSC responses add `Router-Registry`, `Cache-Control: private, no-store`, `X-Location` and `X-Content-Type-Options: nosniff`.

Static segments are case-sensitive: `/About` does not match `/about`.

A patch is possible only when the shared part of the old and new branch is a layout that renders an outlet. Without a root layout, every RSC response is `full`.

### The document

The router calls the `document` hook with `~head` (the router metadata element) and the routed children. `Utopia_server.router_document` builds the page with `Utopia_html.html_page_with_head`:

- The title and tags come from the Page metadata of the matched route (`page_metadata` in `Router_pages.ml`), with the route params. The title falls back to the pathname.
- A 404 response uses the title `Not Found`.
- `~head` is placed last inside `<head>`. Utopia passes no router metadata, so it is empty today.

The SRR server provider does not render metadata. Without this hook a page has no title and no meta tags.

Layout metadata is not merged yet.

### Dev route index

In dev mode, a document request for `/` with no root page shows a list of the routes.

### Server functions

POST requests are handled by `handle_server_function_request` with `with_action_context`. It decodes the action arguments (body or multipart form data), runs the function, streams `application/react.action`, and sends pending cookies as `Set-Cookie`.

## Client-Side Router

### Document and hydration

The server renders the document to HTML with `ReactServerDOM.render_html` and embeds the RSC payload. `client_entry.re` reads `window.srr_stream` and hydrates the whole `document` with `ReactServerDOMEsbuild.createFromReadableStream ~callServer`. The payload contains `RouterClientRoot`, a client component from `server-reason-react.router`. It holds the navigation state. Because hydration passes `~callServer`, the router client finds it later and does not need its own.

### Client bundle

`esbuild.config.mjs` gives the SRR esbuild plugin the whole melange target (`_utopia/target`), not only the project folder. The plugin then finds `RouterClientRoot` and `RouterOutlet` in `target/node_modules/server-reason-react.router/`. `server-reason-react.router` is a library of `melange.emit`.

### Navigation

`RouterReact.useNavigation` gives `navigate ~history ~revalidate destination`. The client sends the registry fingerprint, its revision and the location it leaves. The server answers with `full`, `patch`, a redirect or `reload-required`. The router replaces only the changed part of the tree, keeps the layouts above it mounted, restores scroll, and updates the URL.

### `Utopia.useRouter` and `Utopia.Router.Link`

Both are wrappers in `Utopia.re`:

- `useRouter ()` reads `RouterReact.useLocation ()` for `path` and `route`, and `RouterReact.useNavigation ()` for `navigate`. `Utopia.Route.t` stays a Utopia value, so a server function can return it and `Routes.of_route` can match it. `navigate` turns it into a router destination (`RouterRuntime.destination ~path:(Route.href route)`). `~freshness:Revalidate` becomes `~revalidate:true`.
- `Router.Link` is a client component. It renders `RouterReact.link` with the destination of `to_`. A server component can use it, because its props are serializable.

On the server, a client component renders during SSR inside the router provider, so `useRouter` returns the location of the request. `navigate` raises there.

Generated `Router.<Route>.make` links are plain `<a>` when rendered by a server component, so they do not navigate on the client. Use `Utopia.Router.Link` for client navigation.

## SSE Connection (Dev Mode)

In development, `Utopia_dev_client` keeps a Server-Sent Events connection to `/_utopia/dev-events`. It drives:

- **Build state updates**: the overlay shows a progress bar during rebuilds and error modals for build failures.
- **Auto-reload**: when a build goes from not healthy to healthy, the page reloads with `window.location.reload()`.
- **Reconnection**: when the connection drops (server restart), the client shows a progress bar and reloads once reconnected.

The SSE connection does not depend on the router.

## React Server Components Integration

### Server functions

Server functions are transported by `Utopia_call_server.callServer`. It is passed as `~callServer` when the page hydrates. The router client reuses it for navigation responses, so a server function in a page reached by client navigation runs.

### Server function results

A server function can return `Utopia.Route.t`. The wire format is the Utopia route record (`{"pathname":...,"request_path":...,"href":...}`). The client then calls `router.navigate` with it.
