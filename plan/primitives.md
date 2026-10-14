# Primitives

Canonical glossary of concepts in utopia. Every term used in specs, plans, or code should have a single definition here. When a concept is added or modified anywhere in the project, this file must be updated.

## Core Concepts

### App Directory
The project-root `app/` directory is the canonical route root. It unifies page routes and API routes under one filesystem tree.

Route intent is inferred by filename:
- `page.re|.ml|.mlx` (and `page.md` for markdown) defines a page route
- `route.re|.ml|.mlx` defines an API route

`pages/` and `api/` are legacy roots planned for deprecation after app-directory migration. During the compatibility window, the compiler still reads legacy roots when `app/` is absent. If both models are present, `app/` wins and the compiler emits a warning that legacy roots were ignored.

### Page
A file named `page.re`, `page.ml`, `page.mlx`, or `page.md` inside `app/` that maps to a URL route. Pages are always **server components**. A page's minimal contract is a single `make` function that returns `React.element`. Path is inferred from the filesystem directory path, layout is inferred from the directory ancestry.

Supported file types: `.re`, `.ml`, `.mlx` (code pages) and `.md` (markdown pages).

A page may export an optional `metadata` function that returns `Utopia_types.metadata` (record with `title : string option` and `description : string option`). The function receives `(string * string) list` params and can compute metadata dynamically. Static pages ignore the params with `_params`. The compiler detects the export and the server uses it to render `<title>` and `<meta name="description">` in `<head>`. If a page also exports bare `let title` or `let description` alongside `metadata`, the compiler emits a warning.

Additional planned exports: `head` (custom head elements).

### Layout
A file named `layout.re`, `layout.ml`, or `layout.mlx` placed in any directory under `app/`. Layouts wrap all child pages and nested layouts within that directory. Layouts compose top-down: a root `app/layout.re` wraps `app/about/layout.re` which wraps `app/about/team/page.re`.

A layout receives `children` (the rendered child page or nested layout) as its primary prop, plus route context (path, params) for navigation-aware rendering.

Only code pages can be layouts (no `.md` layouts). Exactly one layout per directory; conflicts are compile-time errors.

### Not-found Page
A file named `not-found.re`, `not-found.ml`, or `not-found.mlx` placed at the root of `app/`. Rendered with a 404 HTTP status when no page route matches the request URL. Similar to Next.js's `not-found.js` convention.

The not-found page is wrapped by the root layout (if one exists), providing consistent visual framing. It participates in the RSC router tree for client-side navigation and streams HTML with the standard RSC pipeline.

Only one not-found file is allowed at the root level; duplicates are compile-time errors. Only code pages can be not-found pages (no `.md`). The not-found page does not define a route and is not included in `Routes.get_all()` metadata.

In dev mode, the root path `/` still shows the dev route index when no root page exists. In production, unmatched routes (including root when no root page exists) render the not-found page.

### App-local Module
A non-reserved code module (`.re`, `.ml`, or `.mlx`) under `app/` whose basename is not one of `page`, `layout`, `route`, `_middleware`, or `not-found`. App-local modules do not define routes.

They are support modules available to `page.*` and `layout.*` files in the same directory scope (the module's directory and descendants). Example: `app/button.mlx` exposes `Button` to pages/layouts under `app/**`.

### Route
A URL path derived from a page's filesystem location. Routes are generated at compile time by the compiler. The router serves them from the Router Manifest. A path that ends with a slash redirects with 308 to the path without it, and static segments are case-sensitive.

### Route Value (`Utopia.Route.t`)
An opaque navigable route value exposed through the generated `Utopia` module. A route value carries a canonical pathname plus encoded query/hash state. User-facing navigation APIs such as `Utopia.Router.Link` and `Utopia.useRouter().navigate(...)` accept `Utopia.Route.t` instead of raw strings. The route API also exposes decoded `query_entries` and `hash` accessors for generated route matching.

### Router Manifest (`_utopia/Router_manifest.ml`)
One printed `Router.make` expression that describes every page route for the `server-reason-react` router. The compiler writes it from the scanned `app/` tree (`Generated_router`). It is OCaml syntax but is never compiled: `server-reason-react.router-gen` reads it in a dune rule and produces `Router.ml` (types, links and hooks for the browser and the server) and `RouterRegistry.ml` (the server matcher).

- Page route: `Router.route <Name> ~page:Router_pages.<Name> ~path:"..."`. A `before` export adds `~loader:Router_pages.<Name>_loader ~loaderAs_:before`.
- Directory with a `layout.*`: `Router.group ~path ~layout`. A directory without a layout only adds to the path of its routes. The root layout is `~layout` on `Router.make`; the root not-found page is `~notFound`.
- Route names come from the file path (`app/notes/[tag]/page.mlx` gives `Notes_tag_page`; the root page gives `Page`). Static segments are lower-cased.
- `[...slug]` is `:slug<string...>`. `[[...slug]]` becomes two routes (`<Name>_empty` and `<Name>`) that share one adapter. Every other `[id]` is `:id<string>`.
- Every route and group carries a `# 1 "app/..."` line directive, so a `router-gen` error names the `app/` file.
- API routes and middleware are not part of the manifest.

Utopia checks the constraints it can know before `router-gen` runs: param names that clash with router labels, and a layout inside a catch-all directory (`Diagnostics.router_manifest_errors`). The router adds its own checks (duplicate and ambiguous paths, differing param names at one position). The router serves every page request from the manifest, through `RouterRegistry.server`.

### Router Pages Adapter (`_utopia/Router_pages.ml`)
Generated native module with one nested module per router attachment. The router calls attachments with every path param and loader result as required labelled arguments. User pages do not take them, so an adapter ignores the params, forwards only `~before` (and `~children` for layouts) to the user's `Pages__*` module, and wraps the result with `Utopia_rsc.wrap_raw_inner_html_element`.

- `<Name>`: page adapter. A markdown page renders its parsed body inside `<main>`.
- `<Name>_loader`: wraps the `before` export as `RouterRuntime.Loader.Data`, reading the request from `Utopia_request_context`.
- `<Layout name>`: layout adapter. Takes the path params of its directory chain.
- `Not_found`: root not-found adapter. Without a `not-found.*` file it renders the text `Route not found`.
- `page_metadata`: Page metadata by route id: the `metadata` export of a code page, or a function over the frontmatter of a markdown page. The document function reads it for the title and tags of the matched route. An optional catch-all has two route ids that share one entry.
- `App_error`: root error policy. Utopia has no application errors yet, so its error type is `unit`. The router generator needs a typed root error policy; without one the registry has a non-generalizable type.

The compiler copies `Router.ml` and `Router_pages.ml` into `_utopia/native/` (pages library) and builds `RouterRegistry.ml` in the generated routes server library.

### Generated Routes Module (`Utopia.Routes`)
A generated module tree emitted into `_utopia/Routes.ml`. It mirrors the collected page route hierarchy and is the canonical way for user code to construct `Utopia.Route.t` values. Static routes expose `route` values; dynamic routes expose typed `make` builders derived from filename params. The module also emits `type t` plus `Routes.of_route`, which decodes a `Utopia.Route.t` back into the matching route constructor and its typed params/query/hash payload.

For native server wiring, the generated `Routes` surface also includes metadata loaders such as `Routes.get_all` (pages) and `Routes.Api.get_all` (API), while keeping client-safe route construction APIs available for Melange builds.

### Route Schema
An optional code file under project-root `routes/` whose path mirrors a collected route path (for example `routes/index.re`, `routes/notes/index.re`, or `routes/users/[id].re`). A route schema can define `module Params`, `module Query`, and/or `module Hash`.

- `Params` customizes typed path-param encoding/decoding for dynamic routes. It must provide both `encode` and `decode`, using the low-level helper variants in `Utopia_route.Params` so the schema file does not create a module cycle back through `Utopia.Routes`.
- `Query` and `Hash` customize typed query/hash encoding/decoding. Each declared module must provide both `encode` and `decode`.

The generated `Utopia.Routes` builder/parser exposes these schema modules back to user code as `Route_params`, `Route_query`, and `Route_hash` nested modules, and `Utopia.Routes.of_route` uses the corresponding `decode` functions during typed route matching.

### Route Segment
A single component of a route path. Types:
- **Static**: literal path component (e.g., `about` from `app/about/page.re`). Matched case-insensitively at request time.
- **Param (Single)**: dynamic segment matching one path component (e.g., `[id]`)
- **Param (Catch-all)**: dynamic segment matching one or more components (e.g., `[...slug]`)
- **Param (Optional catch-all)**: dynamic segment matching zero or more components (e.g., `[[...slug]]`)

### Group Segment
A directory name wrapped in parentheses (e.g., `(marketing)`). Invisible in the URL path. Used to organize pages without affecting routing. Follows Next.js route group conventions.

### Parallel Slot
A directory name starting with `@` (e.g., `@sidebar`). Ignored for URL path generation. Reserved for future parallel route rendering.

### Page Metadata (`Utopia_types.metadata`)
A record returned by a page's `metadata` function. The server resolves it at request time and renders the corresponding tags in `<head>`. Use `Utopia_types.empty_metadata` as a base and override only the fields you need via functional update (`{ Utopia_types.empty_metadata with title = Some "..." }`). When no metadata function is exported, `<title>` falls back to the route pattern (code pages) or source file path (markdown pages).

Markdown pages derive the same Page Metadata shape from Frontmatter through the Markdown Pipeline. The Markdown Pipeline represents that extracted value as `Utopia_markdown.page_metadata`; the runtime adapts it into `Utopia_types.metadata` before HTML rendering.

Fields:
- `title : string option` — document `<title>`
- `description : string option` — `<meta name="description">`
- `keywords : string list` — `<meta name="keywords">`
- `authors : string list` — `<meta name="author">` (one per entry)
- `canonical : string option` — `<link rel="canonical">`
- `robots : robots option` — `<meta name="robots">` (index, follow, noarchive directives)
- `open_graph : open_graph option` — Open Graph tags (`og:title`, `og:description`, `og:image`, etc.)
- `twitter : twitter option` — Twitter Card tags (`twitter:card`, `twitter:title`, `twitter:image`, etc.)
- `icons : icon list` — `<link rel="icon">` / `<link rel="apple-touch-icon">` entries
- `verification : (string * string) list` — site verification tags (google, yandex, yahoo, or custom)

### Generated Route Registries
Generated OCaml route metadata loaders used by the runtime instead of TSV manifests. `Routes.get_all ()` returns page route metadata; `Routes.Api.get_all ()` returns API route metadata.

The generated server runtime joins these metadata values with compiled module registries and does not parse `_utopia/routes.manifest` or `_utopia/api.manifest`.

### Matcher Format
The server-side representation of route segments, used in generated route metadata (`matcher`). Differs from filesystem naming:
- Static: `about` (same)
- Single param: `:id` (filesystem: `[id]`)
- Catch-all: `*slug` (filesystem: `[...slug]`)
- Optional catch-all: `**slug` (filesystem: `[[...slug]]`)

### Conflict Key
A normalized route pattern (with param names stripped) used to detect ambiguous routes. Two pages that produce the same conflict key are a compile-time error.

### Frontmatter
YAML metadata block at the top of a markdown page, delimited by `---`. Frontmatter is generic metadata, not route/layout/SSG control in the current markdown plan scope.

Extraction semantics:
- candidate block only when file starts with `---` and has a closing `---`
- parse with `Yaml`
- only object/map roots are treated as frontmatter
- parse failure or non-object root triggers warning + fallback to unchanged markdown body
- duplicate keys are last-key-wins

Page Metadata keys:
- `title`, `description`, and `canonical` use top-level string scalars
- `keywords`, `authors`, and `twitter.images` use a string or string list
- `robots` uses an object with optional `index`, `follow`, and `no_archive` booleans
- `open_graph` uses an object with optional `title`, `description`, `url`, `site_name`, `locale`, `og_type`, and `images`; each image is either a URL string or an object with required `url` plus optional `alt`, `width`, and `height`
- `twitter` uses an object with optional `card`, `title`, `description`, `site`, `creator`, and `images`
- `icons` uses an icon object or list of icon objects with required `href` plus optional `rel`, `sizes`, and `mime_type`; a string is accepted as an icon `href`
- `verification` uses an object whose string values become provider tokens
- all keys remain available as generic frontmatter metadata through `Utopia.Markdown.frontmatter ~path`; unrecognized or incorrectly-shaped metadata keys are ignored by Page Metadata derivation

The checked-in `demo/blog/` uses the shared `Utopia_markdown.extract_frontmatter` pipeline in `demo/blog/lib/blog_data.ml` for post metadata/body splitting.

## Components

### Server Component
The default component type. Rendered on the server using `server-reason-react`. Server components can be async and fetch data directly during rendering (the component IS the loader). They are compiled with the native OCaml toolchain.

### Client Component
A module annotated with `[@react.client.component]`. Compiled with **melange** to JavaScript and shipped to the browser. Props crossing the server-client boundary must be serializable via `melange-json` / `melange-json-native` and, since the SRR pin with `rsc-native`, via `[@@deriving rsc]` (the client component ppx calls `<type>_to_rsc`). `Utopia.Route.t` and the navigation history and freshness types provide `to_rsc` and `of_rsc`.

Pages are always server components. To create a fully interactive page, a page's `make` function returns a client component directly.

### Server Function
A function annotated with `[@react.server.function]`. Executes on the server but can be called from client components. The PPX generates a unique ID, registers the function in a server-side registry, and on the client side creates a proxy via `ReactServerDOMEsbuild.createServerReference`. Server functions enable progressive enhancement: forms work without JavaScript (POST to the same page), and with JavaScript, the client calls the server function directly and receives an RSC response.

Server functions can return `Utopia.Route.t` values. Action responses serialize those route values as `{ pathname; request_path; href }`, which lets client code navigate with the typed route object it received instead of reconstructing a string path.

Because Utopia compiles page modules through both native and Melange build paths, page-level form actions must use SRR's explicit action encoding, not a bare function value. Supported page syntax is a platform-guarded action value such as `switch%platform () { | Server => \`Function(action) | Client => "" }`.

Action POST requests use the server-function registry generated into `_utopia/native/FunctionReferences.re`. Utopia accepts `X-Action-ID` as its canonical request header and also recognizes SRR's upstream `ACTION_ID` header for compatibility. Successful POST responses stream `application/react.action` payloads via `ReactServerDOM.create_action_response`.

Client-side direct server-function calls use `ReactServerDOMEsbuild.encodeReply` to choose the request body format. Ordinary argument lists post as encoded `text/plain` bodies, while `Js.FormData.t` arguments post as multipart form-data so the server can decode them with `ReactServerDOM.decodeFormDataReply`.

### RSC Payload (React Flight Protocol)
A binary stream format produced by server-reason-react's `ReactServerDOM` when rendering server components. Contains the serialized component tree with references to client components (by module ID) rather than their code. The client reads this stream via `ReactServerDOMEsbuild.createFromFetch` to reconstruct the UI.

### Client Component Manifest (`bootstrap.js`)
A generated JavaScript file that maps client component module IDs to `React.lazy(() => import(...))` calls. Populated into `window.__client_manifest_map` at runtime. Generated by `server-reason-react.extract_client_components` scanning Melange output for `// extract-client` markers.

### esbuild Plugin (`server-reason-react-esbuild-plugin`)
An esbuild plugin that runs `extract_client_components` before bundling and prepends the bootstrap import to entry points. Configured via `esbuild.config.mjs` generated by the compiler. Runs as a dune rule.

## Build System

### Compiler (`utopia.compiler`)
Scans route sources recursively, preferring canonical `app/` classification (`page.*` and `route.*`) and falling back to legacy `pages/` + `api/` only when `app/` is absent. It parses directory names into route segments, detects conflicts, collects layouts/middleware, validates param accesses for pages, and generates:
- `_utopia/dune` (dune build rules)
- `_utopia/Routes.ml` (public compatibility shim)
- `_utopia/Routes_client.ml` (typed route builders and client-safe route parsing)
- `_utopia/Routes_server.ml` (native-only raw server registries and not-found wiring)
- `_utopia/Router_manifest.ml` and `_utopia/Router_pages.ml` (Router Manifest and Router Pages Adapter)
- `_utopia/client_entry.re` (RSC client shell)
- `_utopia/esbuild.config.mjs` (esbuild configuration)
- `_utopia/server_main.ml` (copied runtime entrypoint)

The compiler now builds `_utopia/dune` as structured `Sexplib0.Sexp` stanzas through the dedicated `dune_sexp` library, instead of hand-concatenating dune source strings.

Static project support sources are no longer embedded as source blobs in `bin/compiler.ml`; the compiler copies them from the dedicated `utopia_runtime` package files into `_utopia/` and `_utopia/native/`.

### Dune Sexp Library (`dune_sexp`)
An internal library under `lib/dune_sexp/` that exposes a narrow helper interface for constructing dune stanzas as structured `Sexplib0.Sexp` values and serializing them. The compiler uses it for `_utopia/dune` generation.

### OCaml Codegen Helper (`Ocaml_gen`)
An internal compiler helper under `bin/compiler/` that wraps `ppxlib.metaquot`, `Ppxlib` AST constructors, and `Pprintast` so generated route modules can be assembled as typed OCaml structure items instead of hand-concatenated source strings. It now owns the full generated route-module surface: `Routes_client` route builders and `of_route`, the `Routes` compatibility shim plus native-only metadata/API helpers, and `Routes_server` registries/not-found wiring.

### `_utopia/`
The generated artifacts directory. Contains dune rules, generated route modules/registries, client entry, esbuild config, and server executable wiring -- all produced by the compiler. This directory is created and managed by the build system; users should not edit files here. Projects should include the generated rules with `(include _utopia/dune)` and mark `_utopia` as data-only with `(data_only_dirs _utopia)` so Dune does not parse `_utopia/dune` as a nested standalone project.

Generated files include:
- `dune` -- build rules (copy, melange.emit, library, esbuild, server exe)
- `Routes.ml` -- generated public compatibility shim that re-exports `Routes_client` and preserves native-only metadata/API helpers
- `Routes_client.ml` -- generated typed route tree and client-safe route parsing surface
- `Routes_server.ml` -- generated native-only raw server registries and not-found wiring
- `Router_manifest.ml`, `Router_pages.ml` -- Router Manifest and Router Pages Adapter; dune rules derive `Router.ml` and `RouterRegistry.ml` from the manifest with `router-gen`
- `client_entry.re` -- RSC client shell (boots React, calls createFromFetch)
- `esbuild.config.mjs` -- esbuild configuration with the SRR plugin. The plugin scans the whole melange target, so it finds the client components of libraries (`RouterClientRoot`)
- `server_main.ml` -- copied runtime entrypoint that boots `Routes_server` and passes `RouterRegistry.server` and `Router_pages.page_metadata` to `Utopia_server`

Generated build mirrors include:
- root `_utopia/Utopia_page__*.re|.ml|.mlx` app page/layout copies for the Melange build
- root `_utopia/Utopia_lib__*.re|.ml|.mlx` shared `lib/` copies for the Melange build
- `_utopia/native/Utopia_page__*` mirrored app page/layout copies for the project-scoped native pages library build
- `_utopia/native/Utopia_api__*` mirrored app API handler/middleware copies for the project-scoped native API library build
- `_utopia/native/Utopia_lib__*` mirrored shared `lib/` copies for the same native build

The compiler injects a small prelude into these mirrored sources so both build paths have `Melange_json.Primitives` in scope and page/layout mirrors can auto-open generated `Lib` aliases consistently.

### Client Entry (`_utopia/client_entry.re`)
A generated Reason file compiled via Melange that serves as the browser-side RSC shell. It imports React, ReactDOM, and ReactServerDOMEsbuild (from `server-reason-react.react-server-dom-esbuild`), hydrates the current document, and passes the standalone `Utopia_call_server.callServer` transport into the browser-side RSC runtime. Included in streamed HTML responses via `bootstrapModules` when the client bundle asset exists.

### Call Server Runtime (`_utopia/Utopia_call_server.re`)
A generated runtime support module that owns the browser-side server-action transport used by both the initial client entry and client-side RSC navigation. Keeping `callServer` separate from `Utopia_router` prevents the initial client entry from importing the full router runtime just to invoke server actions.

### Client Component Extraction (`--extract-client`)
The compiler subcommand that extracts client-side code from a page source file. For pages containing `[@react.client.component]` modules, the extraction:
1. Identifies top-level items (let bindings, modules, types, opens, includes)
2. Finds which modules contain `[@react.client.component]`
3. Computes the intra-file dependency closure: identifiers used by client modules that resolve to other top-level bindings (transitively)
4. Outputs only the closure items and all opens/includes, excluding server-only code

The compiler generates dune rules that invoke `utopia.compiler --extract-client <source>` for each page with client components. Dune watches the source file and re-extracts on change. Pages without client components are excluded from the melange build entirely.

### Client Reachability Closure
The set of lib modules transitively reachable from client component code. The compiler scans extracted client code for module references (capitalized identifiers in longidents like `Utils.foo`, plus opened/included modules). It then recursively scans referenced lib modules for their own module references. Only reachable lib modules are included in the `melange.emit` stanza. Unreachable lib modules (used only by server code) are excluded from melange compilation.

### Client Component Scan (`Client_component_scan`)
Compiler module that performs intra-file analysis for melange optimization. Tokenizes source files, parses top-level item boundaries, identifies client component modules, collects identifier references, and computes the transitive closure of needed items. Handles the `[@react.client.component]` attribute in both Reason (`.re`) and OCaml/mlx (`.ml`, `.mlx`) syntax.

### Client Graph (`Client_graph`)
Compiler module that performs inter-file dependency analysis for melange optimization. Given a set of module references from client component code, resolves them against known lib module names and computes the transitive closure by scanning referenced lib modules for their own dependencies.

### esbuild Config (`_utopia/esbuild.config.mjs`)
A static, runnable JavaScript file that imports `server-reason-react-esbuild-plugin`, configures entry points (the client entry), target directory (Melange output), and output directory. Executed by Node as a dune rule. The config is a static runtime file copied from `lib/utopia/esbuild.config.mjs` — not generated. It imports build metadata from a sibling `_utopia/paths.mjs` module, sets `process.env.NODE_ENV` internally for Node tooling, enables production minification when `buildMode = "production"`, and derives all build paths at runtime. This means the esbuild config is real, directly runnable JavaScript with full editor support, linting, and syntax highlighting.

### esbuild Paths (`_utopia/paths.mjs`)
A tiny generated ESM module containing build metadata exports including `projectPath`, `buildMode`, and `nodeEnv`. The compiler writes this file with the project's workspace-relative path (empty string for root projects, e.g. `"demo/notes"` for nested projects) plus the current Utopia build mode. Direct compiler invocation defaults to `development`; `utopia dev` writes `development`, while production build flows write `production`. The esbuild config imports these values and derives all build/source directory paths from them.

### Shared Types Library (`utopia.types`)
A small library containing types shared between the compiler and server: `page_kind`, `param_kind`, `route_segment`, and related utility functions. Eliminates type duplication across executables. Has zero external dependencies.

### `lib/` Folder
A shared code directory at project-root `lib/`. Modules here are automatically available in generated page/layout builds without manual imports. The current build/runtime path still mirrors shared `lib/` files into generated `_utopia/` build contexts under internal `Utopia_lib__*` module names, generates a public `Lib` alias module that re-exports them, and injects `open Lib` into generated page/layout mirrors so shared helpers stay available without exposing the internal build-module names.

In parallel, the compiler now also generates an optional source-ownership path for editor support inside the same generated `_utopia/dune` file used by the runtime build. Projects should opt into that single generated file by declaring `(include _utopia/dune)` in the root `dune` file and marking `_utopia` as data-only with `(data_only_dirs _utopia)` so Dune does not try to treat `_utopia/dune` as a standalone nested project.

That single generated `_utopia/dune` file defines:
- a generated `_utopia/support/` native library that copies the project-local `Utopia`/route/runtime surface from `_utopia/`, includes `FunctionReferences`, and uses a stub `Utopia_call_server.re`
- a real source-owned `lib/` native library (`source_lib_<project-scope>`) built directly from the user’s `lib/*.ml|*.re|*.mlx` files
- source-owned page libraries grouped by directory (`source_pages_<project-scope>_...`) for app page/layout files whose basenames are valid module names, such as `app/page.mlx`, `app/layout.mlx`, `app/notes/page.mlx`, or `app/notes/[tag]/page.mlx`
- ancestor source-page library links (for example `app/about` source stanzas depend on the `app/` root source-page library when present) so Merlin/ocamllsp can resolve app-local modules from parent directories
- the mirrored runtime/native/melange build stanzas for `_utopia/` itself, wrapped under `(subdir _utopia ...)`

This single-file `_utopia/dune` path exists to give Merlin/ocamllsp real Dune ownership over shared `lib/` source files and page/layout source files whose basenames are valid module names without maintaining a second generated dune file. Dynamic route segments should therefore live in directory names with a `page` file, such as `app/notes/[tag]/page.mlx` or `app/posts/[slug]/page.mlx`, rather than in invalid basenames like `app/notes/[tag].mlx`.

Generated code now depends directly on the shared public `utopia` library for reusable runtime modules (`Utopia`, `Utopia_call_server`, `Utopia_route`, `Utopia_router`, `Utopia_router_link`, `Utopia_router_route`, `Utopia_route_builder`, `Utopia_server`, `Utopia_types`, and `FunctionReferences`). Project-specific route code is emitted as three generated modules inside `_utopia/`: public `Routes` (compatibility shim that preserves the historical API), `Routes_client` (client-safe route API), and native-only `Routes_server` (raw server registries and not-found wiring). The checked-in runtime `server_main.ml` stays generic and boots `Routes_server`.

### `Utopia_assets`
Static asset resolution, serving, and bootstrap/stylesheet path discovery. Provides file reading, path traversal protection, asset root resolution (supporting both source and generated build directories), content-type detection, and Dream asset serving. Also manages bootstrap module paths, stylesheet paths, and SSG static output helpers. Extracted from `Utopia_server`.

### `Utopia_rsc`
React Server Component model normalization. Rewrites React element trees for HTML rendering (stripping client component wrappers via `html_renderable_element`) or RSC model serialization (normalizing client component props for router-aware components via `normalize_model_element`). Also provides `wrap_raw_inner_html_element` used by generated route code. Extracted from `Utopia_server`.

### `Utopia_html`
HTML page construction and SEO metadata rendering. Builds full HTML page elements with head (charset, viewport, title, metadata, stylesheets) and body. Renders all SEO-related meta tags: description, keywords, authors, canonical, robots, Open Graph, Twitter Cards, icons, and site verification. Extracted from `Utopia_server`.

### `Utopia_ssg`
Static site generation pipeline: task collection from static pages, parallel rendering via forked workers, and asset copying. Decoupled from the server's rendering pipeline via a `render_fn` callback -- the server provides a closure that returns the router's document `React.element` for each SSG task (a promise), and `Utopia_ssg` handles HTML streaming via `ReactServerDOM`, parallelization, file output, and copying the client bundle. A failed worker makes the run exit with 1. Extracted from `Utopia_server`.

### `Utopia_request_context`
Server-side request context for server components and server functions. Provides ambient Lwt-key-based access to the current Dream request so server components can read headers/cookies during render and server functions can set response cookies. Extracted from `Utopia_server`.

### `Utopia_dev_events`
Dev event channel: types, JSON formatting/parsing, SSE streaming, and publish endpoint for build diagnostics. Completely self-contained with no dependencies on other utopia modules. Extracted from `Utopia_server`.

### `Utopia_route_match`
Route matching primitives shared between compiler, server, and benchmarks: segment parsing, specificity comparison, target normalization, segment matching, and path utilities. Depends only on `Utopia_types`. Extracted from `Utopia_server` to eliminate duplication with `bin/compiler/Generated_routes.ml` and `bin/compiler/Routes.ml`.

### Generated Project Assets (`lib/utopia/`)
Static generated-project assets now live directly under `lib/utopia/`: `client_entry.re`, `esbuild.config.mjs`, and `ReactServerDOMEsbuild.re`. The compiler resolves and copies those files into `_utopia/` when generating a project.

The helper module `Utopia_runtime` also lives under `lib/utopia/`, but it is now just an internal module inside the shared `utopia` library rather than a separate library.

### `Utopia_path`
An internal native-only path helper backed by `Fpath`. It computes the current workspace root, current project root, project-relative `_utopia/` directory, and generated build artifact locations such as the built `server_main.exe`. CLI/compiler code should use it instead of hand-concatenating path strings, so root projects keep `_build/default/_utopia/server_main.exe` while nested projects resolve `_build/default/<project-path>/_utopia/server_main.exe` correctly.

Workspace detection is based on the nearest enclosing `dune-project`, not an accidental higher-level parent outside the current project. CLI build/dev/clean flows pass that resolved root to `dune --root ...` so nested projects continue to work even when the surrounding temp directory hierarchy contains unrelated Dune files.

### Param Access Validation
The compiler scans code page source files for `params.X` accesses and cross-references them against declared route parameters. Undeclared param accesses produce compile-time errors with fix suggestions.

### Bootstrap Requirement
The compiler creates `_utopia/` if missing, then removes and regenerates all artifacts. The project root `dune` file should include the generated rules with `(include _utopia/dune)` and mark `_utopia` as data-only with `(data_only_dirs _utopia)` so Dune does not parse `_utopia/dune` as a nested standalone project.

The workspace `dune-project` now declares `(lang dune 3.16)` so the `mlx` dialect can use `(merlin_reader mlx)`. That hook is required for Merlin/ocamllsp to read `.mlx` sources as the `mlx` dialect rather than plain OCaml syntax.

### Dune RPC
The dune watch-mode RPC socket used by `utopia dev` for terminal build progress and diagnostic streaming. `bin/cli/Build_rpc.ml` waits for the socket under `_build`, subscribes to dune's `progress` and `diagnostic` streams, keeps the active diagnostics in memory, prints them on build failures, and emits lifecycle hooks (`build_started`, `build_failed`, `build_succeeded`) for the dev-event bridge path. RPC connectivity is helpful but non-fatal: `utopia dev` continues running even if the RPC socket cannot be reached.

### Checked-in Demo Workspace
The notes demo also centralizes its repeated action-button styling in `demo/notes/lib/button.mlx`, which exposes shared `Action`, `Submit`, and `Link` components with an explicit `kind` variant (`Default` or `Accent`) while still emitting plain Tailwind utility classes.
The repository's primary checked-in example project lives at `demo/notes/`. Its route/layout files live under `demo/notes/app/` as `.mlx` sources, while shared data helpers stay under `demo/notes/lib/`. The notes demo's visual components are page-local and inline inside the route files that render them rather than collected in a shared `notes_ui` module. The demo now models a minimal Utopia Notes shell with one persistent sidebar, a dynamic `/notes/[tag]` tag route plus `/notes/new`, and a SQLite-backed `tags` + `notes` store. Tags persist a route slug, a separate display name, and an optional description. New tags are created from a small sidebar popup, while the note composer selects existing tags only through a custom autocomplete/fuzzy combobox instead of freeform tag creation. Created tags appear in the sidebar even before they contain notes, created notes persist into the selected tag route, and checklist items remain toggleable after creation from those tag-route note views through generated server actions plus router revalidation. The demo keeps its button, scrollbar, selection, and rich-text presentation in Tailwind utility strings directly in the layout/page code, so `demo/notes/styles.css` is now just the Tailwind entrypoint that builds `demo/notes/output.css`. Tag creation, note creation, and checklist toggling all use the generated server action path and return typed `Utopia.Route.t` values directly to the client, so requests flow through the compiler/ppx-registered server-function registry and the generated Dream POST handling without reconstructing raw route strings on the client. `demo/notes/package.json` now regenerates `_utopia/` with the current compiler before building the demo's native and Melange artifacts while capping Dune jobs for this workspace to avoid pathological auto-detected oversubscription. Root helper commands such as `make run-demo`, `make compile-demo`, `make build-generated`, and `bench/bench_http.sh` should target this workspace and launch the generated `server_main.exe` runtime rather than the standalone `utopia.server` source fallback.

Local notes demo automation now also lives in `demo/notes/Makefile`; `compile`, `build`, `run`, `dev`, `watch-compile`, and `export` are the canonical entrypoints, and the root helper targets plus `bench/bench_http.sh` delegate to that Makefile instead of npm scripts.

## Configuration

### `utopia.ml`
The project configuration file (not yet implemented). An OCaml module compiled and validated at build time. It records serializable compile-time settings and optional runtime hook keys.

Configures:
- **Build settings**: output directories, melange flags, dune profile, optimization level
- **Server settings**: port, host, middleware, static asset paths
- **Routing overrides**: custom rewrites, redirects, or middleware per-route
- **Markdown settings**: serializable options plus optional runtime component key
- **Page dependencies**: opam/npm packages per page or project-wide

### Config Runner
A generated helper executable that evaluates `utopia.ml` and emits only serializable configuration payloads for compiler consumption. It intentionally does not serialize first-class modules or callback functions.

### Runtime Hooks Registry
A linked runtime registry (planned as `utopia_runtime_registry`) that resolves non-serializable extensions by key at server startup (for example markdown component module overrides). `utopia.ml` stores the key, and runtime wiring resolves the implementation from the registry.

## API

### API Route
A file named `route.re`, `route.ml`, or `route.mlx` under `app/api/` that maps to an API endpoint. Uses the same directory-based routing conventions as pages (including `[param]`, `[...slug]`, `[[...slug]]`, route groups, and parallel slots).

The `/api/*` namespace is reserved for API routes. Page routes that normalize to `/api/*` are compile-time errors.

An API route exports a single `handler` function with signature: `Dream.request -> Dream.response Lwt.t`. The handler receives the raw Dream request and pattern-matches on HTTP method internally.

API handlers should normally return JSON responses using a helper like `Utopia.respond(~status, ~headers, json)`.

### API Middleware
A file named `_middleware.ml` (or `.re` / `.mlx`) placed in any directory under `app/api/`. Applies to all API routes in that directory and below. Composable through physical directory ancestry (same ancestry model as layouts). Contract: `val middleware : Dream.handler -> Dream.handler`.

Middleware composition order is outermost directory first.

### API Params Accessors (`Routes.Api.Params`)
Generated typed key accessors for API path params. They read matched params from request-local storage populated by API route matching.

Value shapes:
- `Single` -> `string`
- `Catch_all` -> `string list`
- `Optional_catch_all` -> `string list` (`[]` means absent)

### API Error Envelope
Framework-generated API errors are JSON with exactly three keys: `error`, `code`, and `path`.

Examples:
- not found: `code = "api_not_found"`
- internal error: `code = "api_internal_error"`

### JSON Response Helper (`Utopia.respond`)
A helper for API handlers to build JSON responses with explicit status and headers. Shape: `Utopia.respond(~status, ~headers, json)`.

## Rendering

### RSC (React Server Components)
The primary rendering model. Server components are the default. They render on the server, can perform async data fetching inline, and stream HTML to the client. Powered by `server-reason-react`.

### SSR (Server-Side Rendering)
Available alongside RSC via `server-reason-react.reactDom` APIs. Pages are rendered to HTML on every request.

### Rendering Mode
Derived from page exports, not declared explicitly. A page without `let before` is static (build-time rendering). A page with `let before` is dynamic (request-time rendering). Markdown pages are always static. See `plan/09-rendering-modes-and-before-hook.md`.

### Before Hook
A page-level export that opts a page into dynamic (request-time) rendering. Detection of `let before` in `Analysis.ml` (`before_export_origin`) determines whether a page is static or dynamic. The compiler wires the hook end-to-end: for dynamic pages, the generated render closure calls `Page.before (Utopia_request_context.get_request ())` and passes the return value as the `~beforeData` prop to `Page.make`. Static pages (no `before`) use `makeProps ()` with no data prop.

```ocaml
(* Dynamic page with before hook *)
let before request =
  let user = Db.get_user (get_session request) in
  { user }

let[@react.component] make ~before () =
  <div>(React.string before.user.name)</div>
```

### SSG (Static Site Generation)
Pages without `let before` are static by default. Static output is generated by running the generated server in `--ssg` mode (or `utopia export`). Each page is a document request to the router, so `Utopia.useRouter` works in static pages, and a non-200 answer fails the export. It writes HTML into `_utopia/static/` (`/about` -> `_utopia/static/about.html`, `/` -> `_utopia/static/index.html`). Runtime request handling prefers pre-rendered static HTML when available and falls back to SSR when static artifacts are missing. In dev mode (`--dev`), the server always falls back to SSR, bypassing pre-rendered static HTML.

### Remote_data (Draft)
An aspirational module similar to SWR or react-query for managing remote data fetching in client components. Provides loading/error/success states and caching. **Not yet designed or implemented** -- included as a placeholder for future work.

## CLI

### `utopia build`
Validates project structure (`app/` preferred, legacy `pages/` still accepted during compatibility), runs npm preflight (requires `package.json` + resolvable `react`, `react-dom`, `esbuild`, `server-reason-react-esbuild-plugin`, `server-reason-react-server-dom-esbuild`), runs the compiler in `production` mode, then runs `dune build` for the generated server executable. Emits a build report with route count and generated artifact paths.

### `utopia export`
Builds production artifacts and then runs static generation. Flow: project validation, npm preflight, `utopia.compiler --mode production`, `dune build` for the generated server executable, then generated `server_main.exe --ssg` to write `_utopia/static/*`.

### `utopia dev`
Development workflow: validates route source roots (`app/` preferred, legacy `pages/` still accepted during compatibility), runs npm preflight (same package requirements as `utopia build`), runs the compiler in `development` mode + initial generated-server build, starts `dune build -w` (watch mode with RPC), launches the generated per-project server executable at `_build/default/_utopia/server_main.exe` for root projects (or `_build/default/<project-path>/_utopia/server_main.exe` for nested projects), and streams structured build progress/diagnostics via dune RPC.

### Npm preflight
A shared CLI gate used by `utopia build` and `utopia dev` before compiler/build startup. It fails fast when `package.json` is missing or required npm packages are not resolvable, prints `npm install` remediation, and never auto-installs dependencies.

### `utopia prod` (alias: `start`)
Verifies build artifacts exist, then starts the generated per-project server executable at `_build/default/_utopia/server_main.exe` for root projects (or `_build/default/<project-path>/_utopia/server_main.exe` for nested projects). Respects `PORT` and `HOST` environment variables, and probes upward from the requested `PORT` when that port is already occupied so startup can continue on the next free port.

### `utopia clean`
By default, removes `_build/`, `_utopia/`, the project's Melange target output under `target/<project-path>/_utopia` (or `target/_utopia` at workspace root), then runs `dune clean`. Reports what was removed.

`utopia clean --build-outputs` is a narrower variant for transient project outputs only: it removes `_utopia/dist`, `_utopia/static`, and `target/<project-path>/_utopia` without deleting the checked-in/generated `_utopia/*` scaffold or running `dune clean`.

### `utopia info`
Prints tool versions (OCaml, dune, melange, reason, utopia), project paths, route count, and command implementation status.

### Environment Variables
- `PORT` -- Server listen port (default: 8080). Read by server and CLI. Runtime and `utopia dev` treat it as a preferred starting port and may retry upward on conflicts.
- `HOST` -- Server listen host (default: 127.0.0.1 dev, 0.0.0.0 prod). Read by both the CLI and the server.
- `NO_LOG` -- When set, disables Dream request logging. `dev` sets this by default unless `--verbose`.

## Server

### Server Library (`utopia.server_lib`)
The framework's server logic, now owned directly under `lib/utopia/Utopia_server.ml`. Contains: Dream-based HTTP routing, generated route/API registry loading, asset serving, cache management, request handling logic, and RSC streaming/action dispatch (adapted from the upstream `server-reason-react` demo `DreamRSC.re`). Does NOT contain page-specific user route code.

### Request Context (`Request_context`)
Ambient Lwt-key-based request context defined inside `Utopia_server`. Server components and server functions can call `get_request`, `get_header`, `get_cookie` during render or action phases. `set_cookie` is action-phase only (raises during render). Adapted from `DreamRSC.RequestContext`.
- **`with_render_context`** — wraps render calls with request context so server components can access the current Dream request.
- **`with_action_context`** — wraps server function execution with request context and collects pending `Set-Cookie` headers (discarded on error).

### Server Executable (per-project)
A generated executable at `_utopia/server_main.ml` that wires compiler-generated route descriptors into the copied `Utopia_server` support module. It links generated project-scoped native page and API libraries (for example `app_pages_demo_notes` and `app_api_demo_notes`) so multiple Utopia projects can coexist in the same Dune workspace without library-name collisions. Generated by the compiler for each project.

The built executable lives at `_build/default/_utopia/server_main.exe` for a root project, or `_build/default/<project-path>/_utopia/server_main.exe` for a nested project. CLI `dev` and `prod` flows launch this executable directly. At runtime, the shared server startup path retries upward from the requested `PORT` when bind fails with `EADDRINUSE`, which covers direct `server_main.exe` launches and races after the CLI's preflight port probe.

### Generated Route Descriptor (to be removed)
A typed OCaml value emitted by generated route registries for each route. It carries `route`, `matcher`, `params`, `source_file`, `layouts`, `kind`, and the old router helpers (`router_shell`, `router_tree`, `router_subtree`). SSG reads only `route`, `source_file`, `params`, `static` and `paths`. The old router helpers are unused. It goes in the deletion phase (`.workplace/plans/srr-router-migration_PLAN.md`).

### Route Builder (`Utopia_route_builder`) (unused, to be removed)
A native-only module at `lib/utopia/Utopia_route_builder.ml` that builds the old router tree. Neither page requests nor SSG use it. It goes in the deletion phase.

### Router Handler (`Utopia_router_dream`)
A thin Dream handler over `RouterServer` at `lib/utopia/Utopia_router_dream.ml`, trimmed from the SRR demo handler (header names the SRR commit). It builds the router request from the Dream request (`Accept: application/react.component` makes an RSC navigation), runs `RouterServer.Server.run`, and writes the `RouterServer.Adapter.reply` with Utopia's bootstrap modules. It runs inside `Utopia_request_context.with_render_context`, including the streamed body, so loaders and components read the request. An exception becomes an error response with a diagnostic id; the id and the exception go to stderr.

### Router Document (`Utopia_server.router_document`)
The function the router calls to build the HTML document of a full response. It reads the matched route and the route params from the response and renders Utopia's own `<head>` (`Utopia_html.html_page_with_head`) from the Page metadata of that route (`Router_pages.page_metadata`). A 404 response has the title `Not Found`; a page without a title uses its pathname. The router metadata element goes last in `<head>`, through `~head`, because the SRR server provider no longer renders it.

### Utopia Router Wrappers (`Utopia.useRouter`, `Utopia.Router.Link`)
Thin wrappers over the router runtime in `lib/utopia/Utopia.re`. `useRouter ()` reads `RouterReact.useLocation` and `RouterReact.useNavigation`. `navigate ~history ~freshness route` calls the router `navigate` with `RouterRuntime.destination ~path:(Route.href route)`; `Revalidate` becomes `~revalidate:true`. `Router.Link` is a client component over `RouterReact.link` with the props `to_`, `history`, `className`, `id`, `title`, `rel`, `ariaLabel`, `children` (no function props: a client component cannot receive them). `Utopia.Route.t` stays a Utopia value, because a server function returns it across the RSC boundary and the router destination has no serializer.

### Generated Utopia Router API
A generated module named `Utopia` is compiled into each project's pages library. It exposes the public client surface for user code: `Utopia.useRouter()`, `Utopia.callServer`, `Utopia.Route`, `Utopia.Routes`, `Utopia.Router` (with `Router.Link` and `Router.useRouter`), `Utopia.Metadata` and `Utopia.Types`.

`Utopia.useRouter()` returns the current request path, the current `Utopia.Route.t`, and a `navigate(~history=?, ~freshness=?, route)` function that accepts typed route values for SPA-style navigation. Typed route matching happens explicitly through `Utopia.Routes.of_route router.route`. `history` is an explicit variant (`Push` or `Replace`), and `freshness` is an explicit variant (`Use_cache` or `Revalidate`).

`Utopia.Router.Link` renders a real same-origin anchor and upgrades clicks to router navigation using `Utopia.Route.t` values.

### Server Rendering
The server executable serves page requests with the router (Router Handler). HTML, RSC navigation responses and POST action responses stream through `ReactServerDOM` wrapped by Dream, with request context and cookie management adapted from the upstream `DreamRSC` pattern. The handler is trimmed from the SRR demo handler.

All page rendering runs inside `with_render_context`, including the streamed body, so that loaders and server components can access the current Dream request (headers, cookies) via `Request_context`.

When the server runs with `--dev`, `ReactServerDOM` renders with `env:`Dev`. A development client bundle then does not warn about missing keys on every element.

Dispatch order: dev events, assets, API routes, POST server functions, pre-rendered HTML (production), the router.

Target rendering uses `ReactServerDOM` from server-reason-react:
- **API requests**: requests under `/api/*` resolve through generated API route metadata + middleware/handler registries before server-action and page-route dispatch. Framework-generated API misses/exceptions return JSON envelopes.
- **Initial page load**: `ReactServerDOM.render_html` streams HTML with embedded RSC payload. The payload holds `RouterClientRoot`, the router's client component, around the routed tree. Because that payload's root is the full document tree, the generated client entry hydrates the browser `document`, not just `#root`. The server only emits bootstrap `<script>` tags when the expected client bundle asset (currently `dist/client_entry_melange.js`) is actually available, emits stylesheet `<link>` tags for known CSS assets such as `output.css` when present, and when a generated executable sees both source and `_build/default/...` copies of an asset it prefers the source project's `_utopia/dist/` output for bundles while still being able to serve build-root artifacts like `output.css`.
- **Client navigation**: When `Accept: application/react.component` header is present, the router answers with a `Router-Response: full` (whole tree) or `Router-Response: patch` (only the page, grafted at `replaceFrom`) body, a redirect, or 409 `reload-required`. The client sends `Router-Registry`, `Router-Base-Revision` and `Router-Navigation-From`. A patch needs a root layout.
- **Server functions**: POST requests are handled via `with_action_context` + `handle_server_function_request`, which decodes action arguments (body or multipart form data), dispatches to the looked-up server function, streams `application/react.action` payloads, and serializes any pending cookies as `Set-Cookie` response headers. Server functions can read request headers/cookies and set response cookies via `Request_context`.

In the current implementation, initial HTML, GET RSC payloads, and POST server-function action responses are all live through the generated `_build/default/_utopia/server_main.exe` runtime.

### Dev Route Index
When the root path `/` is requested in dev mode and no root page exists, the server renders an auto-generated listing of all routes with links. This is a development convenience feature.

### Live Reload (implemented)
Dev-mode browser behavior. Full reload only (no HMR/state preservation/per-module swap). On successful rebuild, the CLI restarts the generated server; the browser detects SSE disconnect/reconnect and triggers `location.reload()` when the server comes back healthy. Failed builds show dune diagnostics in an in-browser overlay without reloading. Authoritative design is in `plan/11-dev-full-reload-and-browser-overlay.md`.

### Server Restart
In dev mode, the CLI restarts the generated per-project server executable after successful rebuilds (mtime change): send SIGTERM, wait with timeout, send SIGKILL if needed, then spawn replacement. Port selection uses preferred-port fallback semantics and may move to the next available port.

### Dev Event Channel (implemented)
Development-only server channel for browser build-state observation. An SSE subscription endpoint (`GET /_utopia/dev-events`) broadcasts build state to all connected browsers via `Lwt_condition`. A CLI-authenticated publish endpoint (`POST /_utopia/dev-events`) accepts build lifecycle events guarded by a per-session token. Both endpoints are gated on `--dev` mode. State includes: build_id, status (building/failed/healthy), rebuilding flag, errors array, warnings array. New SSE subscribers immediately receive the current state. 30-second heartbeat keeps connections alive.

### Dev Publish Token (implemented)
Per-session random hex token (32 chars) generated by the CLI at dev session start, passed to the generated server via `UTOPIA_DEV_TOKEN` environment variable, and required as `Authorization: Bearer <token>` on `POST /_utopia/dev-events`. Build events are sent from the CLI via raw `Lwt_unix` socket POST.

### Build Diagnostic Overlay (implemented)
Development-only in-browser overlay for dune/compiler build failures. Rendered by `Utopia_dev_overlay.re` into a dedicated DOM root (`#utopia-dev-overlay`) under `document.body`. Build errors are expanded by default; warnings are collapsed in a `<details>` element. The overlay is read-only (no dismiss for build errors). The module is compiled by Melange and bundled by esbuild as a separate entry point, included in `~bootstrapModules` only in dev mode.

### Runtime Error Overlay (implemented)
Development-only in-browser overlay slice for browser/runtime failures after page load. Captures errors from: hydration/bootstrap (`client_entry.re`), client navigation (`Utopia_router.re`), server-action encode/fetch/decode (`Utopia_call_server.re`), `window.onerror`, and `window.onunhandledrejection`. All capture points call `window.__utopia_dev_report_error` (a global callback registered by the overlay). Runtime errors are dismissable. The overlay is independent of React (uses raw DOM) so it works when the main app hydration path is broken.

### Utopia_dev_overlay.re (implemented)
Browser dev runtime module. Self-initializes when loaded as an ES module script in dev mode (checks `window.__UTOPIA_DEV_MODE__`). Owns: EventSource SSE connection, build/runtime error state, overlay DOM rendering, global error handlers, and reconnect/reload logic. Not included in production builds.

## Static Site Generation (SSG)

### Static Page
A page that is rendered at build time. Code pages are static when they do **not** export `let before`. Markdown pages are always static. Detection uses the `Analysis` comment/string-safe lexical scanner. Static pages are rendered by the `--ssg` mode of the generated `server_main.exe`, producing HTML files in `_utopia/static/`.

### Compiler Analysis Scanner (`Analysis`)
A lightweight lexical scanner used by the compiler to tokenize code while ignoring comments and string/char literals. Tokens carry text, line/column origin, and byte offset for precise source extraction. It powers `let before` export detection (determines dynamic vs static), `let paths` export detection, `[@react.client.component]` discovery, and the client component extraction pass for melange optimization.

### paths
An export required on static pages with dynamic segments (e.g., `app/posts/[slug]/page.mlx`). Returns `(string * string) list list` enumerating all param combinations to render. The compiler validates its presence and the SSG renderer iterates over the returned paths.

### SSG Mode (`--ssg`)
The generated `server_main.exe` accepts a `--ssg` CLI flag. When invoked with `--ssg`, instead of starting a web server it renders all static pages through the router to HTML files in `_utopia/static/`, copies the stylesheet and the client bundle, and exits. The dune alias `(alias ssg)` invokes this mode. Rendering is parallelized using `Unix.fork()` across up to 8 worker processes: work is split into chunks, directories are pre-created in the parent process to avoid race conditions, and each child renders and writes its chunk independently.

### Blog Demo (`demo/blog/`)
A static blog demo showcasing SSG. Renders 4 markdown files from `content/` using `Utopia_markdown.element_of_doc` with custom Tailwind-styled `Components`. Pages are static by default and the dynamic-segment page exports `paths`. Design inspired by shud.in: sidebar navigation, dot-leader blog list, clean typography. Local demo automation lives in `demo/blog/Makefile`; `build`, `run`, `export`, and `serve` are the canonical entrypoints instead of `package.json` scripts. `export` invokes `utopia export` (after building `output.css`) so static output lands in `demo/blog/_utopia/static/`. `serve` first regenerates that directory and then serves it as plain static files via `python3 -m http.server`, honoring `HOST` and `PORT`.

### Markdown Demo (`demo/md/`)
A focused markdown-routing demo with a minimal dark monospaced shell (`app/layout.mlx`) and a minimal index route (`app/page.mlx`) that only links to three markdown pages: `app/faq/page.md`, `app/progress/page.md`, and `app/manifest/page.md`. The palette uses dark/light tones with opacity variance plus a single accent color (`#FFA759`). Local automation lives in `demo/md/Makefile`; `compile`, `build`, `run`, `export`, and `serve` are the canonical entrypoints.

## Markdown

### Markdown Page
A `page.md` file in `app/`. Markdown pages render through the same React/RSC pipeline as code pages rather than a separate HTML-only markdown path.

Frontmatter on markdown pages is generic YAML metadata. The compiler parses and embeds frontmatter data plus stripped markdown body into generated metadata tables, and runtime rendering consumes those embedded payloads instead of re-reading markdown source files.

### Frontmatter Value Tree (`Utopia.Markdown.frontmatter_value`)
A Utopia-owned value type used to expose parsed YAML frontmatter without leaking parser-library AST types:
- `Null`
- `Bool`
- `Number`
- `String`
- `List`
- `Object`

Frontmatter API root values are object/map only.

### Markdown Frontmatter Registry (`Utopia.Markdown.frontmatter`)
A server-only lookup API keyed by concrete request path. Shape: `frontmatter(~path) : frontmatter_object option`.

Lookup behavior:
- accepts concrete request paths (e.g. `/posts/hello`)
- resolves dynamic markdown routes by matching compiled route patterns internally
- returns `None` when path is not a markdown route or no valid frontmatter object exists

### Markdown Runtime Library (`utopia.markdown_runtime`)
A public native library under `markdown/` that holds Utopia's shared markdown rendering pipeline. It parses CommonMark with `cmarkit`, renders through the React-based markdown element renderer, and exposes string-to-HTML helpers used by both the `utopia.markdown` executable and the server runtime / generated native pages library.

### Ochre Markdown Highlighting
Fenced code blocks in the shared markdown renderer are highlighted natively with `ochre` plus curated `tm-grammars` grammars, not a Node-side highlighter. Highlighted blocks render as `pre.ochre.utopia-markdown-code-block`, while inline code spans carry the `utopia-inline-code` class so consumers such as the notes demo can style them distinctly.

### Custom Components
The markdown renderer uses a `Components.t` record defining overridable functions for HTML elements: `p`, `a`, `h1`-`h6`, `code`, `pre`, `img`, `ul`, `ol`, `li`, `blockquote`, `hr`, `div`, `math_span`, and inline elements (`strong`, `em`, `del`). Users can customize rendering via `lib/` or markdown settings in `utopia.ml`.

The markdown pipeline plan extends this surface with granular table hooks (`table`, `thead`, `tbody`, `tr`, `th`, `td`) and granular footnote hooks (`footnotes_section`, `footnotes_list`, `footnotes_item`, `footnote_ref`, `footnote_backref`).

### Task Lists
Markdown task list items with checkboxes: `[ ]` (unchecked), `[x]` (checked), `[~]` (cancelled, rendered with strikethrough).

### Notes Demo Markdown Body (`body_markdown`)
The `demo/notes/` data model now persists note body content as markdown text in SQLite (`body_markdown`) instead of stored HTML. The note page renders that markdown to HTML on the server before passing the rendered string through the client-side note chrome, while previews are derived from the rendered markdown's plain text.

### Heading Anchors
Headings with IDs get auto-generated anchor links (`<a class="anchor">`). The renderer ensures unique IDs across the document.

## Testing

### Cram Tests
End-to-end tests in `bin/tests/` (CLI/compiler) and `markdown/tests/` (rendering). Create fixture directories, run commands, assert output. Primary test mechanism.

### Unit Tests
Core logic tests using alcotest (not yet implemented). Target: routing, segment parsing, generated route metadata loading, conflict detection.

### Integration Tests
HTTP request/response tests against a running server (not yet implemented).

### Coverage Rule
Every new feature must include at least one test for the happy path and one for an error case.

## Implementation Phases

Work is split into numbered plan documents in `plan/`. Each phase has explicit dependencies on prior phases:

- `00-cleanup` -- Remove dead code, deprecated features, legacy APIs
- `01-shared-types` -- Extract shared types into `utopia.types` library
- `02-compiler-rsc` -- Compiler generates RSC dune rules and new artifacts
- `03-server-rewrite` -- Server library extraction + DreamRSC rendering
- `04-client-components` -- Client component boundary + esbuild pipeline
- `05-api-routes` -- API route scanning, handlers, middleware
- `06-markdown-pipeline` -- Frontmatter, tables, footnotes, RSC integration
- `07-ssg` -- Static site generation
- `08-dev-mode` -- Live reload, npm integration, server restart
- `09-rendering-modes-and-before-hook` -- Explicit rendering mode + request-time before hook model
- `10-client-error-overlay` -- Deprecated; runtime overlay slice merged into `11-dev-full-reload-and-browser-overlay`
- `11-dev-full-reload-and-browser-overlay` -- Authoritative dev overlay + full reload flow
- `12-optimization-for-melange-pages` -- Melange reachability/entrypoint optimization
- `13-not-found-page` -- Explicit not-found page routing model
- `14-app-directory-unification` -- unify `pages/` + `api/` under `app/` with `page.*`/`route.*`
- `15-configuration` -- `utopia.ml` configuration module
