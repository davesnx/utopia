# Router Usage

## Overview

Utopia serves pages and navigates in the browser with the `server-reason-react` router. Pages render on the server as React Server Components (RSC). Navigation in the browser fetches only what changed and does not reload the page. Utopia adds typed route values (`Utopia.Route.t`, `Routes`), page metadata and the `Utopia.useRouter` and `Utopia.Router.Link` wrappers.

URLs follow two rules:

- A path that ends with a slash redirects with 308 to the path without it (`/about/` to `/about`). The query string is kept.
- Static segments are case-sensitive. `/About` does not match `app/about/page.re`.

## Defining Routes

Routes are file-based, following the `app/` directory convention:

```
app/
  layout.re           -> root layout (wraps all pages)
  page.re             -> /
  about/
    page.re           -> /about
    layout.re         -> layout for /about and descendants
    team/
      page.re         -> /about/team
  users/
    [id]/
      page.re         -> /users/:id       (dynamic segment)
  blog/
    [...slug]/
      page.re         -> /blog/*           (catch-all, requires at least one segment)
  docs/
    [[...slug]]/
      page.re         -> /docs or /docs/*  (optional catch-all)
```

Special files:
- `page.re` / `page.mlx` -- page component
- `layout.re` / `layout.mlx` -- layout wrapping all child pages
- `not-found.re` -- custom 404 page (root only). Without it, an unknown route answers 404 with the text `Route not found`. Both render inside the root layout.

Route groups `(groupname)` and parallel slots `@name` are invisible in URLs.

## Generated `Routes` Module

The compiler scans the `app/` directory and generates a `Routes` module with typed constructors for every route.

### Static routes

```reason
/* app/page.re -> Routes.route */
let homeRoute = Routes.route;

/* app/about/page.re -> Routes.About.route */
let aboutRoute = Routes.About.route;
```

### Dynamic routes

```reason
/* app/users/[id]/page.re -> Routes.Users.Param_id.make */
let userRoute = Routes.Users.Param_id.make(~id="42", ());
```

### Routes with query and hash schemas

```reason
let searchRoute = Routes.Search.make(
  ~query={term: "hello"},
  ~hash="results",
  (),
);
```

### Pattern matching with `Routes.of_route`

Match a `Utopia.Route.t` back to a typed variant:

```reason
switch (Routes.of_route(router.route)) {
| Some(Routes.Current.Home_page) => "home"
| Some(Routes.Current.Users_param_id({id})) => "user " ++ id
| Some(Routes.Current.About_page) => "about"
| None => "unknown"
};
```

## `Utopia.Route.t`

The core route type is a record with three fields:

| Field | Description | Example |
|-------|-------------|---------|
| `pathname` | Normalized path without query or hash | `/users/42` |
| `request_path` | Pathname + query string | `/users/42?tab=posts` |
| `href` | Full path with query and hash | `/users/42?tab=posts#bio` |

### Constructors

```reason
/* From a raw href string */
let route = Utopia.Route.of_href("/about?ref=nav#top");

/* From explicit parts */
let route = Utopia.Route.make(~pathname="/about", ~query=[("ref", "nav")], ~hash="top", ());

/* From path segments */
let route = Utopia.Route.from_segments(~segments=["users", "42"], ());
```

### Accessors

```reason
Utopia.Route.href(route)           /* "/users/42?tab=posts#bio" */
Utopia.Route.pathname(route)       /* "/users/42" */
Utopia.Route.request_path(route)   /* "/users/42?tab=posts" */
Utopia.Route.path_segments(route)  /* ["users", "42"] */
Utopia.Route.query_entries(route)  /* [("tab", "posts")] */
Utopia.Route.hash(route)           /* Some("bio") */
```

### Comparison

```reason
Utopia.Route.equal(a, b)              /* compares by href */
Utopia.Route.same_pathname(a, b)      /* compares by pathname only */
Utopia.Route.same_request_path(a, b)  /* compares by request_path only */
```

### Params

For dynamic route segments, extracted params are available through `Utopia.Route.Params`:

```reason
Utopia.Route.Params.find_one(params, "id")    /* Some("42") */
Utopia.Route.Params.find_many(params, "slug")  /* Some(["a", "b", "c"]) */
```

## `useRouter` Hook

Access the router from any client component:

```reason
let router = Utopia.useRouter();
```

Returns a record with:

| Field | Type | Description |
|-------|------|-------------|
| `path` | `string` | Current request path (pathname + query) |
| `route` | `Utopia.Route.t` | Current route |
| `navigate` | see below | Navigate to a new route |

### `router.navigate`

```reason
router.navigate(
  ~history: navigation_history=?,  /* Push (default) or Replace */
  ~freshness: navigation_freshness=?,  /* Use_cache (default) or Revalidate */
  Utopia.Route.t
) => unit
```

**`navigation_history`:**
- `Utopia.Push` -- pushes a new entry onto the browser history stack (default)
- `Utopia.Replace` -- replaces the current history entry

**`navigation_freshness`:**
- `Utopia.Use_cache` -- the default
- `Utopia.Revalidate` -- asks the server for the whole tree, not a patch

The router keeps no page cache, so both values fetch from the server. `Use_cache` lets the server answer with a patch that replaces only the part that changed. `Revalidate` asks for the whole tree.

`navigate` raises on the server. Call it from event handlers and effects.

### Examples

```reason
/* Basic navigation (Push + Use_cache) */
router.navigate(Routes.About.route);

/* Replace current entry (e.g., after a redirect) */
router.navigate(~history=Utopia.Replace, Routes.Home.route);

/* Force fresh data after a mutation */
router.navigate(~freshness=Utopia.Revalidate, Routes.Notes.Param_tag.make(~tag, ()));

/* Both: replace + revalidate */
router.navigate(
  ~history=Utopia.Replace,
  ~freshness=Utopia.Revalidate,
  Routes.Notes.Param_tag.make(~tag, ()),
);
```

## `<Utopia.Router.Link>`

A client component that renders an `<a>` tag with client-side navigation on click:

```reason
<Utopia.Router.Link
  to_=Routes.About.route
  ?className
  ~history=Utopia.Push  /* optional, default Push */
>
  {React.string("About")}
</Utopia.Router.Link>
```

Props:

| Prop | Type | Default | Description |
|------|------|---------|-------------|
| `to_` | `Utopia.Route.t` | required | Target route |
| `history` | `navigation_history` | `Push` | Push or Replace |
| `className` | `string option` | `None` | CSS class for the anchor |
| `id` | `string option` | `None` | `id` of the anchor |
| `title` | `string option` | `None` | `title` of the anchor |
| `rel` | `string option` | `None` | `rel` of the anchor |
| `ariaLabel` | `string option` | `None` | `aria-label` of the anchor |
| `children` | `React.element` | required | Link content |

The component intercepts plain left clicks (no modifier keys) and navigates instead of loading a full page. Modifier clicks (ctrl+click, cmd+click, etc.) fall through to default browser behavior for opening in new tabs.

The props are the ones that a client component can receive from a server component. The router link also accepts `onClick` and `onMouseEnter`, but a function cannot cross the server and client boundary, so `Utopia.Router.Link` does not take them.

The link works in a server component. A plain `<a>` in server HTML does not navigate on the client; use this component for client navigation.

## Layouts

Layout files wrap all pages in their directory and below. They receive a `children` prop:

```reason
/* app/layout.re */
[@react.component]
let make = (~children) =>
  <html>
    <body>
      <nav> /* ... */ </nav>
      children
    </body>
  </html>;
```

Layouts are preserved across navigations within the same subtree. Navigating from `/about/team` to `/about/contact` only re-renders the page content inside the `/about` layout -- the root layout and the `/about` layout stay mounted. The server sends only the page (a `patch` response).

This needs a root layout. Without one, every navigation response carries the whole tree.

A directory without a `layout.*` adds no layout. Its pages render inside the nearest layout above.

## Page Metadata

A page can export `metadata`. Its title and tags go into the `<head>` of the document. The title of a page without metadata is its pathname. A 404 response has the title `Not Found`.

The title and tags are set when the server renders the document. Client navigation does not update them.

## Server Functions and Revalidation

After calling a server function that mutates data, use `Revalidate` to ensure the page reflects the new state:

```reason
let%browser_only handleSubmit = () => {
  let%await _result = MyServerFunction.call(data);
  router.navigate(~freshness=Utopia.Revalidate, router.route);
};
```

With `~history=Utopia.Replace`, you can revalidate the current page in place without adding a history entry:

```reason
router.navigate(
  ~history=Utopia.Replace,
  ~freshness=Utopia.Revalidate,
  router.route,
);
```

## Export

`utopia export` renders each static page through the router, so `Utopia.useRouter` and the other router hooks work in static pages. The exported HTML hydrates with the same client bundle the server serves. A page whose request the router does not answer with status 200 (a redirect, a not-found page or an error page) fails the export.

Client navigation sends a request that only the utopia server can answer. On a host that only serves the exported files, a click on a router link does nothing (checked in headless chromium with a plain static server).
