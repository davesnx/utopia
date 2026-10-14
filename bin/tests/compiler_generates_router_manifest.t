The compiler writes the router manifest and its page adapters. Nothing serves
from them yet.

  $ mkdir -p app/about app/guide "app/docs/[...slug]" app/notes/new "app/notes/[tag]" app/api/ping _utopia
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ printf "let layout = ()\n" > app/layout.ml
  $ printf "let before request = request\nlet page = ()\n" > app/page.ml
  $ printf "let page = ()\n" > app/not-found.ml
  $ printf "let page = ()\n" > app/about/page.ml
  $ printf "# Guide\n\nSay \"hi\"\n" > app/guide/page.md
  $ printf "let before request = request\nlet page = ()\n" > "app/docs/[...slug]/page.ml"
  $ printf "let layout = ()\n" > app/notes/layout.ml
  $ printf "let before request = request\nlet page = ()\n" > app/notes/page.ml
  $ printf "let page = ()\n" > app/notes/new/page.ml
  $ printf "let before request = request\nlet page = ()\n" > "app/notes/[tag]/page.ml"
  $ printf "let handler _ = ()\n" > app/api/ping/route.ml
  $ utopia.compiler > /dev/null

Each route carries a line directive for its app file. Directories with a layout
become groups. API routes are not part of the manifest.

  $ cat _utopia/Router_manifest.ml
  Router.make ~basePath:"/" ~error:Router_pages.App_error ~layout:Router_pages.Layout ~notFound:Router_pages.Not_found
  [
  # 1 "app/about/page.ml"
  Router.route About_page ~page:Router_pages.About_page ~path:"/about";
  # 1 "app/docs/[...slug]/page.ml"
  Router.route Docs_slug_page ~page:Router_pages.Docs_slug_page ~loader:Router_pages.Docs_slug_page_loader ~loaderAs_:before ~path:"/docs/:slug<string...>";
  # 1 "app/guide/page.md"
  Router.route Guide_page ~page:Router_pages.Guide_page ~path:"/guide";
  # 1 "app/page.ml"
  Router.route Page ~page:Router_pages.Page ~loader:Router_pages.Page_loader ~loaderAs_:before ~path:"/";
  # 1 "app/notes/layout.ml"
  Router.group ~path:"/notes" ~layout:Router_pages.Notes_layout
  [
  # 1 "app/notes/[tag]/page.ml"
  Router.route Notes_tag_page ~page:Router_pages.Notes_tag_page ~loader:Router_pages.Notes_tag_page_loader ~loaderAs_:before ~path:"/:tag<string>";
  # 1 "app/notes/new/page.ml"
  Router.route Notes_new_page ~page:Router_pages.Notes_new_page ~path:"/new";
  # 1 "app/notes/page.ml"
  Router.route Notes_page ~page:Router_pages.Notes_page ~loader:Router_pages.Notes_page_loader ~loaderAs_:before ~path:"/";
  ];
  ]

The adapters forward only `before` to the user page and wrap the result for the
server. A layout and a not-found page receive the inputs the router passes.

  $ sed -n '/^module Notes_layout/,/^end/p;/^module Not_found/,/^end/p;/^module Notes_tag_page_loader/,/^end/p' _utopia/Router_pages.ml
  module Notes_layout = struct
    let[@react.component] make ~children () =
      Utopia_rsc.wrap_raw_inner_html_element
        (Pages__Notes__Layout.make (Pages__Notes__Layout.makeProps ~children ()))
  end
  module Not_found = struct
    let[@react.component] make ~error:_ () =
      Utopia_rsc.wrap_raw_inner_html_element
        (Pages__Not_found.make (Pages__Not_found.makeProps ()))
  end
  module Notes_tag_page_loader = struct
    let load ~tag:_ () =
      Lwt.return
        (RouterRuntime.Loader.Data
           (Pages__Notes__Tag__Page.before (Utopia_request_context.get_request ())))
  end

A markdown page renders its body.

  $ sed -n '/^module Guide_page/,/^end/p' _utopia/Router_pages.ml
  module Guide_page = struct
    let[@react.component] make () =
      React.createElement "main" []
        [
          Utopia_markdown.element_of_doc
            (Utopia_markdown.doc_of_string "# Guide\n\nSay \"hi\"\n");
        ]
  end
