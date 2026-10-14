The router adapters carry Page metadata by route id, so the document function
can render the head. Utopia keeps its own head rendering.

  $ mkdir -p app/about app/guide "app/blog/[[...path]]" _utopia
  $ printf "(data_only_dirs _utopia)\n(include _utopia/dune)\n" > dune
  $ touch _utopia/dune
  $ printf "let metadata _params = ()\nlet page = ()\n" > app/about/page.ml
  $ printf "let page = ()\n" > app/page.ml
  $ printf -- "---\ntitle: Guide\ndescription: Read this\n---\n\n# Guide\n" > app/guide/page.md
  $ printf "let before request = request\nlet metadata _params = ()\nlet page = ()\n" > "app/blog/[[...path]]/page.ml"
  $ utopia.compiler > /dev/null

A code page with a metadata function and a markdown page with frontmatter get an
entry. An optional catch-all has two route ids that share one entry. A page
without metadata gets none.

  $ sed -n '/^let page_metadata/,$p' _utopia/Router_pages.ml
  let page_metadata : (string * ((string * string) list -> Utopia_types.metadata)) list =
    [
      ("About_page", Pages__About__Page.metadata);
      ("Blog_path_page_empty", Pages__Blog__Path__Page.metadata);
      ("Blog_path_page", Pages__Blog__Path__Page.metadata);
      ("Guide_page", (fun _ -> Utopia_server.metadata_of_markdown (Utopia_markdown.page_metadata_of_frontmatter (Some
    (Utopia_markdown.frontmatter_object_of_list
       [("title", (Utopia_markdown.String "Guide"));
       ("description", (Utopia_markdown.String "Read this"))])))));
    ]

Without a not-found file the router still gets a not-found page, with the text
utopia has always answered for an unknown route.

  $ rg -o 'notFound:Router_pages.Not_found' _utopia/Router_manifest.ml
  notFound:Router_pages.Not_found
  $ sed -n '/^module Not_found/,/^end/p' _utopia/Router_pages.ml
  module Not_found = struct
    let[@react.component] make ~error:_ () = React.string "Route not found"
  end
