let () =
  Utopia_server.run_generated_routes_server_cli
    (module Routes_server)
    ~router:RouterRegistry.server ~page_metadata:Router_pages.page_metadata
    ~lookup_server_function:FunctionReferences.get ()
