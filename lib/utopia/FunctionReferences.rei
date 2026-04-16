/** Server function reference registry.

    Maps action IDs (string keys) to server function implementations. Used by
    generated server code to register and look up server functions at runtime. */

/** Register a server function by its action ID. */
let register: (string, ReactServerDOM.server_function) => unit;

/** Look up a server function by action ID. */
let get: string => option(ReactServerDOM.server_function);
