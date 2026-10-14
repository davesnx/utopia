type frontmatter_value =
  | Null
  | Bool of bool
  | Number of float
  | String of string
  | List of frontmatter_value list
  | Object of (string * frontmatter_value) list

type frontmatter_object = (string * frontmatter_value) list

type og_image = {
  url : string;
  alt : string option;
  width : int option;
  height : int option;
}

type open_graph = {
  title : string option;
  description : string option;
  url : string option;
  site_name : string option;
  images : og_image list;
  locale : string option;
  og_type : string option;
}

type twitter = {
  card : string option;
  title : string option;
  description : string option;
  site : string option;
  creator : string option;
  images : string list;
}

type robots = {
  index : bool option;
  follow : bool option;
  no_archive : bool option;
}

type icon = {
  href : string;
  rel : string option;
  sizes : string option;
  mime_type : string option;
}

type page_metadata = {
  title : string option;
  description : string option;
  keywords : string list;
  authors : string list;
  canonical : string option;
  robots : robots option;
  open_graph : open_graph option;
  twitter : twitter option;
  icons : icon list;
  verification : (string * string) list;
}

type parse_error =
  | Parse_error of { message : string; markdown : string }
  | Io_error of { message : string }

type extraction = {
  frontmatter : frontmatter_object option;
  markdown_body : string;
  metadata : page_metadata;
  warning : string option;
}

let make_og_image ~url ?alt ?width ?height () = { url; alt; width; height }

let make_open_graph ?title ?description ?url ?site_name ?(images = []) ?locale
    ?og_type () =
  { title; description; url; site_name; images; locale; og_type }

let make_twitter ?card ?title ?description ?site ?creator ?(images = []) () =
  { card; title; description; site; creator; images }

let make_robots ?index ?follow ?no_archive () = { index; follow; no_archive }
let make_icon ~href ?rel ?sizes ?mime_type () = { href; rel; sizes; mime_type }

let make_page_metadata ?title ?description ?(keywords = []) ?(authors = [])
    ?canonical ?robots ?open_graph ?twitter ?(icons = []) ?(verification = [])
    () =
  {
    title;
    description;
    keywords;
    authors;
    canonical;
    robots;
    open_graph;
    twitter;
    icons;
    verification;
  }

let empty_page_metadata = make_page_metadata ()

let starts_with_frontmatter markdown =
  String.length markdown >= 4 && String.sub markdown 0 4 = "---\n"

let substring_from markdown start =
  String.sub markdown start (String.length markdown - start)

let find_substring_from ~text ~pattern ~start =
  let pattern_len = String.length pattern in
  let text_len = String.length text in
  let rec loop index =
    if index + pattern_len > text_len then None
    else if String.sub text index pattern_len = pattern then Some index
    else loop (index + 1)
  in
  loop start

let take_frontmatter_block markdown =
  if not (starts_with_frontmatter markdown) then None
  else
    match find_substring_from ~text:markdown ~pattern:"\n---\n" ~start:3 with
    | None -> None
    | Some closing_start ->
        let yaml_start = 4 in
        let yaml_len = max 0 (closing_start - yaml_start) in
        let yaml = String.sub markdown yaml_start yaml_len in
        let body = substring_from markdown (closing_start + 5) in
        Some (yaml, body)

let dedupe_last_wins entries =
  entries
  |> List.fold_left
       (fun acc (key, value) ->
         let acc = List.remove_assoc key acc in
         acc @ [ (key, value) ])
       []

let rec of_yaml_value (value : Yaml.value) : frontmatter_value =
  match value with
  | `Null -> Null
  | `Bool value -> Bool value
  | `Float value -> Number value
  | `String value -> String value
  | `A values -> List (List.map of_yaml_value values)
  | `O values ->
      values
      |> List.map (fun (key, value) -> (key, of_yaml_value value))
      |> dedupe_last_wins
      |> fun values -> Object values

let of_yaml_object (value : Yaml.value) : frontmatter_object option =
  match of_yaml_value value with Object values -> Some values | _ -> None

let find_string key (frontmatter : frontmatter_object) =
  match List.assoc_opt key frontmatter with
  | Some (String value) -> Some value
  | _ -> None

let string_value = function String value -> Some value | _ -> None
let bool_value = function Bool value -> Some value | _ -> None

let int_value = function
  | Number value ->
      let integer = int_of_float value in
      if Float.equal (float_of_int integer) value then Some integer else None
  | _ -> None

let object_value = function Object values -> Some values | _ -> None

let string_list_value = function
  | String value -> [ value ]
  | List values -> List.filter_map string_value values
  | _ -> []

let find_bool key frontmatter =
  Option.bind (List.assoc_opt key frontmatter) bool_value

let find_int key frontmatter =
  Option.bind (List.assoc_opt key frontmatter) int_value

let find_object key frontmatter =
  Option.bind (List.assoc_opt key frontmatter) object_value

let find_string_list key frontmatter =
  match List.assoc_opt key frontmatter with
  | Some value -> string_list_value value
  | None -> []

let og_image_of_value = function
  | String url -> Some (make_og_image ~url ())
  | Object fields -> (
      match find_string "url" fields with
      | None -> None
      | Some url ->
          Some
            (make_og_image ~url ?alt:(find_string "alt" fields)
               ?width:(find_int "width" fields)
               ?height:(find_int "height" fields) ()))
  | _ -> None

let open_graph_of_frontmatter frontmatter =
  match find_object "open_graph" frontmatter with
  | None -> None
  | Some fields ->
      let images =
        match List.assoc_opt "images" fields with
        | Some (List values) -> List.filter_map og_image_of_value values
        | Some value -> (
            match og_image_of_value value with
            | Some image -> [ image ]
            | None -> [])
        | None -> []
      in
      let open_graph =
        make_open_graph
          ?title:(find_string "title" fields)
          ?description:(find_string "description" fields)
          ?url:(find_string "url" fields)
          ?site_name:(find_string "site_name" fields)
          ~images
          ?locale:(find_string "locale" fields)
          ?og_type:(find_string "og_type" fields)
          ()
      in
      if
        open_graph.title = None
        && open_graph.description = None
        && open_graph.url = None
        && open_graph.site_name = None
        && open_graph.images = [] && open_graph.locale = None
        && open_graph.og_type = None
      then None
      else Some open_graph

let twitter_of_frontmatter frontmatter =
  match find_object "twitter" frontmatter with
  | None -> None
  | Some fields ->
      let twitter =
        make_twitter
          ?card:(find_string "card" fields)
          ?title:(find_string "title" fields)
          ?description:(find_string "description" fields)
          ?site:(find_string "site" fields)
          ?creator:(find_string "creator" fields)
          ~images:(find_string_list "images" fields)
          ()
      in
      if
        twitter.card = None && twitter.title = None
        && twitter.description = None && twitter.site = None
        && twitter.creator = None && twitter.images = []
      then None
      else Some twitter

let robots_of_frontmatter frontmatter =
  match find_object "robots" frontmatter with
  | None -> None
  | Some fields ->
      let robots =
        make_robots ?index:(find_bool "index" fields)
          ?follow:(find_bool "follow" fields)
          ?no_archive:(find_bool "no_archive" fields)
          ()
      in
      if robots.index = None && robots.follow = None && robots.no_archive = None
      then None
      else Some robots

let icon_of_value = function
  | String href -> Some (make_icon ~href ())
  | Object fields -> (
      match find_string "href" fields with
      | None -> None
      | Some href ->
          Some
            (make_icon ~href ?rel:(find_string "rel" fields)
               ?sizes:(find_string "sizes" fields)
               ?mime_type:(find_string "mime_type" fields)
               ()))
  | _ -> None

let icons_of_frontmatter frontmatter =
  match List.assoc_opt "icons" frontmatter with
  | Some (List values) -> List.filter_map icon_of_value values
  | Some value -> (
      match icon_of_value value with Some icon -> [ icon ] | None -> [])
  | None -> []

let verification_of_frontmatter frontmatter =
  match find_object "verification" frontmatter with
  | None -> []
  | Some fields ->
      fields
      |> List.filter_map (fun (provider, value) ->
          match value with
          | String content -> Some (provider, content)
          | _ -> None)

let page_metadata_of_frontmatter = function
  | None -> empty_page_metadata
  | Some frontmatter ->
      make_page_metadata
        ?title:(find_string "title" frontmatter)
        ?description:(find_string "description" frontmatter)
        ~keywords:(find_string_list "keywords" frontmatter)
        ~authors:(find_string_list "authors" frontmatter)
        ?canonical:(find_string "canonical" frontmatter)
        ?robots:(robots_of_frontmatter frontmatter)
        ?open_graph:(open_graph_of_frontmatter frontmatter)
        ?twitter:(twitter_of_frontmatter frontmatter)
        ~icons:(icons_of_frontmatter frontmatter)
        ~verification:(verification_of_frontmatter frontmatter)
        ()

let warning_for_parse_error ~source_file = function
  | Parse_error { message; _ } ->
      Printf.sprintf
        "markdown frontmatter warning (%s): invalid YAML frontmatter (%s); \
         falling back to full markdown body"
        source_file message
  | Io_error { message } ->
      Printf.sprintf
        "markdown frontmatter warning (%s): could not read markdown (%s); \
         falling back to empty markdown body"
        source_file message

let extract ?(source_file = "<markdown>") markdown =
  match take_frontmatter_block markdown with
  | None ->
      {
        frontmatter = None;
        markdown_body = markdown;
        metadata = empty_page_metadata;
        warning = None;
      }
  | Some (yaml_source, stripped_body) -> (
      if String.trim yaml_source = "" then
        {
          frontmatter = Some [];
          markdown_body = stripped_body;
          metadata = empty_page_metadata;
          warning = None;
        }
      else
        match Yaml.of_string yaml_source with
        | Error (`Msg message) ->
            {
              frontmatter = None;
              markdown_body = markdown;
              metadata = empty_page_metadata;
              warning =
                Some
                  (warning_for_parse_error ~source_file
                     (Parse_error { message; markdown = yaml_source }));
            }
        | Ok value -> (
            match of_yaml_object value with
            | Some frontmatter ->
                {
                  frontmatter = Some frontmatter;
                  markdown_body = stripped_body;
                  metadata = page_metadata_of_frontmatter (Some frontmatter);
                  warning = None;
                }
            | None ->
                {
                  frontmatter = None;
                  markdown_body = markdown;
                  metadata = empty_page_metadata;
                  warning =
                    Some
                      (Printf.sprintf
                         "markdown frontmatter warning (%s): YAML frontmatter \
                          root must be an object/map; falling back to full \
                          markdown body"
                         source_file);
                }))
