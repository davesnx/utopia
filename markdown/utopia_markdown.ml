type frontmatter_value = Frontmatter.frontmatter_value =
  | Null
  | Bool of bool
  | Number of float
  | String of string
  | List of frontmatter_value list
  | Object of (string * frontmatter_value) list

type frontmatter_object = Frontmatter.frontmatter_object

type og_image = Frontmatter.og_image = {
  url : string;
  alt : string option;
  width : int option;
  height : int option;
}

type open_graph = Frontmatter.open_graph = {
  title : string option;
  description : string option;
  url : string option;
  site_name : string option;
  images : og_image list;
  locale : string option;
  og_type : string option;
}

type twitter = Frontmatter.twitter = {
  card : string option;
  title : string option;
  description : string option;
  site : string option;
  creator : string option;
  images : string list;
}

type robots = Frontmatter.robots = {
  index : bool option;
  follow : bool option;
  no_archive : bool option;
}

type icon = Frontmatter.icon = {
  href : string;
  rel : string option;
  sizes : string option;
  mime_type : string option;
}

type page_metadata = Frontmatter.page_metadata = {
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

type extraction = Frontmatter.extraction = {
  frontmatter : frontmatter_object option;
  markdown_body : string;
  metadata : page_metadata;
  warning : string option;
}

let make_og_image = Frontmatter.make_og_image
let make_open_graph = Frontmatter.make_open_graph
let make_twitter = Frontmatter.make_twitter
let make_robots = Frontmatter.make_robots
let make_icon = Frontmatter.make_icon
let make_page_metadata = Frontmatter.make_page_metadata
let empty_page_metadata = Frontmatter.empty_page_metadata
let page_metadata_of_frontmatter = Frontmatter.page_metadata_of_frontmatter

let extract_frontmatter ?source_file markdown =
  Frontmatter.extract ?source_file markdown

let frontmatter_object_of_list (values : (string * frontmatter_value) list) :
    frontmatter_object =
  values

let doc_of_string input =
  let extraction = extract_frontmatter input in
  Cmarkit.Doc.of_string ~layout:true ~strict:false extraction.markdown_body

let element_of_doc ?(components = Components.make ()) doc =
  Render.of_doc ~safety:Render.State.Unsafe ~components doc

let render_doc_to_html doc = ReactDOM.renderToStaticMarkup (element_of_doc doc)
let render_string_to_html input = input |> doc_of_string |> render_doc_to_html
