let fail name expected actual =
  failwith (Printf.sprintf "%s: expected %s, got %s" name expected actual)

let string_option = function None -> "None" | Some value -> "Some " ^ value

let check_string_option name expected actual =
  if expected <> actual then
    fail name (string_option expected) (string_option actual)

let check_string_list name expected actual =
  if expected <> actual then
    fail name
      ("[" ^ String.concat "; " expected ^ "]")
      ("[" ^ String.concat "; " actual ^ "]")

let check_bool_option name expected actual =
  let show = function
    | None -> "None"
    | Some true -> "Some true"
    | Some false -> "Some false"
  in
  if expected <> actual then fail name (show expected) (show actual)

let check_int_option name expected actual =
  let show = function
    | None -> "None"
    | Some value -> "Some " ^ string_of_int value
  in
  if expected <> actual then fail name (show expected) (show actual)

let () =
  let extraction =
    Utopia_markdown.extract_frontmatter
      {|---
title: Full Metadata
description: Metadata description
keywords:
  - ocaml
  - rsc
authors: Ada
canonical: https://example.test/docs
robots:
  index: false
  follow: true
  no_archive: true
open_graph:
  title: OG Title
  description: OG Description
  url: https://example.test/og
  site_name: Utopia Test
  locale: en_US
  og_type: article
  images:
    - url: /og.png
      alt: OG Alt
      width: 1200
      height: 630
twitter:
  card: summary_large_image
  title: Twitter Title
  description: Twitter Description
  site: '@utopia'
  creator: '@ada'
  images:
    - /twitter.png
icons:
  - href: /favicon.ico
    rel: icon
    sizes: 32x32
    mime_type: image/x-icon
verification:
  google: google-token
  custom: custom-token
---

# Body
|}
  in
  let metadata : Utopia_markdown.page_metadata = extraction.metadata in
  check_string_option "title" (Some "Full Metadata") metadata.title;
  check_string_option "description" (Some "Metadata description")
    metadata.description;
  check_string_list "keywords" [ "ocaml"; "rsc" ] metadata.keywords;
  check_string_list "authors" [ "Ada" ] metadata.authors;
  check_string_option "canonical" (Some "https://example.test/docs")
    metadata.canonical;
  (match metadata.robots with
  | None -> failwith "robots: expected metadata"
  | Some robots ->
      check_bool_option "robots.index" (Some false) robots.index;
      check_bool_option "robots.follow" (Some true) robots.follow;
      check_bool_option "robots.no_archive" (Some true) robots.no_archive);
  (match metadata.open_graph with
  | None -> failwith "open_graph: expected metadata"
  | Some open_graph -> (
      check_string_option "open_graph.title" (Some "OG Title") open_graph.title;
      check_string_option "open_graph.description" (Some "OG Description")
        open_graph.description;
      check_string_option "open_graph.url" (Some "https://example.test/og")
        open_graph.url;
      check_string_option "open_graph.site_name" (Some "Utopia Test")
        open_graph.site_name;
      check_string_option "open_graph.locale" (Some "en_US") open_graph.locale;
      check_string_option "open_graph.og_type" (Some "article")
        open_graph.og_type;
      match open_graph.images with
      | [ image ] ->
          check_string_option "open_graph.image.url" (Some "/og.png")
            (Some image.url);
          check_string_option "open_graph.image.alt" (Some "OG Alt") image.alt;
          check_int_option "open_graph.image.width" (Some 1200) image.width;
          check_int_option "open_graph.image.height" (Some 630) image.height
      | _ -> failwith "open_graph.images: expected one image"));
  (match metadata.twitter with
  | None -> failwith "twitter: expected metadata"
  | Some twitter ->
      check_string_option "twitter.card" (Some "summary_large_image")
        twitter.card;
      check_string_option "twitter.title" (Some "Twitter Title") twitter.title;
      check_string_option "twitter.description" (Some "Twitter Description")
        twitter.description;
      check_string_option "twitter.site" (Some "@utopia") twitter.site;
      check_string_option "twitter.creator" (Some "@ada") twitter.creator;
      check_string_list "twitter.images" [ "/twitter.png" ] twitter.images);
  (match metadata.icons with
  | [ icon ] ->
      check_string_option "icon.href" (Some "/favicon.ico") (Some icon.href);
      check_string_option "icon.rel" (Some "icon") icon.rel;
      check_string_option "icon.sizes" (Some "32x32") icon.sizes;
      check_string_option "icon.mime_type" (Some "image/x-icon") icon.mime_type
  | _ -> failwith "icons: expected one icon");
  if
    metadata.verification
    <> [ ("google", "google-token"); ("custom", "custom-token") ]
  then failwith "verification: expected provider tokens"
