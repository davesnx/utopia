---
title: faq
description: common questions about the markdown demo
updated: 2026-04-07
author: utopia team
tags:
  - docs
  - guide
  - getting-started
---

# faq

## what is this?

a minimal markdown demo with three routes. each page uses **frontmatter** to define metadata in YAML at the top of the file.

## why markdown pages?

because short product notes are easier to maintain in plain text. markdown pages are first-class citizens in the RSC pipeline — they participate in layouts, render through the same React component tree as code pages, and expose frontmatter metadata through a server-side API.

## how does frontmatter work?

a YAML block between `---` fences at the top of the file:

```yaml
---
title: faq
description: common questions
tags:
  - docs
  - guide
---
```

the compiler extracts the frontmatter at build time — runtime rendering never reads the `.md` file. `title` and `description` are auto-promoted to `<head>` metadata. all other fields are available via `Utopia.Markdown.frontmatter ~path`.

## is this final ui?

no. this is a stripped shell for route and content testing.
