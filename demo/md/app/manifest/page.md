---
title: manifest
description: design principles and constraints
updated: 2026-04-07
version: 0.1
is_draft: false
palette:
  base: "#151515"
  accent: "#ffa759"
  text: "rgb(240 240 236 / 0.8)"
---

# manifest

## principles

- keep the surface minimal.
- use markdown for content-first pages.
- render only what is necessary.

## palette

| token   | value                        |
|---------|------------------------------|
| base    | `#151515`                    |
| accent  | `#ffa759`                    |
| text    | `rgb(240 240 236 / 0.8)`    |

## constraints

1. no client javascript unless explicitly needed.
2. static by default — pages without `let before` are pre-rendered.
3. frontmatter is generic metadata — no routing or layout control.
