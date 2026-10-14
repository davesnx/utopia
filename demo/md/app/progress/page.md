---
title: progress
description: current build status and roadmap
updated: 2026-04-07
status: active
progress: 0.6
contributors:
  - name: davesnx
    role: lead
  - name: utopia-bot
    role: automation
milestones:
  - label: markdown routes
    done: true
  - label: frontmatter extraction
    done: true
  - label: table rendering
    done: true
  - label: footnote rendering
    done: true
  - label: custom components
    done: false
---

# progress

current status: **active build phase**.

## done

- markdown route support is wired.
- app shell is simplified.
- navigation is reduced to three links.
- frontmatter extraction with full YAML support[^1].
- tables render with semantic elements and alignment classes.
- footnotes render with backlinks[^2].

## next

1. keep refining the content.
2. connect real data when needed.
3. custom markdown components per project.

[^1]: uses the `Yaml` library with `Utopia_markdown.extract_frontmatter`.
[^2]: each footnote reference gets a unique backlink ID.
