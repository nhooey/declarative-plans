---
state: in-progress
needs:
  - bootstrap-schema
touches:
  - src/parser/
---

# Extract parser

## Observed state

Parsing helpers sit inside the monolithic entrypoint.

## Desired state

Parsing lives in a dedicated module under `src/parser/`.

## Transition

Move frontmatter and section parsing into `src/parser/` and keep behavior unchanged.
