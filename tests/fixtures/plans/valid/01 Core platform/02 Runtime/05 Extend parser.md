---
state: approved
needs:
  - bootstrap-schema
touches:
  - src/parser/lexer.clj
---

# Extend parser

## Desired state

The parser reports line numbers for malformed fenced blocks.

## Transition

Add line tracking to `src/parser/lexer.clj`.
