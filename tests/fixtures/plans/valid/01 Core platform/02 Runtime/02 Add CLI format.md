---
state: approved
needs:
  - bootstrap-schema
touches:
  - src/cli/
---

# Add CLI format

## Desired state

Output formatters support both plain text and JSON modes consistently.

## Transition

Implement the shared output formatter under `src/cli/`.
