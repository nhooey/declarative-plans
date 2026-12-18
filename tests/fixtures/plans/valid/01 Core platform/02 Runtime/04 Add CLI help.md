---
state: approved
needs:
  - bootstrap-schema
touches:
  - src/cli/help.clj
---

# Add CLI help

## Desired state

Every subcommand prints aligned usage and flag descriptions.

## Transition

Add dedicated help text definitions in `src/cli/help.clj`.
