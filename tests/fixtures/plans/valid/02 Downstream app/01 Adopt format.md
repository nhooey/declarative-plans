---
state: approved
needs:
  - 01 Core platform/add-cli-format
touches:
  - app/cli/
---

# Adopt format

## Desired state

The downstream CLI delegates output formatting to the core platform module.

## Transition

Switch `app/cli/` to invoke the shared formatter and remove local formatting helpers.
