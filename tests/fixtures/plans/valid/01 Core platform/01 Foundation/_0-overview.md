---
state: implemented
needs:
  - bootstrap-schema
---

# Foundation

Foundation defines the core data model used by runtime commands.

## Non-Goals

CLI formatting belongs to the runtime domain rather than foundation.

## Desired state

Schema definitions and validators live in one shared module.

### Check

Schema unit tests pass without regressions.
