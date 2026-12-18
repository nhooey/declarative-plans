---
state: approved
needs:
  - foundation-goal
  - runtime-goal
---

# Core platform

Core platform establishes the schema and runtime components for downstream tools.

## Non-Goals

UI styling and external deployment automation remain outside this plan.

## Desired state

Both the foundation schema and runtime command suite are implemented and verified.

### Check

Run `plans check --strict` and the unit test suite with zero failures.
