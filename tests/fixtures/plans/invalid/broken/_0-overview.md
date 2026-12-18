---
state: approved
needs:
  - bad-schema
  - missing-dep
  - cycle-alpha
  - cycle-beta
  - done-needs-open
  - missing-section
---

# Broken plan

Broken plan gathers schema, link, cycle, lifecycle, and body errors in one tree.

## Non-Goals

Fixing these deliberate errors is out of scope for the invalid fixture.

## Desired state

Every deliberate defect is reported deterministically by `plans check`.

### Check

`plans check --json` reports all expected error codes.
