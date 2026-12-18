---
state: approved
needs:
  - adopt-format
---

# Downstream app

Downstream app adopts the shared CLI formatting output from the core platform.

## Non-Goals

Core schema changes belong to `01 Core platform` rather than this plan.

## Desired state

Downstream app consumes the core platform CLI formatter without local forks.

### Check

Downstream integration checks pass against the shared formatter.
