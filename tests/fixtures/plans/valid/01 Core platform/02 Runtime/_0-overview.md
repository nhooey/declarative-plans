---
state: approved
needs:
  - extract-parser
  - add-cli-format
  - add-doc-index
  - add-cli-help
  - extend-parser
  - wire-runner
---

# Runtime

Runtime delivers parsing, formatting, documentation, and execution commands.

## Non-Goals

Legacy compatibility shims are out of scope once the new parser lands.

## Desired state

Every runtime command reads validated records and renders deterministic output.

### Check

All runtime unit and golden output checks pass.
