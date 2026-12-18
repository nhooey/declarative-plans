---
state: approved
needs:
  - extract-parser
  - add-cli-format
touches:
  - src/runner/
---

# Wire runner

## Desired state

The top-level runner dispatches commands through the extracted parser and formatter.

## Transition

Connect `src/runner/` to the parser and CLI formatter modules.
