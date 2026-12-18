---
state: implemented
touches:
  - src/schema/
---

# Bootstrap schema

## Observed state

Input records were parsed ad hoc across individual command handlers.

## Desired state

A single schema module validates record fields before commands execute.

## Transition

Create the schema module under `src/schema/` and cover valid and invalid inputs.
