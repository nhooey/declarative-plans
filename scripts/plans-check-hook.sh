#!/usr/bin/env bash
# PostToolUse (Write|Edit) hook: run `plans check` after an edit to a plan
# node, and add any finding beside the edit's result. It never blocks.
#
# Decides from the written path alone, starting no process: exits at once
# unless `file_path` is a `.md` under the plan root in a project that has
# that folder. The plan root defaults to `plans`, or the `Plan root:` line
# in `.agents/skills/software-design-declarative-plan-graph.preferences.md`,
# the project's (under $CLAUDE_PROJECT_DIR) over the user's (under ~).
#
# Anything else goes to plans_check_hook.clj beside this script, which skips
# non-node files (`README.md`, `_*-decisions.md`, `_data/**`, `data/**`) and
# invokes the Nix-packaged `plans` CLI (`PLANS_BIN` if set, else `plans` on
# PATH). Does nothing when `bb` or `plans` is unavailable.

set -u

# Read the entire hook payload without starting a subprocess.
IFS= read -r -d '' input || true

[[ $input =~ \"file_path\"[[:space:]]*:[[:space:]]*\"([^\"]*\.md)\" ]] || exit 0
path=${BASH_REMATCH[1]}

name=software-design-declarative-plan-graph.preferences.md
folder=plans
for prefs in "${HOME:-}/.agents/skills/$name" "${CLAUDE_PROJECT_DIR:-}/.agents/skills/$name"; do
  [ -f "$prefs" ] || continue
  while IFS= read -r line || [ -n "$line" ]; do
    if [[ $line =~ ^[-*[:space:]]*[Pp]lan\ root:[[:space:]]*\`?([^\`[:space:]]+) ]]; then
      folder=${BASH_REMATCH[1]%/}
    fi
  done <"$prefs"
done
folder=${folder#./}

[[ $path == /* ]] || path=$PWD/$path
[[ $path == */"$folder"/* ]] || exit 0
root=${path%%/"$folder"/*}
rest=${path#"$root/$folder/"}
[ -d "$root/$folder" ] || exit 0

here=${BASH_SOURCE[0]%/*}
[ "$here" != "${BASH_SOURCE[0]}" ] || here=.
command -v bb >/dev/null 2>&1 || exit 0
if [ -n "${PLANS_BIN:-}" ]; then
  [ -x "$PLANS_BIN" ] || exit 0
else
  command -v plans >/dev/null 2>&1 || exit 0
fi
exec bb "$here/plans_check_hook.clj" "$root" "$folder" "$rest" <<<"$input"
