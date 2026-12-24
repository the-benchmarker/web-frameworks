#!/usr/bin/env bash
set -euo pipefail

(( $# )) || exit 0
bin=.spec/javascript/node_modules/.bin
status=0

"$bin/oxlint" --deny-warnings --no-ignore -- "$@" || status=1
"$bin/prettier" --config javascript/.prettierrc --check -- "$@" || status=1

exit "$status"
