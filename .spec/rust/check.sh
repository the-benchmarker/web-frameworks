#!/usr/bin/env bash
set -euo pipefail

(( $# )) || exit 0
# Do not follow mod declarations into unchanged source files.
rustfmt --check --edition 2024 --style-edition 2024 --config skip_children=true -- "$@"
