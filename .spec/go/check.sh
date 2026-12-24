#!/usr/bin/env bash
set -euo pipefail

(( $# )) || exit 0
# Go 1.27 exits nonzero and prints the diff when formatting is needed.
gofmt -s -d "$@"
