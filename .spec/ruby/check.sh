#!/usr/bin/env bash
set -euo pipefail

(( $# )) || exit 0
bundle exec rubocop --config .rubocop.yml -- "$@"
