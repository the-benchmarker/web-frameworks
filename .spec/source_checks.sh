#!/usr/bin/env bash
set -euo pipefail

if (( $# < 1 || $# > 2 )); then
  echo "Usage: bash .spec/source_checks.sh <base-ref> [language]" >&2
  exit 2
fi

base=$1
requested=${2:-}
languages=()

# Keep mapfile's array in this shell and propagate Git errors via pipefail.
shopt -s lastpipe
for patterns in .spec/*/paths; do
  directory=${patterns%/paths}
  language=${directory##*/}
  [[ -z $requested || $requested == "$language" ]] || continue

  mapfile -t paths < "$patterns"
  if (( ${#paths[@]} == 0 )); then
    echo "Missing Git path patterns in $patterns" >&2
    exit 2
  fi

  # Prefix paths with ./ so tools treat names like @args.py as files.
  git diff --merge-base --name-only --no-renames --diff-filter=AMT \
    --line-prefix=./ -z "$base" -- "${paths[@]}" | mapfile -d '' -t files

  if [[ -n $requested ]]; then
    if (( ${#files[@]} )); then
      bash "$directory/check.sh" "${files[@]}"
    else
      echo "No changed $language files."
    fi
    exit 0
  fi

  if (( ${#files[@]} )); then
    languages+=("$language")
  fi
done

if [[ -n $requested ]]; then
  echo "Unknown source check: $requested" >&2
  exit 2
fi

jq -cn '$ARGS.positional' --args "${languages[@]}"
