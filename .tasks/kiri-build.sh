#!/usr/bin/env bash
set -euo pipefail

if [[ $(uname -s) == Linux ]]; then
  # Kiri's bridge can lose outbound DNS on hosts with forwarding restrictions.
  # The builder itself needs host networking for FROM/registry requests; the
  # build flag also gives RUN steps working DNS for package installation.
  builder=web-frameworks-kiri
  if ! kiri buildx inspect "$builder" >/dev/null 2>&1; then
    kiri buildx create --name "$builder" --driver docker-container \
      --driver-opt network=host --driver-opt default-load=true >/dev/null ||
      kiri buildx inspect "$builder" >/dev/null
  fi
  exec kiri build --builder "$builder" --network host --load "$@"
fi

exec kiri build --load "$@"
