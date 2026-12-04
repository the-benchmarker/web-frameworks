FROM debian:trixie-slim AS build

WORKDIR /usr/src/app

ARG DEBIAN_FRONTEND=noninteractive
ARG GOOSE_COMMIT=3fcfb2fd38d8b96d21d7e6baa32c666ce0d60d22

RUN apt-get -qq update && \
  apt-get -y install --no-install-recommends \
    build-essential \
    ca-certificates \
    cmake \
    git \
    ninja-build \
    wget \
    {{#build_deps}}{{{.}}} {{/build_deps}} && \
  rm -rf /var/lib/apt/lists/*

RUN git clone https://github.com/aardappel/goose.git /opt/goose && \
  git -C /opt/goose checkout -q "${GOOSE_COMMIT}" && \
  cmake -S /opt/goose -B /opt/goose/build -G Ninja -DCMAKE_BUILD_TYPE=Release && \
  cmake --build /opt/goose/build --target goose && \
  ln -sf /opt/goose/build/goose /usr/local/bin/goose

{{#files}}
  COPY '{{source}}' '{{target}}'
{{/files}}

{{#download}}
  RUN {{{.}}}
{{/download}}

{{#build}}
  RUN {{{.}}}
{{/build}}



FROM debian:trixie-slim

WORKDIR /opt/web

RUN apt-get -qq update && \
  apt-get -qy install --no-install-recommends \
    curl \
    {{#bin_deps}}{{{.}}} {{/bin_deps}} && \
  rm -rf /var/lib/apt/lists/*

{{#binaries}}
  COPY --from=build /usr/src/app/{{.}} {{{.}}}
{{/binaries}}

{{#static_files}}
  COPY '{{source}}' '{{target}}'
{{/static_files}}

{{#environment}}
  ENV {{{.}}}
{{/environment}}

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1

ENTRYPOINT {{{command}}}
