FROM ubuntu:26.04 AS build

ARG DEBIAN_FRONTEND=noninteractive
RUN apt-get -qq update && \
  apt-get -y install --no-install-recommends \
    curl \
    ca-certificates \
    clang \
    lld \
    libc6-dev \
    z3 \
    {{#build_deps}}{{{.}}} {{/build_deps}} && \
  rm -rf /var/lib/apt/lists/*

WORKDIR /src

ARG TAUT_VERSION=v0.8.0
ARG KOVA_VERSION=v1.4.0

RUN set -eux; \
  case "$(uname -m)" in \
    aarch64|arm64) \
      ARCH_TRIPLE="aarch64-unknown-linux-gnu"; \
      TAUT_SHA="5b999fb35ef88a92de4d36dc69775364ab0c68e14f08ba4737d94bb8f2b4d8ff"; \
      KOVA_SHA="811f77d4ff93650aba308f795c8f4e0f56fc3c3b5c4f4ba4b57df7baf1a240d4" ;; \
    *) \
      ARCH_TRIPLE="x86_64-unknown-linux-gnu"; \
      TAUT_SHA="4deaad4f4ade338a5d77393b6798e339063cd21964bdc97d926d6cc718da051b"; \
      KOVA_SHA="b0a845569ebf79c396e69ed32a9b46dbdf3759a6557d23849e8f304b1ec22b47" ;; \
  esac; \
  curl -fsSL "https://github.com/taut-lang/taut/releases/download/${TAUT_VERSION}/taut-${TAUT_VERSION}-${ARCH_TRIPLE}.tar.gz" -o /tmp/taut.tar.gz; \
  echo "${TAUT_SHA}  /tmp/taut.tar.gz" | sha256sum -c -; \
  mkdir -p /opt/taut; \
  tar -xzf /tmp/taut.tar.gz --strip-components=1 -C /opt/taut; \
  rm -f /tmp/taut.tar.gz; \
  curl -fsSL "https://github.com/taut-lang/kova/releases/download/${KOVA_VERSION}/kova-${KOVA_VERSION}-${ARCH_TRIPLE}.tar.gz" -o /tmp/kova.tar.gz; \
  echo "${KOVA_SHA}  /tmp/kova.tar.gz" | sha256sum -c -; \
  mkdir -p /opt/kova; \
  tar -xzf /tmp/kova.tar.gz --strip-components=1 -C /opt/kova; \
  rm -f /tmp/kova.tar.gz

{{#bootstrap}}
  RUN {{{.}}}
{{/bootstrap}}

{{#files}}
  COPY '{{source}}' '{{target}}'
{{/files}}

ENV TAUT_STD_DIR=/opt/taut/share/taut/std
ENV KOVA_BIN=/opt/kova/bin/kova

RUN /opt/taut/bin/taut build /src/main.taut --backend kova --opt O3 -o /src/server

FROM debian:13-slim

RUN apt-get -qq update && \
  apt-get -y install --no-install-recommends \
    curl \
    {{#deps}}{{{.}}} {{/deps}} && \
  rm -rf /var/lib/apt/lists/*

COPY --from=build /src/server /server

{{#environment}}
  ENV {{{.}}}
{{/environment}}

EXPOSE 3000

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1

ENTRYPOINT {{{command}}}
