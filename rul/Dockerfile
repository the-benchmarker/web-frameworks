FROM debian:13-slim AS build

ARG DEBIAN_FRONTEND=noninteractive
RUN apt-get -qq update && \
  apt-get -y install --no-install-recommends \
    curl \
    ca-certificates \
    {{#build_deps}}{{{.}}} {{/build_deps}} && \
  rm -rf /var/lib/apt/lists/*

WORKDIR /src

ARG RUL_VERSION=v1.3.4

RUN set -eux; \
  case "$(uname -m)" in \
    aarch64|arm64) \
      RUL_TAR="rul-linux-aarch64.tar.gz"; \
      RUL_SHA="bff14966e3907c985a280f05fbabb21222f3393fb6a163739d9c79c500bafd99" ;; \
    *) \
      RUL_TAR="rul-linux-x86_64.tar.gz"; \
      RUL_SHA="38ebddd0d3cfab4b96dbc16ce88bf26d1566a155478fa0858fdcfced67cf7428" ;; \
  esac; \
  curl -fsSL "https://github.com/rul-lang/rul/releases/download/${RUL_VERSION}/${RUL_TAR}" -o /tmp/rul.tar.gz; \
  echo "${RUL_SHA}  /tmp/rul.tar.gz" | sha256sum -c -; \
  tar -xzf /tmp/rul.tar.gz -C /usr/local/bin rul; \
  chmod 0755 /usr/local/bin/rul; \
  rm -f /tmp/rul.tar.gz; \
  curl -fsSL "https://github.com/rul-lang/rul/archive/refs/tags/${RUL_VERSION}.tar.gz" -o /tmp/rul-src.tar.gz; \
  mkdir -p /opt/rul; \
  tar -xzf /tmp/rul-src.tar.gz --strip-components=1 -C /opt/rul "rul-${RUL_VERSION#v}/stdlib"; \
  rm -f /tmp/rul-src.tar.gz

{{#bootstrap}}
  RUN {{{.}}}
{{/bootstrap}}

{{#files}}
  COPY '{{source}}' '{{target}}'
{{/files}}

RUN /usr/local/bin/rul link --optimize \
    /opt/enzy/src/wire/enzy_wire.rul \
    /opt/enzy/src/reactor/enzy_reactor.rul \
    /opt/rul/stdlib/json_tape.rul \
    /opt/rul/stdlib/sha256.rul \
    /src/app.rul \
    -o /src/app.rl \
    --entry app::main && \
  /usr/local/bin/rul build -O --target-cpu baseline /src/app.rl -o /src/server && \
  chmod 0755 /src/server /src/entrypoint.sh

FROM debian:13-slim

RUN apt-get -qq update && \
  apt-get -y install --no-install-recommends \
    curl \
    {{#deps}}{{{.}}} {{/deps}} && \
  rm -rf /var/lib/apt/lists/*

COPY --from=build /src/server /opt/web/server
COPY --from=build /src/entrypoint.sh /opt/web/entrypoint.sh

{{#environment}}
  ENV {{{.}}}
{{/environment}}

EXPOSE 3000

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1

ENTRYPOINT {{{command}}}
