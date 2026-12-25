FROM ghcr.io/bradwestness/terrane:0.13.0 AS build

WORKDIR /app

{{#bootstrap}}
  RUN {{{.}}}
{{/bootstrap}}

{{#files}}
  COPY '{{source}}' '{{target}}'
{{/files}}

RUN terrane verify core.trn.v.md \
 && terrane build . --native --no-verify -o /app/server

FROM debian:bookworm-slim

RUN apt-get -qq update && \
  apt-get -y install --no-install-recommends ca-certificates curl {{#deps}}{{{.}}} {{/deps}} && \
  rm -rf /var/lib/apt/lists/*

COPY --from=build /app/server /usr/local/bin/server

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1

ENTRYPOINT {{{command}}}
