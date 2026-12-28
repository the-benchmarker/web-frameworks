# syntax=docker/dockerfile:1
FROM curlimages/curl:8.24.0 AS curl
FROM dart:3.14 AS build

WORKDIR /app
COPY pubspec.yaml pubspec.yaml
RUN dart pub get
{{#files}}
COPY '{{source}}' '{{target}}'
{{/files}}

# Build the executable and the native libraries produced by package hooks.
RUN dart build cli -t server.dart -o /build
{{#tmp}}
# Dox keeps an uploaded file above 1 MiB in /tmp, which scratch does not have.
RUN mkdir -p /extra/tmp && chmod 1777 /extra/tmp
{{/tmp}}

FROM scratch
COPY --from=build /bin/sh /bin/sh
COPY --from=build /runtime/ /
COPY --from=build /build/bundle/ /app/
{{#tmp}}
COPY --from=build /extra/ /
{{/tmp}}
COPY --from=curl /usr/bin/curl curl

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1
ENTRYPOINT {{{command}}}
