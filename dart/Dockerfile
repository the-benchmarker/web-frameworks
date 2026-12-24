# syntax=docker/dockerfile:1
FROM curlimages/curl:8.24.0 AS curl
FROM dart:3.14 AS build

WORKDIR /app
COPY --parents pubspec.yaml pubspec.lock */pubspec.yaml ./
RUN dart pub get --enforce-lockfile

COPY benchmark/lib benchmark/lib
WORKDIR /app/{{framework_name}}
{{#files}}
COPY '{{framework_name}}/{{source}}' '{{target}}'
{{/files}}

# Build the executable and the native libraries produced by package hooks.
RUN dart build cli -t server.dart -o /build
{{#libgcc_s}}
# Dox's native libraries also need libgcc_s, which is absent from /runtime.
RUN mkdir /extra && cp --parents /lib/*-linux-gnu/libgcc_s.so.1 /extra/
{{/libgcc_s}}

FROM scratch
COPY --from=build /bin/sh /bin/sh
COPY --from=build /runtime/ /
COPY --from=build /build/bundle/ /app/
{{#libgcc_s}}
COPY --from=build /extra/ /
{{/libgcc_s}}
COPY --from=curl /usr/bin/curl curl

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1
ENTRYPOINT {{{command}}}
