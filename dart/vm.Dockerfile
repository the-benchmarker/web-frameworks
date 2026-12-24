# syntax=docker/dockerfile:1
FROM dart:3.14

WORKDIR /app
COPY --parents pubspec.yaml pubspec.lock */pubspec.yaml ./
RUN dart pub get --enforce-lockfile

COPY benchmark/lib benchmark/lib
WORKDIR /app/{{framework_name}}
{{#files}}
COPY '{{framework_name}}/{{source}}' '{{target}}'
{{/files}}

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1
ENTRYPOINT {{{command}}}
