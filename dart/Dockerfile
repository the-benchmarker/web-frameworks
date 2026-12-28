FROM dart:3.14 AS build

WORKDIR /app/{{source_dir}}
COPY benchmark/pubspec.yaml /app/benchmark/
COPY {{source_dir}}/pubspec.yaml ./
RUN dart pub get

COPY benchmark/lib /app/benchmark/lib
COPY {{source_dir}}/ ./
{{#bootstrap}}
RUN {{{.}}}
{{/bootstrap}}

{{^vm}}
RUN dart build cli -t server.dart -o /build
{{#tmp}}
# Dox spills uploads larger than 1 MiB to disk.
RUN mkdir -p -m 1777 /extra/tmp
{{/tmp}}

FROM scratch
COPY --from=build /runtime/ /
COPY --from=build /build/bundle/ /app/
{{#tmp}}
COPY --from=build /extra/ /
{{/tmp}}
{{/vm}}
ENTRYPOINT {{{command}}}
