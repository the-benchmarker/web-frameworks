FROM debian:13-slim AS build

WORKDIR /opt/vlang

RUN apt-get -qq update && \
  apt-get -qy install --no-install-recommends \
    build-essential \
    git && \
  {{#build_deps.length}}
  apt-get -y install {{#build_deps}}{{.}} {{/build_deps}} && \
  {{/build_deps.length}}
  rm -rf /var/lib/apt/lists/*

ENV PATH=/opt/vlang:$PATH \
  GIT_SSL_NO_VERIFY=1


# `make` bootstraps V by cloning vlang/vc, the C-translated compiler generated
# from vlang/v master. Keep vc pinned to the revision generated from V 0.5.2,
# which bootstraps the requested V 0.5.3 source without letting a moving vc
# branch get ahead of the source. `local=1` prevents make from updating vc.
# `local` also gates the tcc fetch, and the bootstrap links libgc out of that
# bundle, so run `fresh_tcc` first.
RUN git clone https://github.com/vlang/v /opt/vlang && \
    cd /opt/vlang && \
    git checkout 0.5.3 && \
    make fresh_tcc && \
    git clone --filter=blob:none https://github.com/vlang/vc ./vc && \
    git -C ./vc checkout 7eb8c54a3843e5107d5af06d7a8c3e928f322475 && \
    make local=1

RUN ln -s /opt/vlang/v /usr/bin/v

{{#download}}
  RUN {{{.}}}
{{/download}}

WORKDIR /app

{{#files}}
  COPY '{{source}}' '{{target}}'
{{/files}}

{{#bootstrap}}
  RUN {{{.}}}
{{/bootstrap}}

RUN v {{#build_flags}} {{{.}}} {{/build_flags}} . -o server



FROM debian:13-slim

WORKDIR /app

RUN apt-get -qq update && \
  apt-get -y install --no-install-recommends curl liburing2 && \
  rm -rf /var/lib/apt/lists/*

# Copy the built binary
COPY --from=build /app /app

HEALTHCHECK --interval=30s --timeout=10s --retries=3 --start-period=40s \
  CMD curl --fail http://0.0.0.0:3000 || exit 1

ENTRYPOINT {{{command}}}
