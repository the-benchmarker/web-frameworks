FROM dunglas/frankenphp:1-php8.5

COPY --from=composer/composer:latest-bin --link /composer /usr/local/bin/composer

WORKDIR /app

RUN apt-get -qq update && \
  apt-get -y install --no-install-recommends unzip && \
  rm -rf /var/lib/apt/lists/*

RUN install-php-extensions pcntl

{{#environment}}
ENV {{{.}}}
{{/environment}}
ENV CADDY_EXTRA_CONFIG=

{{#files}}
COPY '{{source}}' '{{target}}'
{{/files}}

{{#bootstrap}}
RUN {{{.}}}
{{/bootstrap}}

COPY <<'EOT' /usr/local/etc/php/conf.d/zz-benchmark.ini
display_errors=Off
log_errors=Off
error_log=/dev/null
EOT

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1

{{#command}}
ENTRYPOINT {{{.}}}
{{/command}}
