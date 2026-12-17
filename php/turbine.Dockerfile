FROM katisuhara/turbine-php:0.5.8-php8.5-nts

COPY --from=composer/composer:latest-bin --link /composer /usr/local/bin/composer

WORKDIR /var/www/html

{{#environment}}
ENV {{{.}}}
{{/environment}}

{{#files}}
COPY '{{source}}' '{{target}}'
{{/files}}

{{#bootstrap}}
RUN {{{.}}}
{{/bootstrap}}

HEALTHCHECK CMD curl --fail http://127.0.0.1:3000/ || exit 1
