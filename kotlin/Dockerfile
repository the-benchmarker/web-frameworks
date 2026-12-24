FROM gradle:9-jdk{{language.java.version}} AS build

WORKDIR /usr/src/app

{{#files}}
  COPY '{{source}}' '{{target}}'
{{/files}}

RUN gradle build


FROM eclipse-temurin:{{language.java.version}}-jre

WORKDIR /usr/src/app

RUN apt-get -qq update && \
  apt-get -qy install --no-install-recommends curl && \
  rm -rf /var/lib/apt/lists/*

COPY --from=build /usr/src/app/build/libs/server.jar /usr/src/app/build/libs/server.jar

# Disable java.util.logging in the runtime image, including HTTP server errors.
RUN echo '.level=OFF' > "$JAVA_HOME/conf/logging.properties"

HEALTHCHECK CMD curl --fail http://0.0.0.0:3000 || exit 1

ENTRYPOINT ["java", "-server", "-jar", "/usr/src/app/build/libs/server.jar"]
