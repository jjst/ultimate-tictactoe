FROM sbtscala/scala-sbt:eclipse-temurin-21.0.7_6_1.10.11_2.13.16 AS build
WORKDIR /build
COPY project/build.properties project/*.sbt project/
COPY build.sbt ./
RUN sbt update
COPY src src
RUN sbt stage

FROM eclipse-temurin:21-jre
COPY --from=build --chown=nobody:nogroup /build/target/universal/stage /app
USER nobody
# Listens on $PORT, or 8080 by default.
CMD ["/app/bin/ultimate-tictactoe-server"]
