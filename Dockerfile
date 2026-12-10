# syntax=docker/dockerfile:1

FROM clojure:temurin-21-tools-deps-alpine AS builder
WORKDIR /build

COPY deps.edn build.clj ./
RUN clojure -P -M:web && clojure -P -T:build

COPY src ./src
COPY resources ./resources
RUN clojure -T:build uber

FROM eclipse-temurin:21-jre-alpine AS runtime
WORKDIR /app

RUN addgroup -S fairground && adduser -S fairground -G fairground

COPY --from=builder /build/target/fairground-web.jar /app/fairground-web.jar
COPY content/reference /app/content/reference
RUN mkdir -p /app/saves && chown -R fairground:fairground /app

USER fairground

ENV FAIRGROUND_HOST=0.0.0.0 \
    FAIRGROUND_PORT=8080 \
    FAIRGROUND_CONTENT_DIR=/app/content/reference \
    FAIRGROUND_SAVES_DIR=/app/saves \
    FAIRGROUND_SERVE_ASSETS=false \
    FAIRGROUND_API_ORIGIN=https://api.fgr.lab.petersmith.dev \
    FAIRGROUND_CORS_ORIGIN=https://fgr.lab.petersmith.dev

EXPOSE 8080

ENTRYPOINT ["java", "-XX:MaxRAMPercentage=75.0", "-XX:+UseSerialGC", "-jar", "/app/fairground-web.jar"]
