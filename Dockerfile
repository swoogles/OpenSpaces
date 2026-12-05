# syntax=docker/dockerfile:1
# Production image for StickyIcky (OpenSpaces). Built by `fly deploy`, or locally with
#   docker build --build-arg GIT_SHA=$(git rev-parse HEAD) -t sticky-icky .

# ---- Build: compile the Scala.js client + service worker and stage the server ----
FROM eclipse-temurin:21-jdk AS builder
ARG SBT_VERSION=1.11.7
RUN apt-get update && apt-get install -y --no-install-recommends curl ca-certificates \
 && curl -fsSL "https://github.com/sbt/sbt/releases/download/v${SBT_VERSION}/sbt-${SBT_VERSION}.tgz" \
    | tar xz -C /usr/local \
 && ln -s /usr/local/sbt/bin/sbt /usr/local/bin/sbt \
 && rm -rf /var/lib/apt/lists/*
WORKDIR /app
ENV SBT_OPTS="-Xmx3g -Xss4m"

# Resolve dependencies in their own layer so source-only changes rebuild faster
COPY build.sbt ./
COPY project/build.properties project/plugins.sbt project/*.scala project/
# Cache mounts survive between builds on the same builder (Fly's remote builder keeps them):
# downloaded jars, sbt's compiler bridges, and every module's target/ for incremental compiles.
RUN --mount=type=cache,target=/root/.cache/coursier \
    --mount=type=cache,target=/root/.sbt \
    --mount=type=cache,target=/root/.ivy2 \
    sbt -batch update

COPY . .
# `stage` also builds the optimized client and service worker (see build.sbt)
RUN --mount=type=cache,target=/root/.cache/coursier \
    --mount=type=cache,target=/root/.sbt \
    --mount=type=cache,target=/root/.ivy2 \
    --mount=type=cache,target=/app/target \
    --mount=type=cache,target=/app/project/target \
    --mount=type=cache,target=/app/project/project \
    --mount=type=cache,target=/app/shared_code/js/target \
    --mount=type=cache,target=/app/shared_code/jvm/target \
    --mount=type=cache,target=/app/client/target \
    --mount=type=cache,target=/app/agentview/target \
    --mount=type=cache,target=/app/serviceworker/target \
    --mount=type=cache,target=/app/server/target \
    sbt -batch stage && cp -r server/target/universal/stage /stage

# ---- Runtime ----
FROM eclipse-temurin:21-jre
WORKDIR /app
COPY --from=builder /stage /app

ARG GIT_SHA=dev
ENV GIT_SHA=${GIT_SHA} \
    PORT=8080 \
    JAVA_OPTS="-XX:MaxRAMPercentage=60 -XX:+UseSerialGC -XX:+ExitOnOutOfMemoryError"
EXPOSE 8080
CMD ["/app/bin/server"]
