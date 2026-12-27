# syntax=docker/dockerfile:1
ARG GO_VERSION=1.26
ARG JAVA_VERSION=21
ARG NODE_VERSION=22

# Cross-compile the engine on the builder's native architecture.
FROM golang:${GO_VERSION}-bookworm AS go-sdk
FROM --platform=$BUILDPLATFORM golang:${GO_VERSION}-bookworm AS build
ARG TARGETOS
ARG TARGETARCH
WORKDIR /src
COPY go/go.mod go/go.sum ./
RUN --mount=type=cache,target=/go/pkg/mod go mod download
COPY go/ .
RUN --mount=type=cache,target=/go/pkg/mod \
    --mount=type=cache,target=/root/.cache/go-build \
    CGO_ENABLED=0 GOOS=$TARGETOS GOARCH=$TARGETARCH \
    go build -trimpath -o /out/inga ./cmd/inga

FROM ubuntu:noble AS core
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates git \
    && rm -rf /var/lib/apt/lists/*
COPY --from=go-sdk /usr/local/go /usr/local/go
COPY --from=build /out/inga /usr/local/bin/inga
COPY LICENSE /opt/inga/LICENSE
ENV INGA_HOME=/opt/inga
ENV PATH=/usr/local/go/bin:$PATH
WORKDIR /work
ENTRYPOINT ["inga"]

FROM node:${NODE_VERSION}-bookworm-slim AS node
ARG TYPESCRIPT_VERSION=4.9.5
ARG TSPARSER_VERSION=0.1.1
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates git \
    && rm -rf /var/lib/apt/lists/*
RUN npm install --global --no-audit --no-fund \
        "typescript@${TYPESCRIPT_VERSION}" "@seachicken/tsparser@${TSPARSER_VERSION}" \
    && npm cache clean --force
COPY --from=go-sdk /usr/local/go /usr/local/go
COPY --from=build /out/inga /usr/local/bin/inga
COPY LICENSE /opt/inga/LICENSE
ENV INGA_HOME=/opt/inga
ENV PATH=/usr/local/go/bin:$PATH
WORKDIR /work
ENTRYPOINT ["inga"]

# Build-tool distributions are architecture-independent and shared by all JDK images.
FROM --platform=$BUILDPLATFORM ubuntu:noble AS jvm-tools
ARG GRADLE_VERSION=8.14.9
ARG GRADLE_SHA256=a74b0d619ee5e00f660528209c00d653b176ff2bdd98f449573c5817c74cb8ff
ARG MAVEN_VERSION=3.9.16
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates curl unzip \
    && rm -rf /var/lib/apt/lists/*
RUN curl --fail --location --retry 3 -o /tmp/gradle.zip \
        "https://services.gradle.org/distributions/gradle-${GRADLE_VERSION}-bin.zip" \
    && echo "${GRADLE_SHA256}  /tmp/gradle.zip" | sha256sum --check \
    && unzip -q /tmp/gradle.zip -d /opt \
    && mv "/opt/gradle-${GRADLE_VERSION}" /opt/gradle \
    && rm /tmp/gradle.zip
RUN curl --fail --location --retry 3 -o /tmp/maven.tar.gz \
        "https://archive.apache.org/dist/maven/maven-3/${MAVEN_VERSION}/binaries/apache-maven-${MAVEN_VERSION}-bin.tar.gz" \
    && curl --fail --location --retry 3 -o /tmp/maven.sha512 \
        "https://archive.apache.org/dist/maven/maven-3/${MAVEN_VERSION}/binaries/apache-maven-${MAVEN_VERSION}-bin.tar.gz.sha512" \
    && echo "$(cat /tmp/maven.sha512 | awk '{print $1}')  /tmp/maven.tar.gz" | sha512sum --check \
    && mkdir -p /opt/maven \
    && tar -xzf /tmp/maven.tar.gz --strip-components=1 -C /opt/maven \
    && rm /tmp/maven.tar.gz /tmp/maven.sha512

FROM eclipse-temurin:${JAVA_VERSION}-jdk-noble AS java
ARG JAVA_VERSION
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates curl git unzip \
    && rm -rf /var/lib/apt/lists/*
COPY --from=go-sdk /usr/local/go /usr/local/go
COPY --from=build /out/inga /usr/local/bin/inga
COPY --from=jvm-tools /opt/gradle /opt/gradle
COPY --from=jvm-tools /opt/maven /opt/maven
COPY libs/javaparser-${JAVA_VERSION}.jar libs/ktparser.jar libs/jvm-dependency-loader.jar libs/spring-property-loader.jar /opt/inga/libs/
COPY LICENSE /opt/inga/LICENSE
ENV INGA_HOME=/opt/inga
ENV GRADLE_HOME=/opt/gradle
ENV MAVEN_HOME=/opt/maven
ENV PATH=/opt/gradle/bin:/opt/maven/bin:/usr/local/go/bin:$PATH
WORKDIR /work
ENTRYPOINT ["inga"]
