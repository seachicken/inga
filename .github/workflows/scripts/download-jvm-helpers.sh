#!/usr/bin/env bash
set -euo pipefail

# Keep the parser versions used in Go CI and release archives identical.
JAVAPARSER_VERSION=0.7.7
KTPARSER_VERSION=0.1.8
JVM_DEPENDENCY_LOADER_VERSION=0.9.1
SPRING_PROPERTY_LOADER_VERSION=0.3.2

if [[ $# -eq 0 ]]; then
  set -- 8 11 17 21
fi

mkdir -p libs
for java_version in "$@"; do
  curl --fail --location --retry 3 \
    "https://github.com/seachicken/javaparser/releases/download/v${JAVAPARSER_VERSION}/javaparser-${java_version}-${JAVAPARSER_VERSION}.jar" \
    -o "libs/javaparser-${java_version}.jar"
done

curl --fail --location --retry 3 \
  "https://github.com/seachicken/ktparser/releases/download/v${KTPARSER_VERSION}/ktparser-${KTPARSER_VERSION}.jar" \
  -o libs/ktparser.jar
curl --fail --location --retry 3 \
  "https://github.com/seachicken/jvm-dependency-loader/releases/download/v${JVM_DEPENDENCY_LOADER_VERSION}/jvm-dependency-loader-${JVM_DEPENDENCY_LOADER_VERSION}.jar" \
  -o libs/jvm-dependency-loader.jar
curl --fail --location --retry 3 \
  "https://github.com/seachicken/spring-property-loader/releases/download/v${SPRING_PROPERTY_LOADER_VERSION}/spring-property-loader-${SPRING_PROPERTY_LOADER_VERSION}.jar" \
  -o libs/spring-property-loader.jar
