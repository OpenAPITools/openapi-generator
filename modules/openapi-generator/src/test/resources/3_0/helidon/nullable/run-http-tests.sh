#!/usr/bin/env bash
# From the repository root, run with 3.2.7 (JDK 17) or 4.0.11 (JDK 21).
# Requires a packaged CLI and the generated projects' Maven dependencies in the local repository.
set -euo pipefail
version=${1:?Specify the Helidon version}
fixture=$(dirname "$0")
output=$(mktemp -d)
trap 'rm -rf "$output"' EXIT
for library in mp se; do
    project="$output/$library"
    java -jar modules/openapi-generator-cli/target/openapi-generator-cli.jar generate \
        -g java-helidon-client --library "$library" -i "$fixture/client.yaml" -o "$project" \
        --additional-properties "helidonVersion=$version" --global-property apiTests=false,modelTests=false
    mkdir -p "$project/src/test/java"
    cp "$fixture/NullableHttpTest.java" "$fixture/$library/ClientTest.java" "$project/src/test/java/"
    mvn -o -f "$project/pom.xml" test
done
