#!/bin/sh
# Tests the alerts with promtool, which comes from the image of Prometheus. Needs Docker.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

# promtool wants the rules without the Kubernetes object around them
sed '1,/^spec:$/d;s/^  //' "$here/../prometheusrule.yaml" > "$work/rules.yaml"
cp "$here"/*.yaml "$work/"
# The image runs as another user
chmod -R a+rX "$work"

docker run --rm --network none -v "$work:/rules:ro" -w /rules --entrypoint promtool \
  prom/prometheus:v3.17.0@sha256:a6f2ddb4d32d78318cb4b13444db5bc15121785be19b74599ae1067a9a20761c \
  test rules $(cd "$here" && ls ./*.yaml)
