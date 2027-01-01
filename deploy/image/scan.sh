#!/bin/sh
# Looks for known vulnerabilities in an image, and fails when a serious one has a fix. Needs Docker.
#
#   deploy/image/scan.sh <image>
#
# To accept one, write it in deploy/image/trivyignore.yaml with the reason (`statement`), who decided it, and the date
# from which it is reported again (`expired_at`).
set -eu
image=$1
here=$(cd "$(dirname "$0")" && pwd)

# "$@" holds the options for the accepted vulnerabilities, if there are any
if [ -f "$here/trivyignore.yaml" ]; then
  set -- -v "$here/trivyignore.yaml:/trivyignore.yaml:ro"
  ignored="--ignorefile /trivyignore.yaml"
else
  set --
  ignored=
fi

docker run --rm -v /var/run/docker.sock:/var/run/docker.sock "$@" \
  aquasec/trivy:0.77.0@sha256:6c905f47039ccead7e05e9c452b9a880e02d5a410d7eb6b70fa71fd9f7f54a36 \
  image --scanners vuln --severity HIGH,CRITICAL --ignore-unfixed --exit-code 1 $ignored "$image"
