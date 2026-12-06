#!/usr/bin/env bash
# Conformance tests (test/test_sinks.sh) of the sinks against the real servers of
# docker/sinks/compose.yaml. They are started, and stopped at the end unless KEEP=1.
# With EXTERNAL=1 they are already running on 127.0.0.1 (CI, from inside a container
# that has no docker). Needs docker compose, curl, ssh-keyscan, and for the rclone
# sink rclone.
#
# usage: docker/sinks/run.sh [bin directory] (default: _build/default/bin, built before)
# The sinks are also reached by sinkctl.exe in the directory of the test programs.

set -u

HERE="$(cd "$(dirname "$0")" && pwd)"
ROOT="$(cd "${HERE}/../.." && pwd)"
BIN="$(cd "${1:-${ROOT}/_build/default/bin}" && pwd)"
CTL="${BIN}/../test/sinkctl.exe"
COMPOSE="docker compose -f ${HERE}/compose.yaml"
WORK="$(mktemp -d)"
trap '[ "${KEEP:-0}" = 1 ] || [ "${EXTERNAL:-0}" = 1 ] || ${COMPOSE} down -v > /dev/null 2>&1; rm -rf "${WORK}"' EXIT
STATUS=0

[ "${EXTERNAL:-0}" = 1 ] || ${COMPOSE} up -d --wait --wait-timeout 120 webdav sftp imap s3 || exit 1

# the S3 gateway has no health check: create the bucket when it answers
for _ in $(seq 60); do
  curl -s -o /dev/null --aws-sigv4 "aws:amz:us-east-1:s3" --user lxrkey:lxrsecret -X PUT http://127.0.0.1:37070/lxr \
    && break
  sleep 1
done

ssh-keyscan -p 32222 127.0.0.1 2> /dev/null | sed 's/^127.0.0.1/[127.0.0.1]:32222/' > "${WORK}/known_hosts"
[ -s "${WORK}/known_hosts" ] || { echo "no host key from the SFTP server"; exit 1; }

entry() {
  echo "$2" > "${WORK}/$1.json"
  echo "container sink conformance: $1"
  bash "${ROOT}/test/test_sinks.sh" "${BIN}" "${CTL}" "${WORK}/$1.json" || STATUS=1
}

S3='"access": { "bucket": "lxr", "prefix": "lxr", "host": "127.0.0.1", "port": "37070", "protocol": "http" }'
entry S3 '{ "type": "S3", "name": "sut", "credentials": { "access-key": "lxrkey", "secret-key": "lxrsecret" }, '"${S3}"' }'
entry WebDAV '{ "type": "WebDAV", "name": "sut", "credentials": { "user": "lxr", "password": "s3cr3t" }, "access": { "protocol": "http", "host": "127.0.0.1", "port": "38080", "basepath": "/store/lxr" } }'
entry SFTP '{ "type": "SFTP", "name": "sut", "credentials": { "user": "lxr", "password": "s3cr3t" }, "access": { "host": "127.0.0.1", "port": "32222", "basepath": "/store/lxr", "known-hosts": "'"${WORK}"'/known_hosts" } }'
entry IMAP '{ "type": "IMAP", "name": "sut", "credentials": { "user": "lxr", "password": "s3cr3t" }, "access": { "protocol": "imap", "host": "127.0.0.1", "port": "31143", "prefix": "lxr" } }'
if command -v rclone > /dev/null; then
  printf '%s\n' "[gateway]" "type = s3" "provider = Other" "access_key_id = lxrkey" "secret_access_key = lxrsecret" \
    "endpoint = http://127.0.0.1:37070" "region = us-east-1" "no_check_bucket = true" > "${WORK}/rclone.conf"
  entry rclone '{ "type": "rclone", "name": "sut", "access": { "remote": "gateway", "path": "lxr/rclone", "config": "'"${WORK}"'/rclone.conf" } }'
else
  echo "skip  rclone sink (no rclone)"
fi
exit ${STATUS}
