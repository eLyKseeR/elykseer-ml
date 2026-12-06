#!/usr/bin/env bash
# Conformance tests (test/test_sinks.sh) of the sinks against the real servers of
# docker/sinks/compose.yaml. They are started, and stopped at the end unless KEEP=1.
# With EXTERNAL=1 they are already running (CI, from inside a container that has no
# docker), on 127.0.0.1; with SINK_NET=1 on the network of the compose project, under
# the names of the services and their own ports. Needs docker compose, curl, ssh-keyscan, and for the rclone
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

if [ "${SINK_NET:-0}" = 1 ]; then
  export SINK_INSECURE=1  # plain http and imap to names that are not local
  DAV_HOST=webdav DAV_PORT=80 SFTP_HOST=sftp SFTP_PORT=22 IMAP_HOST=imap IMAP_PORT=31143 S3_HOST=s3 S3_PORT=7070
else
  DAV_HOST=127.0.0.1 DAV_PORT=38080 SFTP_HOST=127.0.0.1 SFTP_PORT=32222 IMAP_HOST=127.0.0.1 IMAP_PORT=31143 S3_HOST=127.0.0.1 S3_PORT=37070
fi

[ "${EXTERNAL:-0}" = 1 ] || ${COMPOSE} up -d --wait --wait-timeout 120 webdav sftp imap s3 || exit 1

# the S3 gateway has no health check: create the bucket when it answers
for _ in $(seq 60); do
  curl -s -o /dev/null --aws-sigv4 "aws:amz:us-east-1:s3" --user lxrkey:lxrsecret -X PUT http://${S3_HOST}:${S3_PORT}/lxr \
    && break
  sleep 1
done

# libcurl looks up a port other than 22 as [host]:port
ssh-keyscan -p "${SFTP_PORT}" "${SFTP_HOST}" 2> /dev/null | { [ "${SFTP_PORT}" = 22 ] && cat || sed "s/^${SFTP_HOST}/[${SFTP_HOST}]:${SFTP_PORT}/"; } > "${WORK}/known_hosts"
[ -s "${WORK}/known_hosts" ] || { echo "no host key from the SFTP server"; exit 1; }

entry() {
  echo "$2" > "${WORK}/$1.json"
  echo "container sink conformance: $1"
  bash "${ROOT}/test/test_sinks.sh" "${BIN}" "${CTL}" "${WORK}/$1.json" || STATUS=1
}

S3='"access": { "bucket": "lxr", "prefix": "lxr", "host": "'"${S3_HOST}"'", "port": "'"${S3_PORT}"'", "protocol": "http" }'
entry S3 '{ "type": "S3", "name": "sut", "credentials": { "access-key": "lxrkey", "secret-key": "lxrsecret" }, '"${S3}"' }'
entry WebDAV '{ "type": "WebDAV", "name": "sut", "credentials": { "user": "lxr", "password": "s3cr3t" }, "access": { "protocol": "http", "host": "'"${DAV_HOST}"'", "port": "'"${DAV_PORT}"'", "basepath": "/store/lxr" } }'
entry SFTP '{ "type": "SFTP", "name": "sut", "credentials": { "user": "lxr", "password": "s3cr3t" }, "access": { "host": "'"${SFTP_HOST}"'", "port": "'"${SFTP_PORT}"'", "basepath": "/store/lxr", "known-hosts": "'"${WORK}"'/known_hosts" } }'
entry IMAP '{ "type": "IMAP", "name": "sut", "credentials": { "user": "lxr", "password": "s3cr3t" }, "access": { "protocol": "imap", "host": "'"${IMAP_HOST}"'", "port": "'"${IMAP_PORT}"'", "prefix": "lxr" } }'
if command -v rclone > /dev/null; then
  printf '%s\n' "[gateway]" "type = s3" "provider = Other" "access_key_id = lxrkey" "secret_access_key = lxrsecret" \
    "endpoint = http://${S3_HOST}:${S3_PORT}" "region = us-east-1" "no_check_bucket = true" > "${WORK}/rclone.conf"
  entry rclone '{ "type": "rclone", "name": "sut", "access": { "remote": "gateway", "path": "lxr/rclone", "config": "'"${WORK}"'/rclone.conf" } }'
else
  echo "skip  rclone sink (no rclone)"
fi
exit ${STATUS}
