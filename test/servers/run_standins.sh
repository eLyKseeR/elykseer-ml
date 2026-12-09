#!/usr/bin/env bash
# Runs the conformance tests (../test_sinks.sh) against every sink for which a
# local stand-in can be started: FS, S3 and WebDAV (Python), IMAP (Python), SFTP
# (a user mode sshd), rclone (its local backend). A sink whose program is missing
# is skipped with a message.
#
# usage: run_standins.sh <bin directory> <sinkctl> [FS S3 WebDAV IMAP SFTP rclone]

set -u

HERE="$(cd "$(dirname "$0")" && pwd)"
BIN="$(cd "$1" && pwd)"
CTL="$(cd "$(dirname "$2")" && pwd)/$(basename "$2")"
shift 2
[ $# -gt 0 ] || set -- FS S3 WebDAV IMAP SFTP rclone
WORK="$(mktemp -d)"
PIDS=""
trap 'for p in ${PIDS}; do kill "$p" 2> /dev/null; done; rm -rf "${WORK}"' EXIT
cd "${WORK}" || exit 1
STATUS=0

conformance() {
  echo "sink conformance: $1"
  bash "${HERE}/../test_sinks.sh" "${BIN}" "${CTL}" "${WORK}/$1.json" || STATUS=1
}

pause() { perl -e 'select(undef,undef,undef,0.1)'; }

# starts a Python server and sets PORT to the one it prints
server() {
  local name=$1; shift
  python3 -I "$@" > "${name}.port" 2> "${name}.log" &
  PIDS="${PIDS} $!"
  for _ in $(seq 100); do [ -s "${name}.port" ] && break; pause; done
  PORT=$(cat "${name}.port")
}

have() {
  command -v "$1" > /dev/null 2>&1 || { echo "  skip  sink $2 (no $1)"; return 1; }
}

for sink in "$@"; do
  case "${sink}" in
    FS)
      mkdir fsroot
      echo '{ "type": "FS", "name": "sut", "credentials": { "user": "*" }, "access": { "basepath": "'"${WORK}"'/fsroot" } }' > FS.json
      conformance FS ;;
    S3)
      have python3 S3 || continue
      mkdir s3root; server s3 "${HERE}/s3.py" s3root
      echo '{ "type": "S3", "name": "sut", "credentials": { "access-key": "x", "secret-key": "y" }, "access": { "bucket": "b", "prefix": "lxr", "host": "127.0.0.1", "port": "'"${PORT}"'", "protocol": "http" } }' > S3.json
      conformance S3 ;;
    WebDAV)
      have python3 WebDAV || continue
      mkdir davroot; server dav "${HERE}/webdav.py" davroot
      echo '{ "type": "WebDAV", "name": "sut", "credentials": { "user": "lxr", "password": "s3cr3t" }, "access": { "protocol": "http", "host": "127.0.0.1", "port": "'"${PORT}"'", "basepath": "/store/lxr" } }' > WebDAV.json
      conformance WebDAV ;;
    IMAP)
      have python3 IMAP || continue
      server imap "${HERE}/imap.py"
      echo '{ "type": "IMAP", "name": "sut", "credentials": { "user": "lxr", "password": "s3cr3t" }, "access": { "protocol": "imap", "host": "127.0.0.1", "port": "'"${PORT}"'" } }' > IMAP.json
      conformance IMAP ;;
    SFTP)
      SSHD=$(command -v sshd || echo /usr/sbin/sshd)
      have "${SSHD}" SFTP || continue
      have python3 SFTP || continue
      mkdir sshd sftproot
      ssh-keygen -q -t ed25519 -N '' -f sshd/hostkey
      ssh-keygen -q -t ed25519 -N '' -f sshd/userkey
      cp sshd/userkey.pub sshd/authorized_keys
      PORT=$(python3 -I -c 'import socket; s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])')
      printf '%s\n' "Port ${PORT}" "ListenAddress 127.0.0.1" "HostKey ${WORK}/sshd/hostkey" \
        "AuthorizedKeysFile ${WORK}/sshd/authorized_keys" "PidFile ${WORK}/sshd/pid" "StrictModes no" "UsePAM no" \
        "PasswordAuthentication no" "KbdInteractiveAuthentication no" "Subsystem sftp internal-sftp" > sshd/config
      "${SSHD}" -D -f "${WORK}/sshd/config" -E "${WORK}/sshd/log" &
      PIDS="${PIDS} $!"
      for _ in $(seq 50); do grep -q "Server listening" sshd/log 2> /dev/null && break; pause; done
      if ! grep -q "Server listening" sshd/log 2> /dev/null; then
        echo "  skip  sink SFTP (sshd does not start: $(tail -n1 sshd/log 2> /dev/null))"; continue
      fi
      echo "[127.0.0.1]:${PORT} $(cut -d' ' -f1,2 sshd/hostkey.pub)" > sshd/known_hosts
      echo '{ "type": "SFTP", "name": "sut", "credentials": { "user": "'"$(id -un)"'", "identity-file": "'"${WORK}"'/sshd/userkey" }, "access": { "host": "127.0.0.1", "port": "'"${PORT}"'", "basepath": "'"${WORK}"'/sftproot", "known-hosts": "'"${WORK}"'/sshd/known_hosts" } }' > SFTP.json
      conformance SFTP
      # a host key that is not the known one is refused
      echo "[127.0.0.1]:${PORT} $(cut -d' ' -f1,2 sshd/userkey.pub)" > sshd/known_hosts
      echo '{ "sinks": [ '"$(cat SFTP.json)"' ] }' > wrong.json
      if echo '{"sink":"sut","key":"00/00/'"$(printf '%064d' 0)"'.lxr","mode":"exists"}' \
           | "${BIN}/lxr_probe.exe" -c wrong.json 2> /dev/null | grep -q '"result":"unreachable","code":-60'; then
        echo "  ok    sftp: an unknown host key is refused"
      else
        echo "  FAIL  sftp: an unknown host key is refused"; STATUS=1
      fi ;;
    rclone)
      have rclone rclone || continue
      mkdir rcroot; : > rclone.conf
      echo '{ "type": "rclone", "name": "sut", "access": { "remote": ":local", "path": "'"${WORK}"'/rcroot", "config": "'"${WORK}"'/rclone.conf" } }' > rclone.json
      conformance rclone ;;
    *) echo "unknown sink '${sink}'"; STATUS=1 ;;
  esac
done
exit ${STATUS}
