#!/usr/bin/env bash
# Conformance tests of one sink (doc/11_Sinks_and_Sources.md §11): put/get
# roundtrip, second put, missing object, size, range, damaged copies, no partial
# object after a killed transfer. The sink is changed behind the back of the tools
# with test/sinkctl.ml. It must be empty or hold only chunks of earlier runs.
#
# usage: test_sinks.sh <bin directory> <sinkctl> <sink entry (JSON file)>
# The name of the sink in the entry must be "sut".

set -u

BIN="$(cd "$1" && pwd)"
CTL="$(cd "$(dirname "$2")" && pwd)/$(basename "$2")"
ENTRY="$(cat "$3")"
HERE="$(cd "$(dirname "$0")" && pwd)"
WORK="$(mktemp -d)"
# the keys of the meta data: those of the caller, or of our own
. "${HERE}/keys.sh" || exit 1
OWNKEYS=
if [ -z "${LXR_SIGNER:-}" ]; then lxr_keys_setup; OWNKEYS=1; fi
trap '[ -n "${OWNKEYS}" ] && lxr_keys_cleanup; rm -rf "${WORK}"' EXIT
cd "${WORK}" || exit 1

MYID=conformance
NFAIL=0

expect() {
  local want=$1 desc=$2; shift 2
  "$@" > out.log 2>&1
  local got=$?
  if [ "$got" -eq "$want" ]; then
    echo "  ok    ${desc}"
  else
    echo "  FAIL  ${desc}: exit code ${got}, expected ${want}"
    sed 's/^/        | /' out.log
    NFAIL=$((NFAIL + 1))
  fi
}

check() {
  local desc=$1; shift
  if "$@"; then echo "  ok    ${desc}"
  else echo "  FAIL  ${desc}"; sed 's/^/        | /' out.log; NFAIL=$((NFAIL + 1)); fi
}

echo "{ \"sinks\": [ ${ENTRY} ] }" > sinks.json
chmod 600 sinks.json
head -c 100000 /dev/urandom > a.bin
lxr_keyring_init "${BIN}" db "${MYID}"
"${BIN}/lxr_backup.exe" -x chunks -d db -n 16 -i "${MYID}" a.bin > out.log 2>&1 || { cat out.log; exit 1; }
AID=$("${BIN}/lxr_relfiles.exe" -d db -i "${MYID}" a.bin | sed -n 2p | cut -d, -f6 | tr -d '"')
cp -R db db0     # the keys, but no record of a distribution
KEYS=$(cd chunks && find . -name '*.lxr' | sed 's|^./||' | sort)
K1=$(echo "${KEYS}" | sed -n 1p); K2=$(echo "${KEYS}" | sed -n 2p); K3=$(echo "${KEYS}" | sed -n 3p)

# SINK_INSECURE=1: the server is plain http/imap on a name that is not local (CI network)
INSECURE=""; [ "${SINK_INSECURE:-0}" = 1 ] && INSECURE="--insecure"
distribute() { "${BIN}/lxr_distribute.exe" -a "${AID}" -i "${MYID}" -D db -c sinks.json ${INSECURE} "$@"; }
audit() { "${BIN}/lxr_audit.exe" -d db -m metrics -c sinks.json -i "${MYID}" -a "${AID}" ${INSECURE} "$@"; }
ctl() { "${CTL}" sinks.json sut "$@"; }
probe() { "${BIN}/lxr_probe.exe" -c sinks.json ${INSECURE}; }
request() { echo '{"sink":"sut","key":"'"$1"'","mode":"'"$2"'","sha3":"'"${3:-0}"'","segment":3}'; }
fetched_equal() {
  local k
  for k in ${KEYS}; do cmp -s "chunks/${k}" "$1/${k}" || return 1; done
}

expect 0 "put of 16 chunks" distribute -d PUT -x chunks 16
expect 0 "a second put" distribute -d PUT -x chunks 16
expect 0 "every copy is healthy, read in full" audit --full 1
check "16 copies" grep -q "16 of 16 copies healthy" out.log
expect 0 "every copy is healthy, one segment of each" audit --full 0 --sample 1
expect 0 "get" distribute -d GET -x got
check "the chunks are identical" fetched_equal got
expect 1 "a range that differs from its hash" probe <<< "$(request "${K1}" range)"
check "is read and found corrupt" grep -q '"result":"corrupt".*"bytes":16384' out.log

expect 0 "removing an object" ctl remove "${K1}"
expect 0 "removing it again" ctl remove "${K1}"
expect 1 "a missing object" probe <<< "$(request "${K1}" exists)"
check "is reported" grep -q '"result":"missing"' out.log
head -c 1000 /dev/urandom > short.bin
head -c 262144 /dev/urandom > other.bin
expect 0 "truncating an object" ctl upload "${K2}" short.bin
expect 0 "damaging an object" ctl upload "${K3}" other.bin
# without a record the tags next to the chunks find the damaged copy
nodb() { "${BIN}/lxr_distribute.exe" -a "${AID}" -i "${MYID}" -n 16 -c sinks.json ${INSECURE} -d GET "$@" 16; }
expect 1 "get without a record" nodb -x bare
check "the damaged copy is found by its tag" grep -q "differs from the recorded hash or its tag: ${K3}" out.log
check "it does not reach its place" test ! -e "bare/${K3}"
check "the others are fetched" test "$(find bare -name '*.lxr' | wc -l | tr -d ' ')" -eq 13
check "no temporary files are left" test -z "$(find bare -name '*.part')"
expect 0 "removing its tags" ctl remove "${K3}.tag"
expect 1 "get without a record and tags" nodb -x bare2
check "a chunk without tags is taken as it is" cmp -s other.bin "bare2/${K3}"
expect 0 "put writes the tags again" distribute -d PUT -x chunks 16
expect 0 "damaging the object again" ctl upload "${K3}" other.bin
expect 0 "truncating the other again" ctl upload "${K2}" short.bin
expect 0 "and removing the first" ctl remove "${K1}"
expect 1 "audit of damaged copies" audit --sample 0 --full 1
check "a missing copy" grep -q "sut ${K1}: missing" out.log
check "a truncated copy" grep -q "sut ${K2}: wrong-size" out.log
check "a corrupt copy" grep -q "sut ${K3}: corrupt" out.log
check "the others are healthy" grep -q "13 of 16 copies healthy" out.log
expect 1 "get with damaged copies fails" distribute -d GET -x got2
check "none of them reaches its place" test ! -e "got2/${K1}" -a ! -e "got2/${K2}" -a ! -e "got2/${K3}"
check "the others are fetched" test "$(find got2 -name '*.lxr' | wc -l | tr -d ' ')" -eq 13

# a record from discovery has no hashes: the audit checks against the tags
expect 1 "get that discovers the copies" distribute -D db0 -d GET -x got3
audit0() { "${BIN}/lxr_audit.exe" -d db0 -m metrics0 -c sinks.json -i "${MYID}" -a "${AID}" ${INSECURE} "$@"; }
expect 1 "audit of a record without hashes" audit0 --full 1
check "finds the corrupt copy by its tag" grep -q "sut ${K3}: corrupt" out.log
check "the others are healthy" grep -q "13 of 14 copies healthy" out.log
expect 1 "and by one segment" audit0 --full 0 --sample 1
check "the corrupt copy stays so" grep -q "sut ${K3}: corrupt" out.log

# repair needs a healthy copy elsewhere: a second sink, a local directory
mkdir second
sed 's|^{ "sinks": \[|{ "sinks": [ { "type": "FS", "name": "second", "credentials": { "user": "*" }, "access": { "basepath": "'"${WORK}"'/second" } },|' sinks.json > both.json
chmod 600 both.json
expect 1 "repair without a healthy copy fails" audit -c both.json --full 1 --repair
check "and says why" grep -q "sut ${K3}: corrupt, not repaired: no healthy copy" out.log
expect 0 "copies on a second sink" distribute -c both.json -d PUT -x chunks 16 0
expect 0 "repair" audit -c both.json --full 1 --repair
check "the missing copy" grep -q "sut ${K1}: missing, repaired" out.log
check "the truncated copy" grep -q "sut ${K2}: wrong-size, repaired" out.log
check "the corrupt copy" grep -q "sut ${K3}: corrupt, repaired" out.log
check "all are healthy" grep -q "32 of 32 copies healthy" out.log
expect 0 "and stay healthy" audit -c both.json --full 1

# a transfer that is killed leaves a whole object or none
for k in ${KEYS}; do ctl remove "${k}" > out.log 2>&1 || break; done
# back to one sink: the record keeps the second one, which is not asked below
for delay in 0.05 0.2 0.5; do
  set -m      # its own process group: a program it runs (rclone) is killed with it
  distribute -d PUT -x chunks 16 > kill.log 2>&1 &
  PID=$!
  set +m
  perl -e "select(undef,undef,undef,${delay})"
  kill -9 -- "-${PID}" 2> /dev/null; wait "${PID}" 2> /dev/null
  for k in ${KEYS}; do request "${k}" exists; done | probe > out.log 2> err.log
  check "killed after ${delay}s: no partial object" test "$(grep -cE '"result":"(ok|missing)"' out.log)" -eq 16
done
expect 0 "put completes what is left" distribute -d PUT -x chunks 16
expect 0 "and all copies are healthy again" audit -c both.json --sample 0 --full 1

if [ "${NFAIL}" -gt 0 ]; then
  echo "${NFAIL} conformance test(s) failed"
  exit 1
fi
