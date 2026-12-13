#!/usr/bin/env bash
# Command line tests of the lxr_* tools: exit codes on success and on
# failure, and that a failed restore leaves no partial file behind.
# Run by `dune test` (see test/dune), or directly:
#   bash test/test_cli.sh _build/default/bin

set -u

REALBIN="$(cd "${1:-_build/default/bin}" && pwd)"
HERE="$(cd "$(dirname "$0")" && pwd)"
SINKCTL="${REALBIN}/../test/sinkctl.exe"
DBTOOL="${REALBIN}/../test/dbtool.exe"
WORK="$(mktemp -d)"
. "${HERE}/keys.sh" || exit 1
lxr_keys_setup
trap '[ -n "${SRV:-}" ] && kill "${SRV}"; lxr_keys_cleanup; rm -rf "${WORK}"' EXIT
cd "${WORK}"

# The tools refuse a database that has no keyring for the identity. So that the tests
# need not make one for every database, a backup (the only tool that makes a database)
# first gets a keyring of the writer. lxr_keyring is tested with the real tools.
BIN="${WORK}/shim"
mkdir "${BIN}"
for f in "${REALBIN}"/*.exe; do ln -s "$f" "${BIN}/$(basename "$f")"; done
rm "${BIN}/lxr_backup.exe"
cat > "${BIN}/lxr_backup.exe" <<SHIM
#!/usr/bin/env bash
db= id=1234567890 prev= dry=
for a in "\$@"; do
  case \$prev in -d) db=\$a ;; -i) id=\$a ;; esac
  [ "\$a" = -y ] && dry=1
  prev=\$a
done
if [ -n "\$db" ] && [ -z "\$dry" ]; then
  "${REALBIN}/lxr_keyring.exe" show -d "\$db" -i "\$id" > /dev/null 2>&1 \\
    || "${REALBIN}/lxr_keyring.exe" init -d "\$db" -i "\$id" --recipient "\${LXR_READER}" --recipient "\${LXR_RECOVERY}" > /dev/null 2>&1
fi
exec "${REALBIN}/lxr_backup.exe" "\$@"
SHIM
chmod +x "${BIN}/lxr_backup.exe"

MYID=clitest
NFAIL=0

# expect <exit code> <description> <command...>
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
  if "$@"; then echo "  ok    ${desc}"; else echo "  FAIL  ${desc}"; NFAIL=$((NFAIL + 1)); fi
}

backup()  { "${BIN}/lxr_backup.exe" -x chunks -d db -n 16 -i "${MYID}" "$@"; }
restore() { "${BIN}/lxr_restore.exe" -x chunks -d db -i "${MYID}" "$@"; }
aid_of()  { "${BIN}/lxr_relfiles.exe" -d db -i "${MYID}" "$1" | sed -n 2p | cut -d, -f6 | tr -d '"'; }
chunks_of() { find chunks -name '*.lxr' -newer "$1" | sort; }

head -c 300000 /dev/urandom > a.bin
head -c 70000 /dev/urandom > b.bin

echo "lxr_backup"
expect 2 "missing -x/-d is a usage error" "${BIN}/lxr_backup.exe" a.bin
expect 2 "-n below 16 is a usage error" "${BIN}/lxr_backup.exe" -x chunks -d db -n 8 -i "${MYID}" a.bin
expect 2 "-n above 256 is a usage error" "${BIN}/lxr_backup.exe" -x chunks -d db -n 300 -i "${MYID}" a.bin
expect 0 "backup of two files" backup a.bin b.bin
head -c 1000 /dev/urandom > v.bin
expect 0 "verbose backup" "${BIN}/lxr_backup.exe" -v -x chunks.v -d db.v -n 16 -i "${MYID}" v.bin
VAID=$("${BIN}/lxr_relfiles.exe" -d db.v -i "${MYID}" v.bin | sed -n 2p | cut -d, -f6 | tr -d '"')
check "traces show the start of an identifier" grep -q "encrypted assembly: [0-9a-f]\{8\}$" out.log
check "and not all of it" test -n "${VAID}" -a "$(grep -c "assembly:* ${VAID}" out.log)" -eq 0
expect 1 "backup of a missing file fails" backup missing.bin
touch stamp
head -c 50000 /dev/urandom > c.bin
expect 1 "backup with one missing file fails" backup c.bin missing.bin
mkdir -p o0 && expect 0 "the readable file was still backed up" restore -o o0 c.bin

echo "lxr_restore"
expect 2 "missing -x/-d is a usage error" "${BIN}/lxr_restore.exe" -o o0 a.bin
mkdir -p o1
expect 0 "restore of two files" restore -o o1 a.bin b.bin
check "restored files are identical" cmp -s a.bin o1/a.bin
check "restored files are identical" cmp -s b.bin o1/b.bin
mkdir -p o2
expect 1 "restore with a different identifier finds no meta data" \
  "${BIN}/lxr_restore.exe" -x chunks -d db -i other -o o2 a.bin
expect 1 "restore of an existing file fails" restore -o o1 a.bin
expect 1 "restore into a missing output directory fails" restore -o no.such.dir a.bin
expect 2 "restore from a missing database" "${BIN}/lxr_restore.exe" -x chunks -d nodb -i "${MYID}" -o o2 a.bin
check "no database is created" test ! -e nodb

# c.bin lives alone in the last assembly (written after "stamp")
CHUNKS_C=$(chunks_of stamp)
FIRST_C=$(echo "${CHUNKS_C}" | head -n1)
cp "${FIRST_C}" saved.lxr
printf '\x55' | dd of="${FIRST_C}" bs=1 seek=1000 conv=notrunc 2>/dev/null
mkdir -p o3
expect 1 "restore from a corrupted chunk fails" restore -o o3 c.bin
expect 1 "verify detects the corrupted chunk" restore --verify c.bin
check "no partial file after corrupted chunk" test ! -e o3/c.bin
rm -f "${FIRST_C}"
expect 1 "restore with a missing chunk fails" restore -o o3 c.bin
check "no partial file after missing chunk" test ! -e o3/c.bin
cp saved.lxr "${FIRST_C}"
expect 0 "restore after repairing the chunk" restore -o o3 c.bin
check "repaired restore is identical" cmp -s c.bin o3/c.bin
expect 0 "verify all files" restore --verify
grep -q "verified 3 of 3 files" <("${BIN}/lxr_restore.exe" -v --verify -x chunks -d db -i "${MYID}") ; check "verify covers all 3 files" test $? -eq 0

echo "meta data errors"
if [ "$(id -u)" -ne 0 ]; then
  cp -R db db.ro && chmod -R a-w db.ro
  head -c 1000 /dev/urandom > d.bin
  expect 1 "backup into a read-only database fails" "${BIN}/lxr_backup.exe" -x chunks -d db.ro -n 16 -i "${MYID}" d.bin
  chmod -R u+w db.ro
else
  echo "  skip  read-only database (running as root)"
fi

echo "incremental backup"
S="abcdefghjknpqrstuvwxyz0123456789"
for i in $(seq 1 2000); do echo "$S"; done > inc.small
cp inc.small inc.large
for i in $(seq 1 4000); do printf '%s' "$S"; done >> inc.large
nblocks() { "${BIN}/lxr_relfiles.exe" -d db -i "${MYID}" inc.bin | tail -n +2 | wc -l | tr -d ' '; }
inc_roundtrip() {
  local desc=$1 orig=$2
  rm -rf oi && mkdir oi
  expect 0 "${desc}: restore" restore -o oi inc.bin
  check "${desc}: restored file is identical" cmp -s "${orig}" oi/inc.bin
}
cp inc.small inc.bin
expect 0 "backup small file" backup inc.bin
N1=$(nblocks)
inc_roundtrip "small" inc.small
cp inc.large inc.bin
expect 0 "backup grown file" backup inc.bin
N2=$(nblocks)
check "grown file has more blocks (${N1} -> ${N2})" test "${N2}" -gt "${N1}"
inc_roundtrip "grown" inc.large
NCHUNKS_BEFORE=$(find chunks -name '*.lxr' | wc -l)
expect 0 "backup unchanged file" backup inc.bin
check "unchanged file writes no new chunks" test "$(find chunks -name '*.lxr' | wc -l)" -eq "${NCHUNKS_BEFORE}"
cp inc.small inc.bin
expect 0 "backup shrunk file" backup inc.bin
check "shrunk file has the original number of blocks" test "$(nblocks)" -eq "${N1}"
inc_roundtrip "shrunk" inc.small

echo "lxr_distribute"
AID=$(aid_of c.bin)
mkdir -p sink1 sink2
cat > sinks.json <<EOF
{ "sinks": [
  { "type": "FS", "name": "s1", "credentials": { "user": "*" }, "access": { "basepath": "${WORK}/sink1" } },
  { "type": "FS", "name": "s2", "credentials": { "user": "*" }, "access": { "basepath": "${WORK}/sink2" } } ] }
EOF
distribute() { "${BIN}/lxr_distribute.exe" -a "${AID}" -n 16 -i "${MYID}" "$@"; }
expect 2 "missing -a/-x/-c is a usage error" "${BIN}/lxr_distribute.exe" 8 8
expect 2 "without -D, -n is required" "${BIN}/lxr_distribute.exe" -a "${AID}" -i "${MYID}" -d PUT -x chunks -c sinks.json 8 8
check "it says so" grep -q "missing -n" out.log
expect 0 "PUT to two filesystem sinks" distribute -d PUT -x chunks -c sinks.json 8 8
check "all 16 chunks distributed" test "$(find sink1 sink2 -name '*.lxr' | wc -l | tr -d ' ')" -eq 16
expect 0 "PUT again skips existing chunks" distribute -d PUT -x chunks -c sinks.json 8 8
expect 0 "GET into an empty chunk directory" distribute -d GET -x chunks2 -c sinks.json 8 8
same_chunks() {
  local n=0 f
  for f in $(cd chunks2 && find . -name '*.lxr'); do
    cmp -s "chunks/$f" "chunks2/$f" || return 1
    n=$((n + 1))
  done
  [ "$n" -eq 16 ]
}
check "16 chunks fetched, identical to the originals" same_chunks
expect 2 "weights that miss chunks are a usage error" distribute -d PUT -x chunks -c sinks.json 4 8
expect 2 "fewer weights than sinks are a usage error" distribute -d PUT -x chunks -c sinks.json 16
expect 2 "more weights than sinks are a usage error" distribute -d PUT -x chunks -c sinks.json 8 8 8
expect 0 "weights above nchunks keep copies on several sinks" distribute -d PUT -x chunks -c sinks.json 16 16
rm -rf sink2
expect 1 "PUT to a missing sink directory fails" distribute -d PUT -x chunks -c sinks.json 8 8
echo '{ "sinks": [ { "type": "FTP", "name": "x" } ] }' > bad.json
expect 2 "invalid sink configuration" distribute -d PUT -x chunks -c bad.json 16
cat > retry.json <<EOF
{ "sinks": [ { "type": "FS", "name": "s1", "credentials": { "user": "*" }, "access": { "basepath": "${WORK}/sink1" },
               "retry": { "max_attempts": -1 } } ] }
EOF
expect 2 "negative retry setting is a configuration error" distribute -d PUT -x chunks -c retry.json 16
sed 's/-1/3/' retry.json > retry3.json
expect 0 "retry settings are accepted" distribute -d PUT -x chunks -c retry3.json 16
sed 's/-1/101/' retry.json > retry101.json
expect 2 "too many attempts are a configuration error" distribute -d PUT -x chunks -c retry101.json 16
# a restore needs every chunk from one sink only
mkdir -p sink2
expect 0 "PUT all chunks to both sinks" distribute -d PUT -x chunks -c sinks.json 16 16
mv sink2 sink2.off
expect 0 "GET succeeds with one of two sinks missing" distribute -d GET -x chunks3 -c sinks.json 16 16
check "all 16 chunks restored from one sink" test "$(find chunks3 -name '*.lxr' | wc -l | tr -d ' ')" -eq 16
mv sink2.off sink2
if [ "$(id -u)" -ne 0 ]; then
  # a sink that cannot be written to is retried, then given up on
  mkdir sinkro && chmod 555 sinkro
  sed "s|${WORK}/sink1|${WORK}/sinkro|" retry3.json > retryro.json
  expect 1 "PUT to a read-only sink fails" distribute -d PUT -x chunks -c retryro.json 16
  check "after 3 attempts" grep -q "after 3 attempts" out.log
  sed 's/"max_attempts": 3/"max_attempts": 3, "deadline_ms": 1/' retryro.json > retrydl.json
  expect 1 "PUT with a short deadline fails" distribute -d PUT -x chunks -c retrydl.json 16
  check "the deadline stops the retries" grep -q "after 1 attempt$" out.log
  chmod 755 sinkro
fi

echo "lxr_distribute with a record (-D)"
rm -rf sink1 sink2 && mkdir sink1 sink2
"${BIN}/lxr_distribute.exe" -a "${AID}" -i "${MYID}" -d GET -D db -x r0 -c sinks.json > out.log 2>&1
check "GET of an unrecorded assembly fails with 1" test $? -eq 1
expect 2 "PUT without weights is a usage error" distribute -d PUT -D db -x chunks -c sinks.json
expect 2 "GET without weights needs -D" distribute -d GET -x r0 -c sinks.json
expect 2 "-D without a database is a usage error" distribute -d PUT -D nodb -x chunks -c sinks.json 16 16
expect 2 "-D with an unknown assembly is a usage error" "${BIN}/lxr_distribute.exe" -a 0123456789abcdef -i "${MYID}" -d PUT -D db -x chunks -c sinks.json 16 16
expect 2 "-D with the wrong -n is a usage error" distribute -n 32 -d PUT -D db -x chunks -c sinks.json 16 16
expect 0 "PUT records the copies" distribute -d PUT -D db -x chunks -c sinks.json 8 8
# restore with only the database, the identifier and the sink configuration
expect 0 "GET without weights" "${BIN}/lxr_distribute.exe" -a "${AID}" -i "${MYID}" -d GET -D db -x r1 -c sinks.json
mkdir -p or1
expect 0 "restore from the fetched chunks" "${BIN}/lxr_restore.exe" -x r1 -d db -i "${MYID}" -o or1 c.bin
check "restored file is identical" cmp -s c.bin or1/c.bin
echo '{ "sinks": [ { "type": "FS", "name": "s1", "credentials": { "user": "*" }, "access": { "basepath": "'"${WORK}"'/sink1" } } ] }' > one.json
expect 1 "GET fails for chunks recorded on a sink that is not configured" distribute -d GET -D db -x r2 -c one.json
check "they are named" grep -q "no configured sink holds this chunk" out.log
check "the others are fetched" test "$(find r2 -name '*.lxr' | wc -l | tr -d ' ')" -eq 8
# a second PUT adds copies to the record
expect 0 "PUT more copies" distribute -d PUT -D db -x chunks -c sinks.json 16 16
mv sink2 sink2.off
expect 0 "GET without weights from the remaining sink" distribute -d GET -D db -x r3 -c sinks.json
check "all 16 chunks fetched" test "$(find r3 -name '*.lxr' | wc -l | tr -d ' ')" -eq 16
mv sink2.off sink2
sed 's/"s2"/"s1"/' sinks.json > twice.json
expect 2 "a sink name used twice is a configuration error" distribute -d PUT -x chunks -c twice.json 8 8

echo "lxr_probe and lxr_audit"
audit() { "${BIN}/lxr_audit.exe" -d db -m metrics -c sinks.json -i "${MYID}" -a "${AID}" "$@"; }
probe() { "${BIN}/lxr_probe.exe" -c sinks.json; }
rm -rf sink1 sink2 && mkdir sink1 sink2
expect 0 "PUT both copies of every chunk" distribute -d PUT -D db -x chunks -c sinks.json 16 16
K1=$(cd sink1 && find . -name '*.lxr' | sed 's|^./||' | sort | sed -n 1p)
K2=$(cd sink1 && find . -name '*.lxr' | sed 's|^./||' | sort | sed -n 2p)
K3=$(cd sink1 && find . -name '*.lxr' | sed 's|^./||' | sort | sed -n 3p)
ask() { echo '{"sink":"s1","key":"'"$1"'","mode":"'"$2"'","sha3":"0","segment":0}' | probe; }
expect 0 "probe: a chunk is there" ask "${K1}" exists
check "it says ok" grep -q '"result":"ok"' out.log
expect 1 "probe: data that differs from the hash" ask "${K1}" full
check "it says corrupt" grep -q '"result":"corrupt"' out.log
expect 2 "probe rejects a key with .." ask "../..${K1:5}" exists
check "without a result" test "$(grep -c '"result"' out.log)" -eq 0
expect 2 "probe without -c is a usage error" "${BIN}/lxr_probe.exe"
expect 2 "audit without -m is a usage error" "${BIN}/lxr_audit.exe" -d db -c sinks.json -i "${MYID}"
expect 2 "audit with a fraction above 1 is a usage error" audit --full 2
expect 1 "audit of an identifier without a record" "${BIN}/lxr_audit.exe" -d db -m metrics -c sinks.json -i nobody
expect 0 "audit of healthy sinks" audit --full 1
check "every copy is healthy" grep -q "32 of 32 copies healthy" out.log
check "the report shows the start of the identifier" grep -q "^assembly ${AID:0:8}: " out.log
check "and not all of it" test "$(grep -c "${AID}" out.log)" -eq 0
piped() { local aid=$1; shift; echo "${aid}" | "$@" -a - ; }
expect 0 "audit with the identifier on stdin" piped "${AID}" "${BIN}/lxr_audit.exe" -d db -m metrics -c sinks.json -i "${MYID}" --sample 0 --full 0
check "checks that assembly only" test "$(grep -c '^assembly ' out.log)" -eq 1
expect 2 "nothing on stdin is a usage error, not all assemblies" piped "" "${BIN}/lxr_audit.exe" -d db -m metrics -c sinks.json -i "${MYID}"
expect 0 "GET with the identifier on stdin" piped "${AID}" "${BIN}/lxr_distribute.exe" -i "${MYID}" -d GET -D db -x r.stdin -c sinks.json
"${BIN}/lxr_chunks.exe" -a "${AID}" -i "${MYID}" > by.arg; echo "${AID}" | "${BIN}/lxr_chunks.exe" -a - -i "${MYID}" > by.stdin
check "lxr_chunks reads it from stdin too" cmp -s by.arg by.stdin
expect 0 "audit with the default fractions" audit
rm "sink1/${K1}"
head -c 1000 "sink2/${K2}" > "sink1/${K2}"
printf 'damaged damaged!' | dd of="sink1/${K3}" bs=1 seek=100000 conv=notrunc 2> /dev/null
expect 1 "audit reports damaged copies" audit --sample 0 --full 1
check "a missing copy" grep -q "^${AID:0:8} s1 ${K1}: missing" out.log
check "a truncated copy" grep -q "s1 ${K2}: wrong-size" out.log
check "a corrupt copy" grep -q "s1 ${K3}: corrupt" out.log
check "the other sink still has them" grep -q "29 of 32 copies healthy$" out.log
expect 1 "a corrupt copy is not forgotten" audit --sample 0 --full 0
check "it is read again" grep -q "s1 ${K3}: corrupt" out.log
mv sink2 sink2.off
expect 1 "audit with a sink directory missing" audit --sample 0 --full 0
check "its copies are unreachable, not missing" grep -q "sink s2: 16 copies: 0 ok, 0 missing, 0 wrong-size, 0 corrupt, 16 unreachable" out.log
check "the assembly is at risk" grep -q "AT RISK: 3 chunks" out.log
mv sink2.off sink2
cp "sink2/${K1}" "sink1/${K1}"; cp "sink2/${K2}" "sink1/${K2}"; cp "sink2/${K3}" "sink1/${K3}"
expect 0 "audit after repairing the copies" audit --sample 0 --full 0
expect 1 "audit with a sink that is not configured" audit -c one.json
check "it says so" grep -q "sink 's2' holds copies but is not configured" out.log
sed 's/"name": "s1",/"name": "s1", "cost": { "storage-gb-month": 1000, "get-per-1000": 1000 },/' sinks.json > cost.json
sed -i.bak 's/^{ "sinks": \[/{ "defaults": { "currency": "EUR" }, "sinks": [/' cost.json
expect 0 "audit with costs" audit -c cost.json --sample 0 --full 0
check "storage cost" grep -q "monthly storage cost: 4.194304 EUR" out.log
check "cost of the audit" grep -q "cost of this audit: 16.000000 EUR" out.log
mkdir -p fake && cp "${BIN}/lxr_audit.exe" fake/ && printf '#!/bin/sh\nexit 0\n' > fake/lxr_probe.exe && chmod +x fake/lxr_probe.exe
expect 1 "audit with a probe that does not report" fake/lxr_audit.exe -d db -m metrics -c sinks.json -i "${MYID}" -a "${AID}"
check "its copies count as unreachable" grep -q "0 of 32 copies healthy" out.log
if command -v git > /dev/null; then
  check "one commit per audit" test "$(git --git-dir=metrics/.git rev-list --count main)" -eq 10
fi
# the S3 requests of a probe (HEAD, GET with a range), against a server that serves sink1
if command -v python3 > /dev/null; then
  mkdir -p s3root && cp -R sink1 s3root/lxr
  python3 -I "${HERE}/servers/s3.py" s3root > s3port 2> s3server.log &
  SRV=$!
  for _ in $(seq 100); do [ -s s3port ] && break; perl -e 'select(undef,undef,undef,0.1)'; done
  cat > s3.json <<EOF
{ "sinks": [
  { "type": "S3", "name": "s1", "credentials": { "access-key": "x", "secret-key": "y" },
    "access": { "bucket": "b", "prefix": "lxr", "host": "127.0.0.1", "port": "$(cat s3port)", "protocol": "http" } },
  { "type": "FS", "name": "s2", "credentials": { "user": "*" }, "access": { "basepath": "${WORK}/sink2" } } ] }
EOF
  chmod 600 s3.json
  expect 0 "audit of an S3 sink in full" audit -c s3.json --full 1
  expect 0 "audit of an S3 sink by segments" audit -c s3.json --full 0 --sample 1
  expect 0 "audit of an S3 sink with both" audit -c s3.json --full 0.5 --sample 0.5
  rm "s3root/lxr/${K1}"
  printf 'damaged damaged!' | dd of="s3root/lxr/${K3}" bs=1 seek=100000 conv=notrunc 2> /dev/null
  head -c 1000 "sink2/${K2}" > "s3root/lxr/${K2}"
  expect 1 "audit reports damaged S3 objects" audit -c s3.json --full 1
  check "a missing object" grep -q "s1 ${K1}: missing" out.log
  check "a truncated object" grep -q "s1 ${K2}: wrong-size" out.log
  check "a corrupt object" grep -q "s1 ${K3}: corrupt" out.log
  kill "${SRV}"; wait "${SRV}" 2> /dev/null; SRV=
  expect 1 "audit with the server gone" audit -c s3.json
  check "its copies are unreachable" grep -q "sink s1: 16 copies: 0 ok, 0 missing, 0 wrong-size, 0 corrupt, 16 unreachable" out.log
else
  echo "  skip  S3 sink (no python3)"
fi

echo "challenges (lxr_respond)"
# s1 is checked by a program next to its directory, s2 by downloading
sed 's|"name": "s1",|"name": "s1", "respond": ["'"${BIN}"'/lxr_respond.exe", "-r", "'"${WORK}"'/sink1"],|' sinks.json > respond.json
rm -rf sink1 sink2 && mkdir sink1 sink2
expect 0 "PUT makes challenges" distribute -d PUT -D db -x chunks -c respond.json 16 16
expect 0 "audit in full" audit -c respond.json --full 1
check "one sink by challenge" grep -q "^16 copies checked by challenge, without a download" out.log
check "all healthy" grep -q "32 of 32 copies healthy" out.log
rm "sink1/${K1}"
head -c 1000 "sink2/${K2}" > "sink1/${K2}"
printf 'damaged damaged!' | dd of="sink1/${K3}" bs=1 seek=100000 conv=notrunc 2> /dev/null
expect 1 "challenges find damaged copies" audit -c respond.json --full 1
check "a missing copy" grep -q "s1 ${K1}: missing" out.log
check "a truncated copy" grep -q "s1 ${K2}: wrong-size" out.log
check "a corrupt copy" grep -q "s1 ${K3}: corrupt" out.log
expect 0 "and they are repaired" audit -c respond.json --full 1 --repair
sed 's|lxr_respond.exe|no_such_program|' respond.json > silent.json
expect 1 "audit with a responder that does not run" audit -c silent.json --full 1
check "its copies are unreachable" grep -q "sink s1: 16 copies: 0 ok, 0 missing, 0 wrong-size, 0 corrupt, 16 unreachable" out.log
expect 0 "discarded challenges: the sink is read" audit -c respond.json --full 1 --discard-challenges
check "it says so" grep -q "^16 copies without a challenge left" out.log
expect 0 "PUT makes new ones" distribute -d PUT -D db -x chunks -c respond.json 16 16
for _ in $(seq 16); do audit -c respond.json --full 1 > out.log 2>&1; done
check "the last one" grep -q "^16 copies checked by challenge" out.log
expect 0 "then the sink is read again" audit -c respond.json --full 1
check "it says so" grep -q "^16 copies without a challenge left" out.log
badrequest() { echo '{"key":"../../etc/passwd","k":""}' | "${BIN}/lxr_respond.exe" -r sink1; }
expect 2 "lxr_respond rejects anything but a chunk key" badrequest
expect 2 "lxr_respond without -r is a usage error" "${BIN}/lxr_respond.exe"
sed 's|"name": "s1",|"name": "s1", "respond": "ssh host",|' sinks.json > badrespond.json
expect 2 "respond must be a list" audit -c badrespond.json

echo "discovery (GET without a record)"
AAID=$(aid_of a.bin)
check "another assembly" test "${AAID}" != "${AID}"
rm -rf sink1 sink2 && mkdir sink1 sink2
other() { "${BIN}/lxr_distribute.exe" -a "${AAID}" -i "${MYID}" -c sinks.json "$@"; }
expect 0 "PUT without a record" other -n 16 -d PUT -x chunks 16 16
mv sink2 sink2.off
expect 0 "GET with one sink not answering" other -d GET -D db -x d0
check "is not recorded" grep -q "not recorded: a sink did not answer" out.log
mv sink2.off sink2
expect 0 "GET asks the sinks" other -d GET -D db -x d1
check "and finds all copies" grep -q "found 32 copies" out.log
check "16 chunks fetched" test "$(find d1 -name '*.lxr' | wc -l | tr -d ' ')" -eq 16
expect 0 "the next GET uses the record" other -d GET -D db -x d2
check "without asking" test "$(grep -c 'found' out.log)" -eq 0
expect 0 "the discovered copies can be audited" "${BIN}/lxr_audit.exe" -d db -m metrics -c sinks.json -i "${MYID}" -a "${AAID}" --full 1
check "all healthy" grep -q "32 of 32 copies healthy" out.log
# the sinks no longer hold the first assembly
expect 1 "audit of all recorded assemblies" "${BIN}/lxr_audit.exe" -d db -m metrics -c sinks.json -i "${MYID}" --sample 0 --full 0
check "reports both" test "$(grep -c '^assembly ' out.log)" -eq 2

echo "sourcing"
rm -rf sink1 sink2 && mkdir sink1 sink2
expect 0 "PUT both copies of every chunk" distribute -d PUT -D db -x chunks -c sinks.json 16 16
# from an empty chunk directory with the record
from() { local dir=$1 cfg=$2; shift 2; rm -rf "${dir}"; "${BIN}/lxr_distribute.exe" -a "${AID}" -i "${MYID}" -d GET -D db -x "${dir}" -c "${cfg}" "$@"; }
sed 's/"name": "s2",/"name": "s2", "hints": { "latency_ms": 10000 },/' sinks.json > slow.json
expect 0 "GET with a slow sink" from g1 slow.json
check "all chunks come from the fast one" grep -q "FS s1, 16 chunks" out.log
sed 's/"name": "s1",/"name": "s1", "cost": { "egress-gb": 1000, "storage-gb-month": 1000, "put-per-1000": 1000 },/' sinks.json > dear.json
expect 0 "GET with a costly sink" from g2 dear.json
check "all chunks come from the free one" grep -q "FS s2, 16 chunks" out.log
sed 's/^{ "sinks": \[/{ "defaults": { "time-value": 0 }, "sinks": [/' dear.json > free.json
expect 0 "GET ignoring cost" from g3 free.json
check "both sinks are used" grep -q "FS s1, 8 chunks" out.log
# a corrupt copy on the preferred sink: the chunk comes from the other one
K=$(cd sink1 && find . -name '*.lxr' | sed 's|^./||' | sort | sed -n 1p)
printf 'damaged damaged!' | dd of="sink1/${K}" bs=1 seek=100000 conv=notrunc 2> /dev/null
expect 0 "GET with a corrupt copy" from g4 slow.json
check "the sink and the chunk are named" grep -q "sink 's1' delivered a chunk that differs from the recorded hash or its tag: ${K}" out.log
check "the chunk is the recorded one" cmp -s "chunks/${K}" "g4/${K}"
# a chunk is only moved to its place once it is verified
echo '{ "sinks": [ { "type": "FS", "name": "s1", "credentials": { "user": "*" }, "access": { "basepath": "'"${WORK}"'/sink1" } } ] }' > only1.json
expect 1 "GET with only a corrupt copy" from g10 only1.json
check "leaves nothing at its place" test ! -e "g10/${K}"
cp "sink1/${K}" "g10/${K}"; cp "g10/${K}" before.lxr
expect 1 "GET over a damaged local chunk without a good copy" "${BIN}/lxr_distribute.exe" -a "${AID}" -i "${MYID}" -d GET -D db -x g10 -c only1.json
check "leaves the local one as it was" cmp -s before.lxr "g10/${K}"
check "no temporary or moved file stays" test "$(find g4 g10 -name '*.part' -o -path 'g10/*.corrupt' | wc -l | tr -d ' ')" -eq 0
cp "chunks/${K}" "sink1/${K}"
# a local chunk that differs is kept, and fetched again
printf 'damaged damaged!' | dd of="g4/${K}" bs=1 seek=5000 conv=notrunc 2> /dev/null
expect 0 "GET over a damaged local chunk" "${BIN}/lxr_distribute.exe" -a "${AID}" -i "${MYID}" -d GET -D db -x g4 -c sinks.json
check "it is replaced" cmp -s "chunks/${K}" "g4/${K}"
check "and moved aside, not deleted" test "$(find g4 -name '*.corrupt' | wc -l | tr -d ' ')" -eq 1
# measurements: a sink that keeps failing is left alone
mv sink1 sink1.off
expect 0 "GET with measurements and a sink missing" from g5 sinks.json -m transfers
check "it was tried" grep -q "FS s1 .*: failed" out.log
expect 0 "the next GET" from g6 sinks.json -m transfers
check "leaves the failing sink alone" test "$(grep -c 'FS s1 .*: failed' out.log)" -eq 0
mv sink1.off sink1
if command -v git > /dev/null; then
  check "one commit per run" test "$(git --git-dir=transfers/.git rev-list --count main)" -eq 2
fi
# a dry run transfers and writes nothing
rm -rf dry1 dry2 && mkdir dry1 dry2
sed "s|${WORK}/sink1|${WORK}/dry1|; s|${WORK}/sink2|${WORK}/dry2|" dear.json > dry.json
expect 0 "PUT --dry-run" distribute -d PUT -D db -x chunks -c dry.json -m nometrics --dry-run 16 16
check "upload cost" grep -q "upload cost: 32.000000" out.log
check "storage cost" grep -q "monthly storage cost: 4.194304" out.log
check "no chunk is copied" test "$(find dry1 dry2 -name '*.lxr' | wc -l | tr -d ' ')" -eq 0
check "no repository is created" test ! -e nometrics
expect 0 "GET --dry-run" from g7 dear.json --dry-run
check "it shows the sources" grep -q "FS s2, 16 chunks" out.log
check "download cost" grep -q "download cost: 0.000000" out.log
check "nothing is fetched" test ! -e g7
# roles
sed 's/"name": "s1",/"name": "s1", "roles": ["get"],/' sinks.json > readonly.json
expect 2 "PUT to a source-only sink is a usage error" distribute -d PUT -x chunks -c readonly.json 16 16
expect 0 "with the weight 0 it is left out" distribute -d PUT -x chunks -c readonly.json 0 16
sed 's/"name": "s1",/"name": "s1", "roles": ["put"],/' sinks.json > writeonly.json
expect 0 "GET does not use a sink without the role get" from g8 writeonly.json
check "all from the other" grep -q "FS s2, 16 chunks" out.log
sed 's/"name": "s1",/"name": "s1", "roles": ["read"],/' sinks.json > badrole.json
expect 2 "an unknown role is a configuration error" from g9 badrole.json
expect 2 "an unknown type is a configuration error" distribute -d PUT -x chunks -c bad.json 16
check "the known types are named" grep -q "unknown type 'FTP' (known: FS, S3, WebDAV, SFTP, rclone, IMAP)" out.log
# lxr_restore fetches what it needs
mkdir -p os1 os2
expect 0 "restore from an empty chunk directory with --sources" "${BIN}/lxr_restore.exe" -x rs -d db -i "${MYID}" -o os1 --sources sinks.json -m transfers c.bin
check "restored file is identical" cmp -s c.bin os1/c.bin
expect 1 "restore of an existing file, with --sources" "${BIN}/lxr_restore.exe" -x rs.idle -d db -i "${MYID}" -o os1 --sources sinks.json c.bin
check "chunks are only fetched when an assembly is read" test "$(find rs.idle -name '*.lxr' 2> /dev/null | wc -l | tr -d ' ')" -eq 0
K=$(cd rs && find . -name '*.lxr' | sed 's|^./||' | sort | sed -n 1p)
printf 'damaged damaged!' | dd of="rs/${K}" bs=1 seek=5000 conv=notrunc 2> /dev/null
expect 0 "restore over a damaged local chunk" "${BIN}/lxr_restore.exe" -x rs -d db -i "${MYID}" -o os2 --sources sinks.json c.bin
check "restored file is identical" cmp -s c.bin os2/c.bin
# without a record the sinks are asked
head -c 100000 /dev/urandom > s.bin
"${BIN}/lxr_backup.exe" -x chunks.s -d db.s -n 16 -i "${MYID}" s.bin > /dev/null 2>&1
SAID=$("${BIN}/lxr_relfiles.exe" -d db.s -i "${MYID}" s.bin | sed -n 2p | cut -d, -f6 | tr -d '"')
expect 0 "PUT without a record" "${BIN}/lxr_distribute.exe" -a "${SAID}" -i "${MYID}" -n 16 -d PUT -x chunks.s -c sinks.json 8 8
mkdir -p os3
expect 0 "restore --sources without a record" "${BIN}/lxr_restore.exe" -x rs3 -d db.s -i "${MYID}" -o os3 --sources sinks.json s.bin
check "the sinks were asked" grep -q "found 16 copies" out.log
check "restored file is identical" cmp -s s.bin os3/s.bin
expect 0 "restore --verify --sources" "${BIN}/lxr_restore.exe" -x rs4 -d db.s -i "${MYID}" --verify --sources sinks.json s.bin
check "a restore records nothing: the sinks are asked again" grep -q "found 16 copies" out.log
expect 2 "an unreadable sink configuration" "${BIN}/lxr_restore.exe" -x rs3 -d db.s -i "${MYID}" -o os3 --sources none.json s.bin
# two S3 sinks, transferring in parallel
if command -v python3 > /dev/null; then
  mkdir -p s3two
  python3 -I "${HERE}/servers/s3.py" s3two > s3port2 2> s3server2.log &
  SRV=$!
  for _ in $(seq 100); do [ -s s3port2 ] && break; perl -e 'select(undef,undef,undef,0.1)'; done
  s3() { echo '{ "type": "S3", "name": "'"$1"'", "credentials": { "access-key": "x", "secret-key": "y" }, "access": { "bucket": "b", "prefix": "'"$1"'", "host": "127.0.0.1", "port": "'"$(cat s3port2)"'", "protocol": "http" } }'; }
  echo '{ "sinks": [ '"$(s3 t1)"', '"$(s3 t2)"' ] }' > two.json
  chmod 600 two.json
  expect 0 "PUT to two S3 sinks" distribute -d PUT -D db -x chunks -c two.json -m transfers.s3 16 16
  check "both received all chunks" test "$(find s3two -name '*.lxr' | wc -l | tr -d ' ')" -eq 32
  rm -rf gs && expect 0 "GET from two S3 sinks" distribute -d GET -D db -x gs -c two.json -m transfers.s3 8 8
  check "16 chunks fetched" test "$(find gs -name '*.lxr' | wc -l | tr -d ' ')" -eq 16
  if command -v git > /dev/null; then
    check "time to the first byte is measured" \
      grep -qE '^get lat_us=[1-9]' <("${DBTOOL}" transfer -d transfers.s3 -k db -i "${MYID}" "$(hostname)" t1)
  fi
  kill "${SRV}"; wait "${SRV}" 2> /dev/null; SRV=
  # a sink that turns slow: after twice its usual time the other one is asked too
  mkdir -p s3hedge
  start_s3() { rm -f s3port2; python3 -I "${HERE}/servers/s3.py" "$@" > s3port2 2> s3server3.log &
    SRV=$!
    for _ in $(seq 100); do [ -s s3port2 ] && break; perl -e 'select(undef,undef,undef,0.1)'; done; }
  start_s3 s3hedge
  echo '{ "sinks": [ '"$(s3 h1)"', { "type": "FS", "name": "h2", "credentials": { "user": "*" }, "access": { "basepath": "'"${WORK}"'/sink1" }, "cost": { "egress-gb": 1000 } } ] }' > hedge.json
  chmod 600 hedge.json
  mkdir -p sink1
  expect 0 "PUT to both" distribute -d PUT -D db -x chunks -c hedge.json 16 16
  rm -rf gh && expect 0 "GET measures them" distribute -d GET -D db -x gh -c hedge.json -m transfers.hedge 16 16
  kill "${SRV}"; wait "${SRV}" 2> /dev/null
  start_s3 s3hedge 30
  sed "s/\"port\": \"[0-9]*\"/\"port\": \"$(cat s3port2)\"/" hedge.json > hedge2.json && chmod 600 hedge2.json
  rm -rf gh && START=$(date +%s)
  expect 0 "GET with a sink that turned slow" distribute -d GET -D db -x gh -c hedge2.json -m transfers.hedge -v 16 16
  check "does not wait for it" test $(($(date +%s) - START)) -lt 25
  check "16 chunks fetched" test "$(find gh -name '*.lxr' | wc -l | tr -d ' ')" -eq 16
  check "the slow transfers are given up" grep -q "S3 h1 .*: given up, another sink was faster" out.log
  kill "${SRV}"; wait "${SRV}" 2> /dev/null; SRV=
else
  echo "  skip  S3 sinks (no python3)"
fi

# a GET without a record does not take the hashes from local chunks, which may be damaged
head -c 100000 /dev/urandom > t.bin
"${BIN}/lxr_backup.exe" -x chunks.t -d db.t -n 16 -i "${MYID}" t.bin > /dev/null 2>&1
TAID=$("${BIN}/lxr_relfiles.exe" -d db.t -i "${MYID}" t.bin | sed -n 2p | cut -d, -f6 | tr -d '"')
rm -rf sink1 sink2 && mkdir sink1 sink2
tget() { "${BIN}/lxr_distribute.exe" -a "${TAID}" -i "${MYID}" -c sinks.json "$@"; }
expect 0 "PUT without a record" tget -n 16 -d PUT -x chunks.t 16 16
cp -R chunks.t t1
K=$(cd t1 && find . -name '*.lxr' | sed 's|^./||' | sort | sed -n 1p)
printf 'damaged damaged!' | dd of="t1/${K}" bs=1 seek=5000 conv=notrunc 2> /dev/null
expect 0 "GET records what it finds, over a damaged local chunk" tget -d GET -D db.t -x t1
expect 0 "the good copies are not rejected later" tget -d GET -D db.t -x t2
check "and are the original ones" cmp -s "chunks.t/${K}" "t2/${K}"

echo "sinks"
bash "${HERE}/servers/run_standins.sh" "${BIN}" "${SINKCTL}"; check "sink conformance against local stand-ins" test $? -eq 0

echo "audit regressions"
# chunks that cannot all be written must fail the backup (half of the chunk subdirectories are read-only)
if [ "$(id -u)" -ne 0 ]; then
  mkdir -p chunks.part
  for i in $(seq 0 255); do x=$(printf %02x "$i"); mkdir "chunks.part/$x"; [ "$i" -lt 128 ] && chmod 555 "chunks.part/$x"; done
  head -c 5000 /dev/urandom > p.bin
  expect 1 "backup with unwritable chunks fails" "${BIN}/lxr_backup.exe" -x chunks.part -d db.part -n 16 -i "${MYID}" p.bin
  mkdir -p o.part
  expect 1 "failed close saved no meta data" "${BIN}/lxr_restore.exe" -x chunks.part -d db.part -i "${MYID}" -o o.part p.bin
  # larger than an assembly: it cannot be finalised during the backup, which must abort
  head -c 5000000 /dev/urandom > q.bin
  expect 1 "backup aborts when a full assembly cannot be written" "${BIN}/lxr_backup.exe" -x chunks.part -d db.abort -n 16 -i "${MYID}" q.bin
  mkdir -p o.abort
  expect 1 "aborted backup saved no meta data" "${BIN}/lxr_restore.exe" -x chunks.part -d db.abort -i "${MYID}" -o o.abort q.bin
  chmod -R u+w chunks.part
else
  echo "  skip  unwritable chunks (running as root)"
fi

# the chunk count is taken from the key, so -n may change between backups and on restore
head -c 300000 /dev/urandom > mix.bin
expect 0 "backup with -n 16" "${BIN}/lxr_backup.exe" -x chunks.mix -d db.mix -n 16 -i "${MYID}" mix.bin
head -c 300000 /dev/urandom >> mix.bin
expect 0 "backup grown file with -n 32" "${BIN}/lxr_backup.exe" -x chunks.mix -d db.mix -n 32 -i "${MYID}" mix.bin
mkdir -p omix
expect 0 "restore of mixed -n assemblies without -n" "${BIN}/lxr_restore.exe" -x chunks.mix -d db.mix -i "${MYID}" -o omix mix.bin
check "mixed -n restore is identical" cmp -s mix.bin omix/mix.bin
grep -q "obsolete" <("${BIN}/lxr_restore.exe" --verify -x chunks.mix -d db.mix -n 32 -i "${MYID}" mix.bin 2>&1); check "restore warns that -n is obsolete" test $? -eq 0
expect 0 "restore still accepts the obsolete -n" "${BIN}/lxr_restore.exe" --verify -x chunks.mix -d db.mix -n 32 -i "${MYID}" mix.bin

# a missing key fails only the files that need it
if true; then
  head -c 1000 /dev/urandom > k1.bin
  head -c 1000 /dev/urandom > k2.bin
  "${BIN}/lxr_backup.exe" -x chunks.key -d db.key -n 16 -i "${MYID}" k1.bin > /dev/null 2>&1
  "${BIN}/lxr_backup.exe" -x chunks.key -d db.key -n 16 -i "${MYID}" k2.bin > /dev/null 2>&1
  KAID=$("${BIN}/lxr_relfiles.exe" -d db.key -i "${MYID}" k1.bin | sed -n 2p | cut -d, -f6 | tr -d '"')
  "${DBTOOL}" dropkey -d db.key -i "${MYID}" "${KAID}" > /dev/null 2>&1
  check "key removed from the database" test $? -eq 0
  mkdir -p okey
  expect 1 "restore with a missing key fails without crashing" "${BIN}/lxr_restore.exe" -x chunks.key -d db.key -i "${MYID}" -o okey k1.bin k2.bin
  check "file with a known key is still restored" cmp -s k2.bin okey/k2.bin
  check "file with the missing key is not restored" test ! -e okey/k1.bin
  expect 0 "lxr_relkeys with a missing key does not crash" "${BIN}/lxr_relkeys.exe" -d db.key -i "${MYID}" k1.bin
else
  echo "  skip  missing key (no git)"
fi

# a meta data entry that points to the wrong place in the assembly is detected
if true; then
  head -c 1000 /dev/urandom > w1.bin
  head -c 1000 /dev/urandom > w2.bin
  "${BIN}/lxr_backup.exe" -x chunks.wrong -d db.wrong -n 16 -i "${MYID}" w1.bin w2.bin > /dev/null 2>&1
  W1APOS=$("${BIN}/lxr_relfiles.exe" -d db.wrong -i "${MYID}" w1.bin | sed -n 2p | cut -d, -f7)
  W2HASH=$("${BIN}/lxr_relfiles.exe" -d db.wrong -i "${MYID}" w2.bin | sed -n 2p | cut -d, -f2 | tr -d '"')
  # w2's block now points to w1's data
  "${DBTOOL}" setapos -d db.wrong -i "${MYID}" "${W2HASH}" "${W1APOS}" > /dev/null 2>&1
  check "meta data points to the wrong block" test $? -eq 0
  mkdir -p owrong
  expect 1 "restore with a wrong block position fails" "${BIN}/lxr_restore.exe" -x chunks.wrong -d db.wrong -i "${MYID}" -o owrong w2.bin
  check "no file restored from the wrong block" test ! -e owrong/w2.bin
else
  echo "  skip  wrong block position (no git)"
fi

# the meta data of a backup is written in one commit for the keys and one for the files, after the keyring
if command -v git > /dev/null; then
  head -c 1000 /dev/urandom > c1.bin; head -c 1000 /dev/urandom > c2.bin; head -c 1000 /dev/urandom > c3.bin
  expect 0 "backup of three files" "${BIN}/lxr_backup.exe" -x chunks.commits -d db.commits -n 16 -i "${MYID}" c1.bin c2.bin c3.bin
  check "meta data written in 3 commits" test "$(git --git-dir=db.commits/.git rev-list --count main)" -eq 3
  mkdir -p ocommits
  expect 0 "restore of the three files" "${BIN}/lxr_restore.exe" -x chunks.commits -d db.commits -i "${MYID}" -o ocommits c1.bin c2.bin c3.bin
  check "three files restored identical" cmp -s c3.bin ocommits/c3.bin
else
  echo "  skip  meta data commits (no git)"
fi

# symlinks are not followed in a recursive backup
mkdir -p loop.src && head -c 1000 /dev/urandom > loop.src/f && ln -s . loop.src/loop
expect 0 "recursive backup with a symlink loop" "${BIN}/lxr_backup.exe" -x chunks.loop -d db.loop -n 16 -i "${MYID}" -D loop.src -R
check "symlink loop is not entered" test "$(grep -c 'recurse into' out.log)" -eq 1

echo "directory listings and snapshots"
lbackup() { "${BIN}/lxr_backup.exe" -x chunks.l -d db.l -n 16 -i "${MYID}" "$@"; }
lrestore() { "${BIN}/lxr_restore.exe" -x chunks.l -d db.l -i "${MYID}" "$@"; }
mkdir -p src/sub/deep src/emptydir && echo hello > src/f && : > src/empty && echo g > src/sub/g && echo d > src/sub/deep/d && ln -s f src/link
chmod 644 src/f
expect 0 "backup of a tree" lbackup -D src -R
mkdir -p ol
expect 0 "restore of an empty file" lrestore -o ol src/empty
check "it is empty" test -f ol/src/empty -a ! -s ol/src/empty
expect 0 "verify of an empty file" lrestore --verify src/empty
if command -v git > /dev/null; then
  G="git --git-dir=db.l/.git"
  snapshots() { $G for-each-ref --format='%(refname:short)' "refs/heads/snapshot/${MYID}" | sort; }
  # listing <revision> <directory>: the stored value; has <revision> <directory> <name>
  # the listing of a directory in a revision (main: the head), as dbtool prints it
  listing() { if [ "$1" = main ]; then "${DBTOOL}" list -d db.l -i "${MYID}" "$2"; else "${DBTOOL}" list -d db.l -i "${MYID}" -r "$1" "$2"; fi; }
  has() { listing "$1" "$2" | grep -q "^name=$3 "; }
  lacks() { ! has "$@"; }
  FIRST=$(snapshots | head -n1)
  check "one snapshot" test "$(snapshots | wc -l | tr -d ' ')" -eq 1
  check "the top directory lists the tree" has main "" src
  for n in f empty emptydir link sub; do check "listed: ${n}" has main src "${n}"; done
  check "empty directory has a listing" test -n "$(listing main src/emptydir)"
  check "symlink with its target" grep -q '^name=link kind=symlink .*target=f$' <(listing main src)
  check "mode of f" grep -qE '^name=f kind=file mode=420 ' <(listing main src)

  mkdir -p raw && ln -s $'x\xffy' raw/link && : > raw/e
  expect 0 "symlink target that is not UTF-8" lbackup -D raw -R
  rm -rf or.raw && mkdir or.raw
  expect 0 "its directory listing can still be read" lrestore -o or.raw raw/e

  NCOMMITS=$($G rev-list --count main)
  expect 0 "unchanged tree" lbackup -D src -R
  check "writes no commit" test "$($G rev-list --count main)" -eq "${NCOMMITS}"
  check "but names a snapshot" test "$(snapshots | wc -l | tr -d ' ')" -eq 3

  chmod 600 src/f
  expect 0 "backup after chmod only" lbackup -D src -R
  check "new mode is recorded" grep -qE '^name=f kind=file mode=384 ' <(listing main src)

  rm -rf src/sub src/empty
  expect 0 "backup after deletions" lbackup -D src -R
  check "deleted file is gone" lacks main src empty
  check "deleted directory is gone" lacks main src sub
  check "with the listings below it" test -z "$(listing main src/sub)$(listing main src/sub/deep)"
  check "the first snapshot still has it" has "${FIRST}" src/sub/deep d

  mkdir -p src/sub && echo g > src/sub/g
  expect 0 "backup of a new subdirectory" lbackup -D src -R
  expect 0 "backup of one directory only" lbackup -D src
  check "keeps the subdirectory" has main src sub
  check "and its listing" has main src/sub g
  rm src/f
  expect 0 "backup of a single file" lbackup src/sub/g
  check "does not remove others" has main src f

  : > src/sub/g
  expect 0 "backup of a truncated file" lbackup src/sub/g
  rm -rf ol && mkdir ol
  expect 0 "restore of a truncated file" lrestore -o ol src/sub/g
  check "it is empty, not the former content" test -f ol/src/sub/g -a ! -s ol/src/sub/g

  if [ "$(id -u)" -ne 0 ]; then
    echo changed > src/sub/g && chmod 000 src/sub/g
    expect 1 "backup of an unreadable file fails" lbackup -D src -R
    check "it keeps its previous entry" grep -q '^name=g kind=file .* size=0 ' <(listing main src/sub)
    chmod 644 src/sub/g
  fi
else
  echo "  skip  listing contents (no git)"
fi

echo "lxr_keyring, and the tools without keys"
if command -v gpg > /dev/null; then
  gpg --batch --pinentry-mode loopback --passphrase '' --quick-gen-key other default default never > /dev/null 2>&1
  fpr() { gpg --batch --with-colons --list-keys "=$1" 2> /dev/null | awk -F: '$1=="fpr"{print $10; exit}'; }
  W=${LXR_SIGNER} R=${LXR_READER} C=${LXR_RECOVERY} O=$(fpr other)
  K="${REALBIN}/lxr_keyring.exe"
  kr() { local c=$1; shift; "${K}" "$c" -d krdb -i "${MYID}" "$@"; }
  expect 2 "no command is a usage error" "${K}" -d krdb --signer "$W"
  expect 2 "no signer is a usage error" env -u LXR_SIGNER "${K}" init -d krdb -i "${MYID}" --recipient "$R" --recipient "$C"
  expect 2 "show without a database is a usage error" kr show --signer "$W"
  expect 1 "init with one recipient fails" kr init --signer "$W" --recipient "$R"
  expect 1 "init with a name instead of a fingerprint fails" kr init --signer "$W" --recipient reader --recipient "$C"
  expect 0 "init (the signer from LXR_SIGNER)" kr init --recipient "$R" --recipient "$C"
  expect 1 "init again fails" kr init --signer "$W" --recipient "$R" --recipient "$C"
  expect 0 "show" kr show --signer "$W"
  check "show lists the recipients" bash -c "grep -q '${R}' out.log && grep -q '${C}' out.log"
  check "show does not print keys" bash -c "! grep -qiE '[0-9a-f]{64}' out.log"
  expect 1 "another signer is refused" kr show --signer "$O"
  expect 0 "change of recipients" kr recipients --signer "$W" --recipient "$R" --recipient "$C" --recipient "$O"
  expect 1 "one recipient only is refused" kr recipients --signer "$W" --recipient "$R"

  # the real tools with a database that has no keyring, a wrong signer, and no signer
  head -c 50000 /dev/urandom > k.bin
  mkdir -p ok
  expect 1 "backup without a keyring is refused" "${REALBIN}/lxr_backup.exe" -x chunks.k -d db.k -n 16 -i "${MYID}" k.bin
  check "it says what to do" grep -q 'lxr_keyring init' out.log
  expect 0 "backup with a keyring" "${BIN}/lxr_backup.exe" -x chunks.k -d db.k -n 16 -i "${MYID}" k.bin
  expect 1 "backup with another signer is refused" env LXR_SIGNER="$O" "${REALBIN}/lxr_backup.exe" -x chunks.k -d db.k -n 16 -i "${MYID}" k.bin
  expect 1 "restore without the signer is refused" env -u LXR_SIGNER "${REALBIN}/lxr_restore.exe" -x chunks.k -d db.k -i "${MYID}" -o ok k.bin
  check "it says so" grep -q 'LXR_SIGNER' out.log
  expect 1 "restore with another signer is refused" "${REALBIN}/lxr_restore.exe" --signer "$O" -x chunks.k -d db.k -i "${MYID}" -o ok k.bin
  expect 0 "restore with the signer as option" "${REALBIN}/lxr_restore.exe" --signer "$W" -x chunks.k -d db.k -i "${MYID}" -o ok k.bin
  mkdir -m 700 nokeys.gnupg
  expect 1 "restore without a private key is refused" env GNUPGHOME="$PWD/nokeys.gnupg" "${REALBIN}/lxr_restore.exe" --signer "$W" -x chunks.k -d db.k -i "${MYID}" -o ok k.bin
  expect 1 "another identity has no keyring" "${REALBIN}/lxr_restore.exe" -x chunks.k -d db.k -i nobody -o ok k.bin
  # no file name in the repository
  if command -v git > /dev/null; then
    check "no file name in the database" bash -c "! git --git-dir db.k/.git cat-file --batch-all-objects --batch | grep -aq 'k\.bin'"
  fi
else
  echo "  skip  keyring (no gpg)"
fi

if [ "${NFAIL}" -gt 0 ]; then
  echo "${NFAIL} command line test(s) failed"
  exit 1
fi
echo "all command line tests passed"
