#!/usr/bin/env bash
# Tests of lxr_mount: what is mounted equals what was backed up, and a problem
# gives an I/O error, never other data. Needs Linux and FUSE (/dev/fuse, and
# user_allow_other in /etc/fuse.conf unless run as root); without them the tests
# are skipped, or fail with LXR_REQUIRE_FUSE=1. Run after `dune build`:
#   bash test/test_mount.sh _build/default/bin
# or from another system:
#   bash test/linux.sh 'dune build && bash test/test_mount.sh'

set -u

BIN="$(cd "${1:-_build/default/bin}" && pwd)"
HERE="$(cd "$(dirname "$0")" && pwd)"

skip() {
  echo "skip: lxr_mount tests need $1"
  [ "${LXR_REQUIRE_FUSE:-0}" = 1 ] && exit 1
  exit 0
}
if [ ! -e /dev/fuse ] || [ ! -x "${BIN}/lxr_mount.exe" ]; then
  skip "Linux with /dev/fuse"
fi
if [ "$(id -u)" -ne 0 ] && ! grep -qsx 'user_allow_other' /etc/fuse.conf; then
  skip "user_allow_other in /etc/fuse.conf, or to run as root"
fi

WORK="$(mktemp -d)"
P=
SRV=
. "${HERE}/keys.sh" || exit 1
lxr_keys_setup
cleanup() {
  lxr_keys_cleanup
  mountpoint -q "${WORK}/mnt" && fusermount3 -u "${WORK}/mnt"
  [ -n "${P}" ] && kill "${P}" 2> /dev/null
  [ -n "${SRV}" ] && kill "${SRV}" 2> /dev/null
  chmod -R u+w "${WORK}" 2> /dev/null
  rm -rf "${WORK}"
}
trap cleanup EXIT
cd "${WORK}"

MYID=mounttest
NFAIL=0

check() {
  local desc=$1; shift
  if "$@"; then echo "  ok    ${desc}"; else
    echo "  FAIL  ${desc}"; NFAIL=$((NFAIL + 1))
    [ -s mount.log ] && tail -n 5 mount.log | sed 's/^/        | /'
  fi
}

backup() { lxr_keyring_init "${BIN}" db "${MYID}"; "${BIN}/lxr_backup.exe" -x chunks -d db -n 16 -i "${MYID}" "$@" > backup.log 2>&1; }
# starts a mount on mnt; fails if it does not come up
start() {
  "${BIN}/lxr_mount.exe" -d db -i "${MYID}" "$@" mnt > mount.log 2>&1 &
  P=$!
  for _ in $(seq 100); do
    mountpoint -q mnt && return 0
    kill -0 "${P}" 2> /dev/null || break
    sleep 0.1
  done
  return 1
}
# ends the mount with SIGTERM, as a container runtime does
stop() { kill -TERM "${P}" && wait "${P}" && ! mountpoint -q mnt; }
io_error() { ! cat "$1" > /dev/null 2> err.log && grep -q "Input/output error" err.log; }

# same names, types, permissions, owners, sizes, targets and modification times
# (to 2 microseconds: they are stored from a float)
same_attributes() {
  python3 -I - "$1" "$2" <<'EOF'
import os, stat, sys
def tree(root):
    for d, dirs, files in os.walk(root):
        for n in dirs + files:
            p = os.path.join(d, n)
            s = os.lstat(p)
            yield os.path.relpath(p, root), (s.st_mode, s.st_uid, s.st_gid,
                0 if stat.S_ISDIR(s.st_mode) else s.st_size,
                os.readlink(p) if stat.S_ISLNK(s.st_mode) else ""), s.st_mtime
a = {n: (x, t) for n, x, t in tree(sys.argv[1])}
b = {n: (x, t) for n, x, t in tree(sys.argv[2])}
bad = sorted(set(a) ^ set(b)) + [n for n in a if n in b and (a[n][0] != b[n][0] or abs(a[n][1] - b[n][1]) > 2e-6)]
for n in bad[:10]:
    print("differs:", n, a.get(n), b.get(n))
sys.exit(1 if bad else 0)
EOF
}

# many reads at random positions
random_reads() {
  python3 -I - "$1" "$2" <<'EOF'
import os, random, sys
a, b = (os.open(p, os.O_RDONLY) for p in sys.argv[1:])
size = os.fstat(a).st_size
random.seed(int.from_bytes(os.urandom(4), "big"))
for _ in range(300):
    off, n = random.randrange(size + 1000), random.randrange(1, 300000)
    if os.pread(a, n, off) != os.pread(b, n, off):
        sys.exit("differs at %d, %d bytes" % (off, n))
EOF
}

mkdir -p src/sub/deep src/emptydir src/many mnt
head -c 9000000 /dev/urandom > src/big          # more than two assemblies
head -c 100000 /dev/zero > src/sub/zeros
echo hello > src/sub/deep/hello
: > src/empty
echo private > src/sub/private && chmod 600 src/sub/private
chmod 750 src/sub
echo x > "src/sub/a name with spaces and ümlaut"
ln -s sub/deep/hello src/link
ln -s nowhere src/dangling
for i in $(seq 500); do echo "$i" > "src/many/a_file_with_a_rather_long_name_$i"; done
touch -d "2020-02-03 04:05:06.123456" src/big src/sub/private src/sub/deep

echo "lxr_mount"
check "backup" backup -D src -R
check "mount" start -x chunks
check "read-only, permissions checked by the kernel" grep -qE "${WORK}/mnt fuse[^ ]* ro,.*default_permissions" /proc/mounts
check "random reads" random_reads src/big mnt/src/big
check "same content" diff -r --no-dereference src mnt/src
check "same attributes" same_attributes src mnt/src
check "no writing" test "$( (echo x > mnt/src/empty) 2>&1 | grep -c 'Read-only file system')" -eq 1
check "no creating" test "$( (: > mnt/src/new) 2>&1 | grep -c 'Read-only file system')" -eq 1
check "unknown name" test ! -e mnt/src/nothing
for i in 1 2 3 4; do (cmp src/big mnt/src/big && diff -r --no-dereference src/many mnt/src/many) & eval "R$i=\$!"; done
check "four readers at once" eval 'wait ${R1} && wait ${R2} && wait ${R3} && wait ${R4}'
check "SIGTERM unmounts, exit code 0" stop

check "mount again" start -x chunks --cache 1
check "same content with one cached assembly" cmp src/big mnt/src/big
check "fusermount3 -u" fusermount3 -u mnt
check "ends it, exit code 0" wait "${P}"

echo "snapshots"
FIRST=$(git --git-dir=db/.git for-each-ref --format='%(refname:short)' "refs/heads/snapshot/${MYID}" | head -n1)
cp -a src/sub/deep/hello hello.first
check "mount latest" start -x chunks
echo changed > src/sub/deep/hello && rm src/empty
check "backup while mounted" backup -D src -R
check "the mount does not change" cmp hello.first mnt/src/sub/deep/hello
check "stop" stop
check "mount latest again" start -x chunks
check "new content" cmp src/sub/deep/hello mnt/src/sub/deep/hello
check "without the deleted file" test ! -e mnt/src/empty
check "stop" stop
check "mount the first snapshot" start -x chunks --snapshot "${FIRST}"
check "former content" cmp hello.first mnt/src/sub/deep/hello
check "with the file deleted later" test -f mnt/src/empty
check "stop" stop

echo "subdirectory"
check "mount --subpath" start -x chunks --subpath src/sub
check "its content only" diff -r --no-dereference src/sub mnt
check "with its attributes" same_attributes src/sub mnt
check "and those of its top" test "$(stat -c %a mnt)" = 750
check "stop" stop
usage() { "${BIN}/lxr_mount.exe" -x chunks -d db -i "${MYID}" "$@" mnt > mount.log 2>&1; test $? -eq 2; }
check "a file is not a subdirectory" usage --subpath src/big
check "'..' is refused" usage --subpath ../src
check "unknown snapshot" usage --snapshot nope

echo "missing and damaged chunks"
mv chunks chunks.away
check "mount without chunks" start -x chunks
check "listing works without them" test -f mnt/src/big
check "reading is an I/O error" io_error mnt/src/big
mv chunks.away chunks
check "chunks are back: no new mount needed" cmp src/big mnt/src/big
check "stop" stop
cp -R chunks chunks.bad
find chunks.bad -name '*.lxr' -exec sh -c 'printf "damaged!" | dd of="$1" bs=1 seek=1000 conv=notrunc 2> /dev/null' sh {} \;
check "mount with damaged chunks" start -x chunks.bad
check "reading is an I/O error" io_error mnt/src/big
check "stop" stop

echo "read-only database"
cp -a db db.ro && chmod -R a-w db.ro
check "mount" start -x chunks -d db.ro
check "same content" cmp src/big mnt/src/big
check "stop" stop

echo "chunks from sinks"
AIDS=$("${BIN}/lxr_relfiles.exe" -d db -i "${MYID}" src/big | tail -n +2 | cut -d, -f6 | tr -d '"' | sort -u)
check "the large file spans several assemblies" test "$(echo "${AIDS}" | wc -l)" -ge 3
mkdir -p s3root
python3 -I "${HERE}/servers/s3.py" s3root > s3port 2> s3server.log &
SRV=$!
for _ in $(seq 100); do [ -s s3port ] && break; sleep 0.1; done
s3() { echo '{ "type": "S3", "name": "'"$1"'", "credentials": { "access-key": "x", "secret-key": "y" }, "access": { "bucket": "b", "prefix": "'"$1"'", "host": "127.0.0.1", "port": "'"$(cat s3port)"'", "protocol": "http" } }'; }
# relative paths: the mount must not change its working directory
echo '{ "sinks": [ '"$(s3 t1)"', '"$(s3 t2)"' ] }' > sinks.json && chmod 600 sinks.json
put() { for a in ${AIDS}; do "${BIN}/lxr_distribute.exe" -a "$a" -i "${MYID}" -d PUT -D db -x chunks -c sinks.json 16 16 > put.log 2>&1 || return 1; done; }
check "distribute to two S3 sinks" put
check "mount with an empty chunk directory" start -x cache --sources sinks.json
check "same content" cmp src/big mnt/src/big
check "the chunks were fetched" test "$(find cache -name '*.lxr' | wc -l)" -ge 48
check "stop" stop
mv s3root s3root.away && mkdir s3root
check "mount while the sinks have nothing" start -x cache2 --sources sinks.json
check "reading is an I/O error" io_error mnt/src/big
rmdir s3root 2> /dev/null || rm -rf s3root; mv s3root.away s3root
check "the sinks are asked again" cmp src/big mnt/src/big
check "stop" stop

if [ "${NFAIL}" -gt 0 ]; then
  echo "${NFAIL} mount test(s) failed"
  exit 1
fi
echo "all mount tests passed"
