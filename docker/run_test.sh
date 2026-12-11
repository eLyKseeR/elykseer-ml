#!/usr/bin/env bash

set -e

MYID=test1

dd if=/dev/random of=test1M bs=1M count=1
dd if=/dev/random of=test4M bs=1M count=4
dd if=/dev/random of=test8M bs=1M count=8
md5sum test[148]M > md5sums
md5sum -c md5sums

# keys of the meta data: GnuPG keys of a test, in a home of its own (a real one: your keys, the
# recovery key offline)
export GNUPGHOME=$(mktemp -d /tmp/lxrk.XXXXXX)
for n in writer reader recovery; do
  gpg --batch --pinentry-mode loopback --passphrase '' --quick-gen-key $n default default never 2> /dev/null
done
fpr() { gpg --batch --with-colons --list-keys "=$1" 2> /dev/null | awk -F: '$1=="fpr"{print $10; exit}'; }
export LXR_SIGNER=$(fpr writer)
lxr_keyring init -d ${HOME}/elykseer.db -i $MYID --recipient $(fpr reader) --recipient $(fpr recovery)

lxr_backup -v -x ${HOME}/elykseer.chunks -d ${HOME}/elykseer.db -n 16 -i $MYID test1M test4M test8M
FHASH=$(lxr_filehash -f test1M -i ${MYID} | cut -d ' ' -f 2)

lxr_relfiles -d ${HOME}/elykseer.db -i $MYID test1M

rm -fv /tmp/test[148]M
lxr_restore -v -d ${HOME}/elykseer.db -x ${HOME}/elykseer.chunks -n 16 -o /tmp/ -i $MYID test1M test8M test4M

cd /tmp/
md5sum -c ${HOME}/md5sums
cd ${HOME}

echo
gpgconf --kill all
rm -rf ${GNUPGHOME}

echo "test succeeded."
