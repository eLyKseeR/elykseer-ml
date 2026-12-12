# Keys for the tests of the tools: a GnuPG home of its own, with a writer (the signer
# of the keyrings), a reader and a recovery key. Source it:
#   . "$(dirname "$0")/keys.sh"; lxr_keys_setup
# LXR_SIGNER is set, so the tools find the signer. lxr_keys_cleanup removes it again.

lxr_keys_setup() {
  command -v gpg > /dev/null || { echo "gpg is needed for the tests of the tools" >&2; exit 1; }
  # short path: the socket of gpg-agent lies in it
  export GNUPGHOME="$(mktemp -d /tmp/lxrk.XXXXXX)"
  local n
  for n in writer reader recovery; do
    gpg --batch --pinentry-mode loopback --passphrase '' --quick-gen-key "$n" default default never > /dev/null 2>&1
  done
  local fpr
  for n in writer reader recovery; do
    fpr=$(gpg --batch --with-colons --list-keys "=$n" 2> /dev/null | awk -F: '$1=="fpr"{print $10; exit}')
    case $n in writer) export LXR_SIGNER=$fpr ;; reader) export LXR_READER=$fpr ;; recovery) export LXR_RECOVERY=$fpr ;; esac
  done
}

lxr_keys_cleanup() {
  [ -n "${GNUPGHOME:-}" ] && { gpgconf --kill all 2> /dev/null; rm -rf "${GNUPGHOME}"; }
  return 0
}

# lxr_keyring_init <bin dir> <database> <identity>: the keyring of an identity, unless it has one
lxr_keyring_init() {
  "$1/lxr_keyring.exe" show -d "$2" -i "$3" > /dev/null 2>&1 \
    || "$1/lxr_keyring.exe" init -d "$2" -i "$3" --recipient "${LXR_READER}" --recipient "${LXR_RECOVERY}" > /dev/null 2>&1
}
