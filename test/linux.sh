#!/usr/bin/env bash
# Runs a command on a copy of the sources in a Linux container that can mount
# FUSE file systems, e.g.:
#   bash test/linux.sh 'dune build && dune test'
# The sources are copied: nothing is written back into the working tree.
set -eu

[ $# -eq 1 ] || { echo "usage: $0 '<shell command>'" >&2; exit 2; }
cd "$(dirname "$0")/.."

# the toolchain image of CI
BASE="${LXR_BASE:-ghcr.io/elykseer/elykseer-ml-base:$(sed -n 's/^ARG BASE_VERSION=//p' docker/Dockerfile)}"

# in the container: unprivileged users need user_allow_other to mount; the
# sources and the command then run as the user of the image
inside='cd && mkdir src && tar xzf - -C src && cd src && eval "$(opam env)" && bash -ec "$1"'

# tracked and new files, without ignored ones such as _build
git ls-files -z --cached --others --exclude-standard \
  | COPYFILE_DISABLE=1 tar --no-xattrs --null -T - -czf - \
  | docker run --rm -i --user root --device /dev/fuse --cap-add SYS_ADMIN --security-opt apparmor:unconfined \
      "${BASE}" bash -c 'echo user_allow_other >> /etc/fuse.conf && HOME=/home/coq exec runuser -u coq -- bash -c "$1" bash "$2"' bash "${inside}" "$1"
