#!/usr/bin/env bash
# Runs a command on a copy of the sources in a Linux container that can mount
# FUSE file systems, e.g.:
#   bash test/linux.sh 'dune build && dune test'
# The sources are copied: nothing is written back into the working tree.
set -eu

[ $# -eq 1 ] || { echo "usage: $0 '<shell command>'" >&2; exit 2; }
cd "$(dirname "$0")/.."

# a toolchain image, plus libfuse3 (part of the base image from version 8 on)
BASE="${LXR_BASE:-ghcr.io/elykseer/elykseer-ml-base:7}"
IMAGE=lxr-mount-dev

docker build -q -t "${IMAGE}" - > /dev/null <<EOF
FROM ${BASE}
USER root
RUN apt-get update && apt-get install -y --no-install-recommends libfuse3-dev fuse3 && echo user_allow_other >> /etc/fuse.conf
USER coq
EOF

# tracked and new files, without ignored ones such as _build
git ls-files -z --cached --others --exclude-standard \
  | COPYFILE_DISABLE=1 tar --no-xattrs --null -T - -czf - \
  | docker run --rm -i --device /dev/fuse --cap-add SYS_ADMIN --security-opt apparmor:unconfined \
      "${IMAGE}" bash -c 'mkdir src && tar xzf - -C src && cd src && eval "$(opam env)" && bash -ec "$1"' bash "$1"
