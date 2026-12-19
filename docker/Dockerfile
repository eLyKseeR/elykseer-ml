# syntax=docker/dockerfile:1
# run from within docker/:
#   docker buildx build --build-arg BASE_VERSION=10 --build-context elykseer-ml-git=../.git -t ghcr.io/elykseer/elykseer-ml:latest .
# the base image comes from Dockerfile.base

# bump BASE_VERSION when Dockerfile.base changes; CI builds ghcr.io/<repo>-base:<BASE_VERSION> if missing
ARG BASE_VERSION=10
ARG BASE_IMAGE=ghcr.io/elykseer/elykseer-ml-base:${BASE_VERSION}

FROM ${BASE_IMAGE} AS build-env

# toolchain, Boost/zlib, ml-cpp-* and elykseer-crypto come from the base image
COPY --chown=1000 . /home/coq/

# the repository's .git is passed in as a named build context:
#   docker buildx build --build-context elykseer-ml-git=../.git ...
# only a shallow clone of its HEAD commit goes into the final image: no other
# branches, reflogs, or remotes of the build machine
COPY --chown=1000 --from=elykseer-ml-git . /tmp/elykseer-ml.git
RUN HEAD=$(git --git-dir=/tmp/elykseer-ml.git rev-parse HEAD) \
 && git --git-dir=/tmp/elykseer-ml.git branch -f lxr-image "$HEAD" \
 && git clone -q --depth 1 --single-branch --branch lxr-image file:///tmp/elykseer-ml.git /tmp/src/elykseer-ml.git \
 && cd /tmp/src/elykseer-ml.git \
 && git checkout -q --detach && git branch -D -q lxr-image && git update-ref -d refs/remotes/origin/lxr-image \
 && git remote set-url origin https://github.com/eLyKseeR/elykseer-ml.git \
 && git remote set-branches origin '*' \
 && rm -rf /tmp/elykseer-ml.git

RUN tar cvzf /tmp/coq.home.tgz -C /home/coq --exclude ./prebuilt/\* --exclude ./.local/\* --exclude ./.opam/download-cache/\* .

###############################################################################

# pinned by version and digest, same as Dockerfile.base
FROM debian:trixie-20261104@sha256:9c6e381421d0f48d1b8133e573f33c185ee16cbf505eda9c4a8a4791b25ea8a6

# 
LABEL org.opencontainers.image.source=https://github.com/eLyKseeR/elykseer-ml
LABEL org.opencontainers.image.description="formally specified & verified implementation of eLyKseeR in Coq / OCaml"
LABEL org.opencontainers.image.licenses=GPL-3.0-or-later

RUN apt update && apt upgrade -y && apt install -y sudo opam bash git jq binutils texinfo less vim gettext sed curl pkg-config libgmp-dev libffi-dev libcurl4-gnutls-dev libfuse3-dev fuse3 gnupg nodejs time && apt autoremove -y

RUN addgroup --gid 1000 coq && adduser --disabled-password --uid 1000 --gid 1000 coq

COPY sudoers.coq /etc/sudoers.d/coq

COPY --chown=1000 --from=build-env /home/coq/.opam/lxr/bin/irmin /home/coq/.local/bin/irmin

COPY --chown=1000 --from=build-env /tmp/coq.home.tgz /tmp/

COPY --chown=1000 run_test.sh /home/coq/
COPY --chown=1000 setup.sh /home/coq/

USER coq

WORKDIR /home/coq

RUN tar xzf /tmp/coq.home.tgz && rm /tmp/coq.home.tgz

RUN echo 'eval $(opam env)' >> ~/.bashrc

RUN echo 'export PATH=$PATH:${HOME}/.local/bin' >> ~/.bashrc

COPY --chown=1000 --from=build-env /tmp/src/elykseer-ml.git /home/coq/elykseer-ml.git

WORKDIR /home/coq/elykseer-ml.git

# # install test dependencies (alcotest, qcheck, etc.) before building
# RUN eval $(opam env) && opam install -y alcotest alcotest-lwt qcheck qcheck-alcotest
# # property tests of the Rocq spec (theories/tests/quickchick.sh); coq-simple-io is vendored
# # in ext/ (no network to GitHub needed); QuickChick 2.1.1 does not build with mathcomp 2.6
# RUN eval $(opam env) && opam pin add -y -n coq-simple-io.1.11.0 ./ext/rocq-simple-io-1.11.0.tar.gz \
#  && opam install -y coq-quickchick.2.1.1 "rocq-mathcomp-ssreflect<2.6"

RUN eval $(opam env) && coq_makefile -f _CoqProject -o Makefile

# evaluate Coq files and extract code
RUN eval $(opam env) && make

# build libraries and executables with OCaml
RUN eval $(opam env) && dune build && dune install --prefix ${HOME}/.local

RUN strip -s ${HOME}/.local/bin/lxr_*

CMD ["bash"]
