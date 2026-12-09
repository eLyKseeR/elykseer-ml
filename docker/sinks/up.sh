#!/usr/bin/env bash
# Starts the servers of compose.yaml. Their config files are copied in, not mounted:
# a bind mount needs the daemon to see the files of this client, which it does not in CI
# (job container with the socket of the host).
set -eu
HERE="$(cd "$(dirname "$0")" && pwd)"
C="docker compose -f ${HERE}/compose.yaml"
${C} create webdav sftp imap s3
${C} cp "${HERE}/httpd.conf" webdav:/usr/local/apache2/conf/lxr.conf
${C} cp "${HERE}/htpasswd" webdav:/usr/local/apache2/conf/htpasswd
${C} cp "${HERE}/dovecot.conf" imap:/etc/dovecot/conf.d/lxr.conf
${C} up -d --wait --wait-timeout 120 webdav sftp imap s3
