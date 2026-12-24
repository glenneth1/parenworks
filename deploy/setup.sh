#!/usr/bin/env bash
# setup.sh - prepare a server once: account, folders, Lisp libraries, mail login and service.
#
# Usage: deploy/setup.sh [HOST]
# Needs SBCL, and Quicklisp in /root with the libraries downloaded. Safe to run again.
set -euo pipefail
cd "$(dirname "$0")"
host=${1:-tfs.is}
scp -q paren-site.service "$host:/etc/systemd/system/paren-site.service"
ssh -o BatchMode=yes "$host" 'bash -seu' <<'REMOTE'
id paren-site >/dev/null 2>&1 || useradd --system --home-dir /nonexistent --shell /usr/sbin/nologin --user-group paren-site
install -d -m 755 /opt/paren-site /opt/paren-site/releases /opt/paren-site/deps
install -d -m 750 -g paren-site /etc/paren-site
if [ ! -f /etc/paren-site/smtp ] && [ -f /opt/parenworks/secrets/smtp-credentials ]; then
  install -m 640 -g paren-site /opt/parenworks/secrets/smtp-credentials /etc/paren-site/smtp
fi
# The project sites already hold every library except cl-smtp and what it needs.
[ -d /opt/kairos-site/deps ] && cp -rn /opt/kairos-site/deps/. /opt/paren-site/deps/
cp -rn /root/quicklisp/dists/quicklisp/software/cl-smtp-* /opt/paren-site/deps/
cp -rn /root/quicklisp/dists/quicklisp/software/{cl-frugal-uuid,cl-trivial-clock}-20260101-git /opt/paren-site/deps/
chown -R root:root /opt/paren-site/deps
chmod -R a+rX /opt/paren-site/deps
systemctl daemon-reload
echo "Ready. Next: deploy/deploy.sh"
REMOTE
