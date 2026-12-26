#!/usr/bin/env bash
# deploy.sh - put the committed site on the server, and keep the last release for rollback.
#
# Usage: deploy/deploy.sh [--stage | --activate | --rollback] [HOST]
#   (none)      build, test and switch
#   --stage     build and test only
#   --activate  switch to the staged release
#   --rollback  switch back to the previous release
#
# First time on a server, run deploy/setup.sh. This script never edits Caddy.
set -euo pipefail
cd "$(dirname "$0")/.."
mode=--deploy
case "${1:-}" in --stage|--activate|--rollback) mode=$1; shift ;; esac
host=${1:-tfs.is}
base=/opt/paren-site
remote=(ssh -o BatchMode=yes "$host")
dest=
if [[ $mode == --deploy || $mode == --stage ]]; then
  test -z "$(git status --porcelain)" || { echo "Commit your changes before deploying." >&2; exit 1; }
  ./deps.sh
  rev=$(git rev-parse HEAD)
  dest=$("${remote[@]}" "mktemp -d $base/releases/${rev:0:12}.XXXXXXXX")
  [[ $dest =~ ^/opt/paren-site/releases/[0-9a-f]{12}\.[[:alnum:]]+$ ]]
  git archive "$rev" | gzip | "${remote[@]}" "tar -xzf - -C '$dest'"
  for name in Fluxion kairos; do
    git -C "deps/$name" archive --prefix="deps/$name/" HEAD | gzip | "${remote[@]}" "tar -xzf - -C '$dest'"
  done
fi

"${remote[@]}" "bash -seu -- '$mode' '$dest'" <<'REMOTE'
set -o pipefail
base=/opt/paren-site
mode=$1
dest=$2
exec 9>>"$base/deploy.lock"
flock -n 9 || { echo "Another deployment is running." >&2; exit 1; }
link() { ln -s "$1" "$base/.$2.$$"; mv -Tf "$base/.$2.$$" "$base/$2"; }
as_site=(setpriv --reuid=paren-site --regid=paren-site --init-groups)
ready() {
  for _ in {1..60}; do
    if curl -fs --max-time 3 "http://127.0.0.1:$1/" | grep -q "real-world" &&
       curl -fs --max-time 3 -o /dev/null "http://127.0.0.1:$1/static/site.css" &&
       curl -fs --max-time 3 -o /dev/null "http://127.0.0.1:$1/contact"; then return 0; fi
    sleep .5
  done
  return 1
}

case $mode in
  --activate) dest=$(readlink "$base/staged") ;;
  --rollback) dest=$(readlink "$base/previous") ;;
  *)
    chmod 755 "$dest"
    cd "$dest"
    install -d -o paren-site -g paren-site -m 700 "$base/build"
    if ! "${as_site[@]}" env HOME="$base/build" XDG_CACHE_HOME="$base/build/cache" QUICKLISP_SETUP=/nonexistent \
        CL_SOURCE_REGISTRY="$dest/deps/Fluxion/:$dest/deps/kairos/:$base/deps//:" \
        PAREN_SITE_BUILD="$base/build/server.$$" ./serve > "$base/build.log" 2>&1; then
      grep -m 12 -Ei 'unhandled|not found|error:|missing' "$base/build.log" >&2 || true
      echo "The build failed. See $base/build.log on the server." >&2
      exit 1
    fi
    install -o root -g root -m 755 "$base/build/server.$$" server
    rm -f "$base/build/server.$$"
    ;;
esac
test -x "$dest/server"

# Run it beside the live one, with throwaway data and no email, before switching.
cd "$dest"
trial=$(mktemp -d)
chown paren-site:paren-site "$trial"
# Launch setpriv directly so $! tracks the server, not a function subshell.
"${as_site[@]}" env PORT=25312 PAREN_SITE_DATA="$trial/" ./server 9>&- > "$trial.log" 2>&1 &
pid=$!
trap 'kill "$pid" 2>/dev/null || true; wait "$pid" 2>/dev/null || true; rm -rf "$trial" "$trial.log"' EXIT
ready 25312 || { tail -20 "$trial.log" >&2; echo "The new release did not start." >&2; exit 1; }
test "$(readlink "/proc/$pid/exe")" = "$dest/server" || { echo "Wrong trial process." >&2; exit 1; }
echo "Tested $(basename "$dest")"
if [[ $mode == --stage ]]; then link "$dest" staged; exit 0; fi

old=$(readlink "$base/current" || true)
link "$dest" current
if systemctl restart paren-site && ready 5312; then
  if [[ -n $old && $old != "$dest" ]]; then link "$old" previous; fi
  echo "Serving $(basename "$dest")"
else
  journalctl -u paren-site --no-pager -n 15 >&2
  if [[ -n $old ]]; then link "$old" current; systemctl restart paren-site; echo "Went back to $(basename "$old")." >&2; fi
  exit 1
fi
# Keep the five newest releases, and never remove one that is in use.
for release in $(ls -1dt "$base"/releases/* | tail -n +6); do
  case "$release" in "$(readlink "$base/current")"|"$(readlink "$base/previous" || true)"|"$(readlink "$base/staged" || true)") ;; *) rm -rf "$release" ;; esac
done
REMOTE
