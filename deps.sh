#!/usr/bin/env bash
# deps.sh - fetch the revisions of Fluxion and Kairos this site is tested with.
set -euo pipefail
cd "$(dirname "$0")"
get() {
  [ -d "deps/$1/.git" ] || git clone -q "https://github.com/parenworks/$1" "deps/$1"
  git -C "deps/$1" cat-file -e "$2^{commit}" 2>/dev/null || git -C "deps/$1" fetch -q "https://github.com/parenworks/$1" "$2"
  git -C "deps/$1" checkout -q --detach "$2"
}
get Fluxion 52332a7a941151331af697c37d58ff4cebf6663a
get kairos c5346fd12504a8cba48db736c796a30891e798ef
