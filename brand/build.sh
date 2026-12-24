#!/bin/bash
# build.sh - redraw the logo and artwork, then render the PNG icons and social card.
# Needs Python with fonttools, brotli and Pillow, and Chrome or Chromium (set CHROME if it is not found).
set -euo pipefail
cd "$(dirname "$0")"
python3 logo.py
python3 art.py
rm -rf __pycache__
OUT=../static/brand
CHROME="${CHROME:-$(command -v google-chrome chromium chromium-browser | head -1 || true)}"
[ -n "$CHROME" ] || CHROME="/mnt/c/Program Files/Google/Chrome/Application/chrome.exe"
case "$CHROME" in
  *.exe) DIR="$(wslpath "$(cmd.exe /c 'echo %TEMP%' 2>/dev/null | tr -d '\r')")/paren-brand-$$"; mkdir -p "$DIR"; path() { wslpath -w "$1"; }; url() { echo "file:///$(wslpath -m "$1")"; } ;;
  *) DIR="$(mktemp -d)"; path() { echo "$1"; }; url() { echo "file://$1"; } ;;
esac
trap 'rm -rf "$DIR" 2>/dev/null || true' EXIT
cp -r $OUT ../static/fonts "$DIR/"
# shot OUTPUT WIDTH HEIGHT HTML
shot() {
  printf '%s' "$4" > "$DIR/page.html"
  timeout 60 "$CHROME" --headless=new --disable-gpu --hide-scrollbars --no-first-run --user-data-dir="$(path "$DIR")/profile" \
    --default-background-color=00000000 --window-size="$2,$3" --timeout=1500 --screenshot="$(path "$DIR")/shot.png" "$(url "$DIR/page.html")" >/dev/null 2>&1 || true
  mv "$DIR/shot.png" "$1"
}
image() { echo "<body style='margin:0'><img src='brand/$1' width='$2' height='$3' style='display:block'>"; }
shot $OUT/icon-512.png 512 512 "$(image icon.svg 512 512)"
shot $OUT/wordmark-light.png 1748 480 "$(image wordmark-light.svg 1748 480)"
shot $OUT/wordmark-dark.png 1748 480 "$(image wordmark-dark.svg 1748 480)"
shot $OUT/social.png 1280 640 "$(cat social.html)"
python3 - $OUT <<'PY'
import sys
from PIL import Image
out = sys.argv[1]
flat = Image.new("RGBA", (512, 512), "#101923")
flat.alpha_composite(Image.open(f"{out}/icon-512.png").convert("RGBA"))
flat.convert("RGB").resize((180, 180), Image.LANCZOS).save(f"{out}/apple-touch-icon.png", optimize=True)
Image.open(f"{out}/social.png").convert("RGB").save(f"{out}/social.png", optimize=True)
PY
