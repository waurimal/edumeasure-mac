#!/bin/bash
# Build the EduMeasure .jmo on a Mac.  Usage: bash build_mac.sh <source folder> [output folder]
# Needs: /Applications/jamovi.app and R (https://cran.r-project.org). Builds for this Mac's chip and that jamovi's R only.
set -euo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"
SRC="$(cd "${1:?source folder}" && pwd)"
OUT="${2:-$PWD}"; mkdir -p "$OUT"; OUT="$(cd "$OUT" && pwd)"
APP="${JAMOVI_APP:-/Applications/jamovi.app}"
[ -x "$APP/Contents/MacOS/jamovi" ] || { echo "jamovi not found: $APP"; exit 1; }

WORK="$(mktemp -d)/edmeasure"
cp -R "$SRC" "$WORK"
rm -f "$WORK"/R/*.h.R "$WORK"/*.jmo
rm -rf "$WORK/build" "$WORK/temp"

LOG="$(mktemp)"
fail() { echo "::error title=EduMeasure::$1 $(tail -40 "$LOG" | tr '\n' '|' | cut -c1-3500)"; exit 1; }
Rscript -e 'options(timeout=900); if (!requireNamespace("jmvtools", quietly=TRUE)) install.packages("jmvtools", type="source", repos=c("https://repo.jamovi.org","https://cloud.r-project.org"))' >"$LOG" 2>&1 || fail "jmvtools install failed"
JMC="$(Rscript -e 'cat(system.file("node_modules/jamovi-compiler/index.js", package="jmvtools"))')"
[ -f "$JMC" ] || fail "jmvtools not installed"
# The node bundled with jmvtools is Apple-silicon only; on Intel use the installed node (https://nodejs.org)
NODE="$(Rscript -e 'cat(node::node())')"
"$NODE" --version >/dev/null 2>&1 || NODE="$(command -v node)" || fail "node not found (install from nodejs.org)"
cd "$WORK"
"$NODE" "$JMC" --build . --home "$APP" >"$LOG" 2>&1 || fail "build failed"
cat "$LOG"

JMO="$(ls "$WORK"/*.jmo | head -1)" || { echo "BUILD_FAILED"; exit 1; }
YAML="$(unzip -p "$JMO" '*/jamovi.yaml')"
VER="$(echo "$YAML" | sed -n "s/^version: *//p" | tr -d "'\"")"
RV="$(echo "$YAML" | sed -n "s/^rVersion: *//p" | tr -d "'\"")"
echo "version=$VER  rVersion=$RV"

# Every compiled file must be for this chip and must not point to an R installed outside jamovi
CHK="$(mktemp -d)"; unzip -q "$JMO" -d "$CHK"
N=0; BAD=0
while IFS= read -r f; do
  N=$((N+1))
  lipo -archs "$f" | grep -qw "$(uname -m)" || { echo "::warning title=EduMeasure::wrong chip $(basename "$f")"; BAD=1; }
  if otool -L "$f" | tail -n +2 | grep -E '/Library/Frameworks/R.framework|/usr/local/|/opt/'; then echo "::warning title=EduMeasure::outside path $(basename "$f") $(otool -L "$f" | grep -E "/Library/Frameworks/R.framework|/usr/local/|/opt/" | tr "\n" "|")"; BAD=1; fi
done < <(find "$CHK" -name '*.so')
echo "compiled files: $N"
[ "$N" -gt 0 ] && [ "$BAD" -eq 0 ] || { echo "::error title=EduMeasure::compiled file check failed (files $N)"; exit 1; }

# Try some textbook examples with jamovi's own R (a failure here is reported, not fatal: test in jamovi itself)
FW="$APP/Contents/Frameworks/R.framework/Versions/Current/Resources"
R_HOME="$FW" DYLD_FALLBACK_LIBRARY_PATH="$FW/lib" "$FW/bin/R" --vanilla --slave -f "$HERE/smoke.R" --args "$CHK/edmeasure/R" "$SRC/data" "$APP/Contents" >"$LOG" 2>&1 || true
if grep -q SMOKE_OK "$LOG"; then echo "::notice title=EduMeasure $VER R$RV::$(grep SMOKE "$LOG")"
else echo "::warning title=EduMeasure $VER R$RV::smoke test: $(tail -15 "$LOG" | tr '\n' '|' | cut -c1-2500)"; fi
cp "$JMO" "$OUT/EduMeasure_${VER}_macos_R${RV}.jmo"
echo "BUILD_OK $OUT/EduMeasure_${VER}_macos_R${RV}.jmo"
