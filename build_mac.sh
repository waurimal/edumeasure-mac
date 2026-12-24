#!/bin/bash
# Build the EduMeasure .jmo on a Mac.  Usage: bash build_mac.sh <source folder> [output folder]
# Needs: /Applications/jamovi.app and R (https://cran.r-project.org). Builds for this Mac's chip and that jamovi's R only.
set -euo pipefail
SRC="$(cd "${1:?source folder}" && pwd)"
OUT="${2:-$PWD}"; mkdir -p "$OUT"; OUT="$(cd "$OUT" && pwd)"
APP="${JAMOVI_APP:-/Applications/jamovi.app}"
[ -x "$APP/Contents/MacOS/jamovi" ] || { echo "jamovi not found: $APP"; exit 1; }

WORK="$(mktemp -d)/edmeasure"
cp -R "$SRC" "$WORK"
rm -f "$WORK"/R/*.h.R "$WORK"/*.jmo
rm -rf "$WORK/build" "$WORK/temp"

Rscript -e 'if (!requireNamespace("jmvtools", quietly=TRUE)) install.packages("jmvtools", repos=c("https://repo.jamovi.org","https://cloud.r-project.org"))'
cd "$WORK"
Rscript -e "jmvtools::install(home='$APP')"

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
  lipo -archs "$f" | grep -qw "$(uname -m)" || { echo "WRONG ARCH $f"; BAD=1; }
  if otool -L "$f" | tail -n +2 | grep -E '/Library/Frameworks/R.framework|/usr/local/|/opt/'; then echo "OUTSIDE PATH $f"; BAD=1; fi
done < <(find "$CHK" -name '*.so')
echo "compiled files: $N"
[ "$N" -gt 0 ] && [ "$BAD" -eq 0 ] || { echo "CHECK_FAILED"; exit 1; }
cp "$JMO" "$OUT/EduMeasure_${VER}_macos_R${RV}.jmo"
echo "BUILD_OK $OUT/EduMeasure_${VER}_macos_R${RV}.jmo"
