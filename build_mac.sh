#!/bin/bash
# Build the EduCausal .jmo on a Mac.  Usage: bash build_mac.sh <source folder> [output folder]
# Needs: /Applications/jamovi.app and R (https://cran.r-project.org). Builds for this Mac's chip and that jamovi's R only.
set -euo pipefail
HERE="$(cd "$(dirname "$0")" && pwd)"
SRC="$(cd "${1:?source folder}" && pwd)"
OUT="${2:-$PWD}"; mkdir -p "$OUT"; OUT="$(cd "$OUT" && pwd)"
APP="${JAMOVI_APP:-/Applications/jamovi.app}"
[ -x "$APP/Contents/MacOS/jamovi" ] || { echo "jamovi not found: $APP"; exit 1; }

WORK="$(mktemp -d)/educausal"
cp -R "$SRC" "$WORK"
rm -f "$WORK"/R/*.h.R "$WORK"/*.jmo
rm -rf "$WORK/build" "$WORK/temp"

LOG="$(mktemp)"
fail() { echo "::error title=EduCausal::$1 $(tail -40 "$LOG" | tr '\n' '|' | cut -c1-3500)"; exit 1; }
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

# A binary that calls OpenMP without linking to it cannot be loaded (Posit's MatchIt 4.7.2 for Intel, R 4.6).
FW="$APP/Contents/Frameworks/R.framework/Versions/Current/Resources"
no_omp() { nm -u "$1" | grep -q '___kmpc_' && ! otool -L "$1" | grep -q libomp; }
MI="$CHK/educausal/R/MatchIt"
if no_omp "$MI/libs/MatchIt.so"; then
  # Rebuild the same version from its source, without OpenMP (as in CRAN's own binaries)
  V="$(sed -n 's/^Version: *//p' "$MI/DESCRIPTION")"; S="$(mktemp -d)"
  get() { curl -fsSL --retry 3 "https://cloud.r-project.org/src/contrib/Archive/$1/$1_$2.tar.gz" -o "$S/$1.tgz" 2>/dev/null || curl -fsSL --retry 3 "https://cloud.r-project.org/src/contrib/$1_$2.tar.gz" -o "$S/$1.tgz"; tar xzf "$S/$1.tgz" -C "$S"; }
  get MatchIt "$V"; get RcppProgress 0.4.2
  RCPP="$(find "$CHK" "$APP/Contents" -path '*/Rcpp/include/Rcpp.h' 2>/dev/null | head -1)"
  [ -f "$FW/include/R.h" ] && [ -n "$RCPP" ] || { echo "::error title=EduCausal::R or Rcpp headers not found in jamovi (R.h: $(ls "$FW/include" 2>&1 | head -3 | tr '\n' ' '), Rcpp: $RCPP)"; exit 1; }
  clang++ -arch "$(uname -m)" -mmacosx-version-min=11.0 -std=gnu++17 -O2 -fPIC -DNDEBUG -I"$FW/include" -I"$(dirname "$RCPP")" -I"$S/RcppProgress/inst/include" \
    -bundle -undefined dynamic_lookup "$S"/MatchIt/src/*.cpp -o "$S/MatchIt.so" >"$LOG" 2>&1 || fail "MatchIt rebuild failed"
  cp "$S/MatchIt.so" "$MI/libs/MatchIt.so"
  (cd "$CHK" && zip -q "$JMO" educausal/R/MatchIt/libs/MatchIt.so)
  rm -rf "$CHK"; CHK="$(mktemp -d)"; unzip -q "$JMO" -d "$CHK"
  echo "::notice title=EduCausal::MatchIt $V rebuilt from source"
fi
N=0; BAD=0
while IFS= read -r f; do
  N=$((N+1))
  lipo -archs "$f" | grep -qw "$(uname -m)" || { echo "::warning title=EduCausal::wrong chip $(basename "$f")"; BAD=1; }
  if otool -L "$f" | tail -n +2 | grep -E '/Library/Frameworks/R.framework|/usr/local/|/opt/'; then echo "::warning title=EduCausal::outside path $(basename "$f") $(otool -L "$f" | grep -E "/Library/Frameworks/R.framework|/usr/local/|/opt/" | tr "\n" "|")"; BAD=1; fi
  if no_omp "$f"; then echo "::warning title=EduCausal::OpenMP not linked $(basename "$f")"; BAD=1; fi
done < <(find "$CHK" -name '*.so')
echo "compiled files: $N"
[ "$N" -gt 0 ] && [ "$BAD" -eq 0 ] || { echo "::error title=EduCausal::compiled file check failed (files $N)"; exit 1; }

# Try some textbook examples with jamovi's own R (a failure here fails the build)
R_HOME="$FW" DYLD_FALLBACK_LIBRARY_PATH="$FW/lib" "$FW/bin/R" --vanilla --slave -f "$HERE/smoke.R" --args "$CHK/educausal/R" "$SRC/data" "$APP/Contents" >"$LOG" 2>&1 || true
if grep -q SMOKE_OK "$LOG"; then echo "::notice title=EduCausal $VER R$RV::$(grep SMOKE "$LOG")"
else echo "::error title=EduCausal $VER R$RV::smoke test: $(tail -15 "$LOG" | tr '\n' '|' | cut -c1-2500)"; exit 1; fi
cp "$JMO" "$OUT/EduCausal_${VER}_macos_R${RV}.jmo"
echo "BUILD_OK $OUT/EduCausal_${VER}_macos_R${RV}.jmo"
