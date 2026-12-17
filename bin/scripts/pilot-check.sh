#!/usr/bin/env bash
# Checks HAMR's SysML test models with the OMG SysML v2 pilot implementation: every model directory under
# jvm/src/test/resources/models (with INSPECTA-models, cloned there if missing) is loaded with the
# pilot's standard library and the AADL libraries and validated, and any error fails the check. HAMR's
# new front end follows the pilot, so a model the pilot rejects has to be fixed (see hamr-sysml's
# doc/SysmlResolver-design.md, D6). GUMBO blocks are only text to the pilot, so GUMBO is not checked.
#
# usage: bin/scripts/pilot-check.sh [model dir ...]   (default: all model directories)
# environment: PILOT_CHECK_CACHE  where the pilot and the AADL libraries are kept (default ~/.cache/hamr-pilot-check)
#              JOBS               how many models are checked at once (default: the number of processors)
#              JAVA_HOME          a Java 21 or later (default: java on the PATH)
set -euo pipefail

PILOT_RELEASE=2026-10        # https://github.com/Systems-Modeling/SysML-v2-Pilot-Implementation/releases
PILOT_KERNEL=0.64.0          # the version of that release's jupyter-sysml-kernel
AADL_LIB=https://github.com/santoslab/sysml-aadl-libraries.git
AADL_LIB_COMMIT=270b1a16ed4da89662daa4c6dea9a07b0eb25e11
INSPECTA=https://github.com/loonwerks/INSPECTA-models.git

# Model directories not checked (paths relative to the models directory, or prefixes ending with /):
SKIP=(
  "INSPECTA-models/AGREE-SysMLv2/"   # AGREE models, not HAMR input
  "GumboC/sysml"                     # line 18 types a field by an enumeration as a part; to be fixed
)

HOME_DIR=$(cd "$(dirname "$0")/../.." && pwd)
MODELS="$HOME_DIR/jvm/src/test/resources/models"
CACHE="${PILOT_CHECK_CACHE:-$HOME/.cache/hamr-pilot-check}/$PILOT_RELEASE"
JAVA_BIN=${JAVA_HOME:+$JAVA_HOME/bin/}
JAR="$CACHE/sysml/jupyter-sysml-kernel-$PILOT_KERNEL-all.jar"
LIBRARY="$CACHE/sysml/sysml.library"
AADL="$CACHE/sysml-aadl-libraries"
CLASSES="$CACHE/classes"

# the pilot, once per release
if [ ! -f "$JAR" ]; then
  mkdir -p "$CACHE"
  zip="$CACHE/kernel.zip"
  echo "Downloading the pilot, release $PILOT_RELEASE ..."
  curl -fsSL -o "$zip" "https://github.com/Systems-Modeling/SysML-v2-Pilot-Implementation/releases/download/$PILOT_RELEASE/jupyter-sysml-kernel-$PILOT_KERNEL.zip"
  unzip -q -o "$zip" -d "$CACHE"
  rm "$zip"
fi

# the AADL libraries, at a fixed commit
if [ "$(git -C "$AADL" rev-parse HEAD 2>/dev/null)" != "$AADL_LIB_COMMIT" ]; then
  rm -rf "$AADL"
  git clone -q "$AADL_LIB" "$AADL"
  git -C "$AADL" checkout -q "$AADL_LIB_COMMIT"
fi

if [ ! -d "$MODELS/INSPECTA-models" ]; then
  echo "Cloning INSPECTA-models ..."
  git clone -q "$INSPECTA" "$MODELS/INSPECTA-models"
fi

mkdir -p "$CLASSES"
if [ ! -f "$CLASSES/PilotCheck.class" ] || [ "$HOME_DIR/bin/scripts/PilotCheck.java" -nt "$CLASSES/PilotCheck.class" ]; then
  "${JAVA_BIN}javac" -nowarn -cp "$JAR" -d "$CLASSES" "$HOME_DIR/bin/scripts/PilotCheck.java"
fi

# the model directories: those that hold .sysml files, without the ones inside another, or in a copy of the
# AADL library
if [ $# -gt 0 ]; then
  dirs=$(for d in "$@"; do (cd "$d" && pwd); done)
else
  dirs=$(find "$MODELS" -name '*.sysml' -not -path '*/aadl.library/*' -not -path '*/sysml-aadl-libraries/*' \
           -not -path '*/.git/*' -exec dirname {} \; | sort -u |
         awk '{ if (kept == "" || index($0 "/", kept "/") != 1) { print; kept = $0 } }')
fi

LOGS=$(mktemp -d)
IFS=$'\n'
checked=()
skipped=()
for d in $dirs; do
  rel=${d#"$MODELS/"}
  skip=
  for s in "${SKIP[@]}"; do
    case "$s" in
      */) [[ "$rel/" == "$s"* ]] && skip=1 ;;
      *) [[ "$rel" == "$s" ]] && skip=1 ;;
    esac
  done
  if [ -n "$skip" ]; then skipped+=("$rel"); else checked+=("$d"); fi
done

echo "Checking ${#checked[@]} model directories with the pilot (release $PILOT_RELEASE); skipping ${#skipped[@]}"
export JAVA_BIN JAR CLASSES LIBRARY AADL LOGS MODELS
check_one() {
  local d="$1" log
  log="$LOGS/$(echo "${d#"$MODELS/"}" | tr / _).log"
  if "${JAVA_BIN}java" -Xss4m -cp "$CLASSES:$JAR" PilotCheck "$LIBRARY" "$AADL" "$d" > "$log" 2>&1; then
    echo ok > "$log.status"
  else
    echo failed > "$log.status"
  fi
}
export -f check_one
printf '%s\0' "${checked[@]}" | xargs -0 -n 1 -P "${JOBS:-$(getconf _NPROCESSORS_ONLN)}" bash -c 'check_one "$1"' _ || true

failed=0
for d in "${checked[@]}"; do
  rel=${d#"$MODELS/"}
  log="$LOGS/$(echo "$rel" | tr / _).log"
  if [ "$(cat "$log.status" 2>/dev/null)" = ok ]; then
    echo "ok      $rel"
  else
    failed=$((failed + 1))
    echo "FAILED  $rel"
    grep -E '^  error:|Exception' "$log" || tail -5 "$log" || true
  fi
done
for s in "${skipped[@]}"; do echo "skipped $s"; done
rm -rf "$LOGS"

if [ $failed -gt 0 ]; then
  echo "$failed of ${#checked[@]} model directories have errors in the pilot"
  exit 1
fi
echo "All ${#checked[@]} model directories pass the pilot"
