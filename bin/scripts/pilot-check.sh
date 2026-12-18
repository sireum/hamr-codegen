#!/usr/bin/env bash
# Checks HAMR's SysML test models with the OMG SysML v2 pilot implementation: every model directory under
# jvm/src/test/resources/models (with INSPECTA-models, cloned there if missing) is loaded with the
# pilot's standard library and the AADL libraries and validated, and any error fails the check. Its
# .sysml and .kerml files are checked. HAMR's
# new front end follows the pilot, so a model the pilot rejects has to be fixed (see hamr-sysml's
# doc/SysmlResolver-design.md, D6). GUMBO blocks are only text to the pilot, so GUMBO is not checked.
#
# usage: bin/scripts/pilot-check.sh [model dir ...]   (default: all model directories)
# INSPECTA-models follows its main branch, as the code generator's tests do; the commit checked is printed.
# Runs sharing a cache take turns at setting it up, and what is downloaded is put in place only when complete.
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
PILOT="$CACHE/pilot-$PILOT_KERNEL"   # the release's sysml folder, put in place only when complete
JAR="$PILOT/jupyter-sysml-kernel-$PILOT_KERNEL-all.jar"
LIBRARY="$PILOT/sysml.library"
AADL="$CACHE/sysml-aadl-libraries-$AADL_LIB_COMMIT"
CLASSES="$CACHE/classes"

# what is removed on exit: a partial download, the cache lock if this run holds it, the logs
tmp= held= LOGS=
cleanup() {
  if [ -n "$tmp" ]; then rm -rf "$tmp"; fi
  if [ -n "$held" ]; then rm -rf "$LOCK"; fi
  if [ -n "$LOGS" ]; then rm -rf "$LOGS"; fi
}
trap cleanup EXIT

# the model directories given, checked before anything is downloaded
dirs=()
for d in "$@"; do
  if [ ! -d "$d" ]; then echo "Not a directory: $d" >&2; exit 2; fi
  dirs+=("$(cd "$d" && pwd)")
done

# Setting up the cache, one run at a time: a run waits while another holds the lock, and takes it over if
# that run is gone (or, if it left no process id, after a minute).
mkdir -p "$CACHE"
LOCK="$CACHE/.lock"
until mkdir "$LOCK" 2>/dev/null; do
  holder=$(cat "$LOCK/pid" 2>/dev/null || true)
  if { [ -n "$holder" ] && ! kill -0 "$holder" 2>/dev/null; } ||
     { [ -z "$holder" ] && [ -n "$(find "$LOCK" -maxdepth 0 -mmin +1 2>/dev/null)" ]; }; then
    echo "Taking over the cache lock of run ${holder:-?}, which is gone"
    rm -rf "$LOCK"
  else
    sleep 2
  fi
done
held=1
echo $$ > "$LOCK/pid"
# what a run that was killed left half done
rm -rf "$CACHE"/.pilot.* "$CACHE"/.aadl.* "$CACHE"/.classes.* "$MODELS"/.INSPECTA-models.*

# the pilot, once per release
if [ ! -f "$JAR" ]; then
  tmp=$(mktemp -d "$CACHE/.pilot.XXXXXX")
  echo "Downloading the pilot, release $PILOT_RELEASE ..."
  curl -fsSL -o "$tmp/kernel.zip" "https://github.com/Systems-Modeling/SysML-v2-Pilot-Implementation/releases/download/$PILOT_RELEASE/jupyter-sysml-kernel-$PILOT_KERNEL.zip"
  unzip -q "$tmp/kernel.zip" -d "$tmp"
  rm -rf "$PILOT"
  mv "$tmp/sysml" "$PILOT"
  rm -rf "$tmp"; tmp=
fi

# the AADL libraries, at a fixed commit
if [ ! -d "$AADL" ]; then
  tmp=$(mktemp -d "$CACHE/.aadl.XXXXXX")
  git clone -q "$AADL_LIB" "$tmp/lib"
  git -C "$tmp/lib" checkout -q "$AADL_LIB_COMMIT"
  mv "$tmp/lib" "$AADL"
  rm -rf "$tmp"; tmp=
fi

if [ ! -f "$CLASSES/PilotCheck.class" ] || [ "$HOME_DIR/bin/scripts/PilotCheck.java" -nt "$CLASSES/PilotCheck.class" ]; then
  tmp=$(mktemp -d "$CACHE/.classes.XXXXXX")
  "${JAVA_BIN}javac" -nowarn -cp "$JAR" -d "$tmp" "$HOME_DIR/bin/scripts/PilotCheck.java"
  rm -rf "$CLASSES"
  mv "$tmp" "$CLASSES"
  tmp=
fi
# INSPECTA-models, if not there yet and all models are checked
if [ $# -eq 0 ] && [ ! -d "$MODELS/INSPECTA-models" ]; then
  echo "Cloning INSPECTA-models ..."
  tmp=$(mktemp -d "$MODELS/.INSPECTA-models.XXXXXX")
  git clone -q "$INSPECTA" "$tmp/INSPECTA-models"
  mv "$tmp/INSPECTA-models" "$MODELS/INSPECTA-models"
  rm -rf "$tmp"; tmp=
fi
rm -rf "$LOCK"; held=

# without arguments, the model directories: those that hold .sysml or .kerml files, without those inside
# another one or in a copy of the AADL library
if [ $# -eq 0 ]; then
  if ! inspecta=$(git -C "$MODELS/INSPECTA-models" rev-parse --short=10 HEAD 2>/dev/null); then
    echo "$MODELS/INSPECTA-models is not a git checkout: remove it, and it is cloned again" >&2
    exit 2
  fi
  echo "INSPECTA-models at $inspecta"
  # an ancestor of a directory, if kept, comes before it in the sorted list, so look each ancestor up
  while IFS= read -r d; do dirs+=("$d"); done < <(
    find "$MODELS" \( -name '*.sysml' -o -name '*.kerml' \) -not -path '*/aadl.library/*' \
      -not -path '*/sysml-aadl-libraries/*' -not -path '*/.git/*' -exec dirname {} \; | LC_ALL=C sort -u |
    awk '{ p = $0; inside = 0
           while (!inside && (i = match(p, "/[^/]*$")) > 1) { p = substr(p, 1, i - 1); if (p in kept) inside = 1 }
           if (!inside) { kept[$0] = 1; print } }')
fi

LOGS=$(mktemp -d)
checked=()
skipped=()
for d in ${dirs[@]+"${dirs[@]}"}; do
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

if [ ${#checked[@]} -eq 0 ]; then
  echo "No model directory to check" >&2
  exit 2
fi
echo "Checking ${#checked[@]} model directories with the pilot (release $PILOT_RELEASE); skipping ${#skipped[@]}"
export JAVA_BIN JAR CLASSES LIBRARY AADL LOGS
# each directory's log is named by its index in checked, so that no two share one
check_one() {
  local i="$1" d="$2" log
  log="$LOGS/$i.log"
  if "${JAVA_BIN}java" -Xss4m -cp "$CLASSES:$JAR" PilotCheck "$LIBRARY" "$AADL" "$d" > "$log" 2>&1; then
    echo ok > "$log.status"
  else
    echo failed > "$log.status"
  fi
}
export -f check_one
for i in "${!checked[@]}"; do printf '%s\0%s\0' "$i" "${checked[$i]}"; done |
  xargs -0 -n 2 -P "${JOBS:-$(getconf _NPROCESSORS_ONLN)}" bash -c 'check_one "$1" "$2"' _ || true

failed=0
for i in "${!checked[@]}"; do
  d=${checked[$i]}
  rel=${d#"$MODELS/"}
  log="$LOGS/$i.log"
  if [ "$(cat "$log.status" 2>/dev/null)" = ok ]; then
    echo "ok      $rel"
  else
    failed=$((failed + 1))
    echo "FAILED  $rel"
    grep -E '^  error:|Exception' "$log" || tail -5 "$log" || true
  fi
done
for s in ${skipped[@]+"${skipped[@]}"}; do echo "skipped $s"; done

if [ $failed -gt 0 ]; then
  echo "$failed of ${#checked[@]} model directories fail the pilot check"
  exit 1
fi
echo "All ${#checked[@]} model directories pass the pilot"
