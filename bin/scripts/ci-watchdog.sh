#!/bin/bash
# Usage: bin/scripts/ci-watchdog.sh <idle-minutes> <command> [<arg> ...]
#
# Runs the command, passing its output through, and stops it if it prints nothing for
# <idle-minutes>.  Before stopping it, every Java process's threads are dumped into the
# log, which is the point: proyek intermittently freezes on Linux amd64 while loading the
# project (codegen's QEMU job on 2026-12-08 printed nothing for 72 minutes after reading
# parser/project.json, until its timeout; kekinian's native build the same day, for five
# hours), and a job timeout kills it without leaving any evidence of what the threads were
# waiting on.  Pick the limit clear of the longest silence of a passing run: installing the
# Sireum plugins into OSATE prints nothing for up to 53 minutes, and a CodegenTest_CASE
# project compile for up to 57.
#
# Adapted from kekinian's .ci/watchdog.sh.  It finds the command's processes through /proc
# rather than ps or pgrep, so that it does not depend on what the CI container image
# installs.
#
# Exits with the command's status, or 124 (timeout(1)'s) when the watchdog stopped it.
set -u

idle_minutes=$1
shift
home=$(cd -P "$(dirname "$0")/../.." && pwd -P)
log=$(mktemp)

# its own session and process group, so that it and everything it started can be found
# and stopped together
setsid "$@" > "$log" 2>&1 &
pid=$!
tail -n +1 -f --pid="$pid" "$log" &
tail_pid=$!

# the processes of the command's session: the session id is /proc/<pid>/stat's sixth field,
# counted from after the parenthesized command name, which may itself hold spaces
session_pids() {
  local stat rest fields
  for stat in /proc/[0-9]*/stat; do
    rest=$(cat "$stat" 2>/dev/null) || continue
    rest=${rest##*) }
    read -r -a fields <<< "$rest"
    if [ "${fields[3]:-}" = "$pid" ]; then
      stat=${stat#/proc/}
      echo "${stat%/stat}"
    fi
  done
}

cmdline() {
  tr '\0' ' ' < "/proc/$1/cmdline" 2>/dev/null | cut -c1-300
}

dump_threads() {
  local jcmd="" p
  for j in "$home/bin/linux/java/bin/jcmd" "$home/bin/linux/arm/java/bin/jcmd"; do
    if [ -x "$j" ]; then
      jcmd=$j
      break
    fi
  done
  echo ""
  echo "=== processes (pid ppid: command) ==="
  for p in $(session_pids); do
    echo "$p $(awk '{print $4}' "/proc/$p/stat" 2>/dev/null): $(cmdline "$p")"
  done
  for p in $(session_pids); do
    [ "$(cat "/proc/$p/comm" 2>/dev/null)" = "java" ] || continue
    echo ""
    echo "=== threads of $p: $(cmdline "$p") ==="
    if [ -n "$jcmd" ]; then
      "$jcmd" "$p" Thread.print -l 2>&1 || kill -QUIT "$p"
    else
      # the JVM prints the dump on its own stdout, which is the log being tailed
      kill -QUIT "$p"
    fi
  done
}

while kill -0 "$pid" 2>/dev/null; do
  sleep 30
  if [ $(( $(date +%s) - $(stat -c %Y "$log") )) -ge $(( idle_minutes * 60 )) ]; then
    echo ""
    echo "::error::watchdog: no output for ${idle_minutes} minutes; dumping Java threads, then stopping $*"
    dump_threads
    sleep 5  # let a SIGQUIT dump reach the log
    kill -TERM -- "-$pid" 2>/dev/null
    sleep 10
    kill -KILL -- "-$pid" 2>/dev/null
    wait "$tail_pid" 2>/dev/null
    rm -f "$log"
    exit 124
  fi
done

wait "$pid"
status=$?
wait "$tail_pid" 2>/dev/null
rm -f "$log"
exit "$status"
