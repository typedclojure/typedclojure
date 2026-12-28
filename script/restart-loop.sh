# Restart loop for script/repl scripts. Source this file; do not execute it.
#
#   . "$(git rev-parse --show-toplevel)/script/restart-loop.sh"
#   start() { ...whole REPL startup, including any regeneration steps...; }
#   restart_loop start "$@"
#
# restart_loop <function> [args...] runs <function> [args...]. If it exits with
# the code in script/restart-exit-code (asked for by script/restart-repls, or by
# a REPL calling System/exit with that code), the function runs again, so the
# whole startup reruns. Any other exit status ends the loop and is returned.
restart_loop() {
  restart_loop_start=$1
  shift
  restart_loop_root=$(git rev-parse --show-toplevel) || return 1
  restart_loop_code=$(cat "$restart_loop_root/script/restart-exit-code") || return 1
  while true; do
    restart_loop_status=0
    "$restart_loop_start" "$@" || restart_loop_status=$?
    [ "$restart_loop_status" -eq "$restart_loop_code" ] || return "$restart_loop_status"
    echo "Restarting REPL..."
  done
}
