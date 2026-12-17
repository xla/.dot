#!/bin/sh
# Call with an isolated root and a loopback-only MLX server already running.
set -eu
test "$#" = 1 || { echo 'Usage: sh runhosts.sh /absolute/scratch/root'; exit 2; }
case "$1" in /*) ;; *) exit 2;; esac
export EVAL_OPENCODE_HOME="$1/isolated-qwen"
mkdir -p "$EVAL_OPENCODE_HOME"
exec python3 -B "$(dirname "$0")/hosts.py" qwen "$1/hosts" --run
