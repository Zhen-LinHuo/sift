#!/bin/bash
# sift --- the terminal half of assets/sift-lint-format.gif
#
# SPDX-License-Identifier: MIT
# Copyright © Josep Bigorra <jjbigorra@gmail.com>
#
# Run by kgx from make-demo.scm, in a copy of assets/demo/ that the recorder
# resets first.  Every command below is a real one, typed a character at a time
# because a recording has no keystrokes to show, and the done file is what the
# sampler waits for -- so a slower machine makes a longer GIF, not a cut one.

set -u

cd "$SIFT_DEMO_WORK" || exit 1
export PATH="$SIFT_DEMO_BIN:$PATH"
export PS1=''
export TERM=xterm-256color

type_slowly() {
  local text=$1
  local index
  for ((index = 0; index < ${#text}; index++)); do
    printf '%s' "${text:index:1}"
    sleep 0.025
  done
}

run() {
  printf '\n\033[1;36m~/src/demo\033[0m \033[1;32m$\033[0m '
  type_slowly "$1"
  sleep 0.4
  printf '\n'
  eval "$1"
  sleep "$2"
}

clear
sleep 2.0

run "sift lint report.scm" 1.8
run "sift fix --write report.scm" 1.4
run "sift format --diff report.scm" 2.0
run "sift format --write report.scm && sift lint report.scm" 1.8

touch "$SIFT_DEMO_WORK/.scene-done"
sleep 2
