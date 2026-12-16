#!/usr/bin/env bash
#
# Licensed to the Apache Software Foundation (ASF) under one
# or more contributor license agreements. See the NOTICE file
# distributed with this work for additional information
# regarding copyright ownership. The ASF licenses this file
# to you under the Apache License, Version 2.0 (the
# "License"); you may not use this file except in compliance
# with the License. You may obtain a copy of the License at
#
#   http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing,
# software distributed under the License is distributed on an
# "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
# KIND, either express or implied. See the License for the
# specific language governing permissions and limitations
# under the License.

# brew install with a time budget per attempt. Driven by action.yml; reads
# its parameters from the environment:
#
#   PACKAGES         formulae to install, separated by spaces
#   ATTEMPTS         how many times to try before giving up
#   INSTALL_TIMEOUT  seconds one brew install may take
#
# Why a budget: Homebrew pours no new bottles on macos-15-intel, so formulae
# such as automake are built from their source tarball, which comes from
# ftpmirror.gnu.org with ftp.gnu.org as the fallback. When those do not
# answer, brew's own retries take twelve minutes or more to give up, or brew
# waits until the job's timeout-minutes cancels it. A good install takes up to
# three minutes. The budget ends a stalled attempt, and the next one usually
# gets through: downloads that finished stay in Homebrew's cache, and formulae
# that got installed are skipped.
#
# macOS has no `timeout`, so the budget is kept here. At the deadline a
# watchdog stops brew and every process below it, sends them SIGTERM, and
# sends SIGKILL to whatever is left ten seconds later. It walks the process
# tree instead of signalling brew's process group, because brew starts curl
# in a process group of its own, which a signal to brew's group misses.
#
# The macOS images run this with /bin/bash, which is bash 3.2, so it keeps
# to what that version has.

set -u

# All three come from action.yml.
: "${PACKAGES:?}" "${ATTEMPTS:?}" "${INSTALL_TIMEOUT:?}"
read -r -d '' -a packages <<< "$PACKAGES"

timed_out=${RUNNER_TEMP:-/tmp}/brew-install-timed-out

# Prints $1 and every process below it. Each process is stopped before its
# children are listed, so none of them can start another one meanwhile.
stop_tree() {
  local tree=$1 parents=$1 next pid child
  kill -STOP "$1" 2>/dev/null
  while [ -n "$parents" ]; do
    next=
    for pid in $parents; do
      for child in $(pgrep -P "$pid"); do
        kill -STOP "$child" 2>/dev/null
        tree="$tree $child"
        next="$next $child"
      done
    done
    parents=$next
  done
  echo "$tree"
}

# Ends the attempt at the deadline. Its sleep runs in the background, so that
# the TERM trap can end the watchdog at once when brew finishes in time.
watchdog() {
  local nap tree
  trap 'kill "$nap" 2>/dev/null; exit 0' TERM
  sleep "$INSTALL_TIMEOUT" &
  nap=$!
  wait "$nap"
  trap - TERM
  touch "$timed_out"
  tree=$(stop_tree "$1")
  # $tree is a list of process IDs; split it.
  # shellcheck disable=SC2086
  {
    kill -TERM $tree
    kill -CONT $tree
    sleep 10
    kill -KILL $tree
  } 2>/dev/null
}

# One attempt. Returns brew's status, or 124 when the watchdog ended it.
run_brew() {
  local brew_pid watchdog_pid status
  rm -f "$timed_out"
  brew install "${packages[@]}" &
  brew_pid=$!
  watchdog "$brew_pid" &
  watchdog_pid=$!
  wait "$brew_pid"
  status=$?
  if [ -e "$timed_out" ]; then
    # The deadline has passed. Let the watchdog finish its SIGKILL round,
    # and count the attempt as timed out unless brew made it after all.
    wait "$watchdog_pid"
    if [ "$status" != 0 ]; then
      status=124
    fi
  else
    kill "$watchdog_pid" 2>/dev/null
    wait "$watchdog_pid" 2>/dev/null
  fi
  rm -f "$timed_out"
  return "$status"
}

for ((attempt = 1; attempt <= ATTEMPTS; attempt++)); do
  if [ "$attempt" -gt 1 ]; then
    sleep 15
  fi

  echo "::group::brew install attempt $attempt of $ATTEMPTS"
  run_brew
  status=$?
  echo "::endgroup::"

  if [ "$status" = 0 ]; then
    exit 0
  fi
  if [ "$status" = 124 ]; then
    echo "::warning::brew install attempt $attempt of $ATTEMPTS ran out of time (${INSTALL_TIMEOUT}s)"
  else
    echo "::warning::brew install attempt $attempt of $ATTEMPTS failed with status $status"
  fi
done

echo "::error::brew install failed after $ATTEMPTS attempts"
exit 1
