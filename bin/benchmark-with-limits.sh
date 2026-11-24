#!/usr/bin/env bash

BENCHMARK_TIMEOUT_SECONDS=${BENCHMARK_TIMEOUT_SECONDS:-600}
BENCHMARK_MAX_AS_KIB=${BENCHMARK_MAX_AS_KIB:-4194304}
BENCHMARK_TIME_BIN=${BENCHMARK_TIME_BIN:-$(type -P time)}

run_benchmark_limited() {
  local metrics_file="$1"
  shift

  local -a command_prefix=()
  if [ "${BENCHMARK_MAX_AS_KIB}" -gt 0 ]; then
    command_prefix+=(prlimit "--as=$((BENCHMARK_MAX_AS_KIB * 1024))")
  fi
  command_prefix+=(timeout --signal=TERM --kill-after=10s "${BENCHMARK_TIMEOUT_SECONDS}")

  local status=0
  if [ -n "${BENCHMARK_TIME_BIN}" ] && [ -x "${BENCHMARK_TIME_BIN}" ]; then
    "${BENCHMARK_TIME_BIN}" \
      -f 'peak_rss_kib=%M\nelapsed_s=%e\nexit_status=%x' \
      -o "${metrics_file}" \
      "${command_prefix[@]}" "$@" || status=$?
  else
    "${command_prefix[@]}" "$@" || status=$?
  fi

  case "${status}" in
    0) return 0 ;;
    124) echo "benchmark timed out after ${BENCHMARK_TIMEOUT_SECONDS}s" >&2 ;;
    *) echo "benchmark failed with status ${status}; check the memory limit and log" >&2 ;;
  esac
  return "${status}"
}

benchmark_metric() {
  local metrics_file="$1"
  local key="$2"
  if [ -f "${metrics_file}" ]; then
    awk -F= -v key="${key}" '$1 == key {print $2}' "${metrics_file}"
  fi
}
