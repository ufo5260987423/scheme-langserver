#!/usr/bin/env bash
# Benchmark type inference with different max-results thresholds.
# Usage: source .akku/bin/activate && bash bin/benchmark-max-results.sh [threshold ...]

set -e

SCRIPT_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
source "${SCRIPT_DIR}/benchmark-with-limits.sh"

LIBRARIES=(
  "(scheme-langserver util contain)"
  "(scheme-langserver util json)"
  "(scheme-langserver virtual-file-system file-node)"
  "(scheme-langserver analysis identifier reference)"
  "(scheme-langserver analysis type domain-specific-language interpreter)"
  "(scheme-langserver util binary-search)"
)

if [ "$#" -gt 0 ]; then
  THRESHOLDS=("$@")
else
  THRESHOLDS=(100 200 500 1000)
fi
OUTPUT_DIR=${BENCHMARK_OUTPUT_DIR:-/tmp/type-analysis-benchmark}
mkdir -p "${OUTPUT_DIR}"
OVERALL_STATUS=0

run_for_threshold() {
  local threshold="$1"
  echo "=============================================="
  echo "max-results = ${threshold}; timeout = ${BENCHMARK_TIMEOUT_SECONDS}s; max-as = ${BENCHMARK_MAX_AS_KIB} KiB"
  echo "=============================================="

  for lib in "${LIBRARIES[@]}"; do
    local safe_name
    safe_name=$(echo "${lib}" | tr -d '()' | tr ' ' '-')
    local out_file="${OUTPUT_DIR}/${safe_name}-${threshold}.txt"
    local log_file="${OUTPUT_DIR}/${safe_name}-${threshold}.log"
    local metrics_file="${OUTPUT_DIR}/${safe_name}-${threshold}.metrics"
    rm -f "${out_file}" "${log_file}" "${metrics_file}"

    echo "--- ${lib} ---"
    local status=0
    if run_benchmark_limited "${metrics_file}" \
      scheme --script bin/output-type-analysis.ss . "${lib}" "${out_file}" "${threshold}" \
      >"${log_file}" 2>&1; then
      status=0
    else
      status=$?
      OVERALL_STATUS=1
    fi

    local lines=0
    if [ -f "${out_file}" ]; then
      lines=$(wc -l < "${out_file}")
    fi
    local elapsed peak_rss
    elapsed=$(benchmark_metric "${metrics_file}" elapsed_s)
    peak_rss=$(benchmark_metric "${metrics_file}" peak_rss_kib)
    echo "status: ${status}  elapsed: ${elapsed:-n/a}s  peak-rss: ${peak_rss:-n/a} KiB  output lines: ${lines}"
  done
}

for threshold in "${THRESHOLDS[@]}"; do
  run_for_threshold "${threshold}"
done

echo "Benchmark complete. Results in ${OUTPUT_DIR}"
exit "${OVERALL_STATUS}"
