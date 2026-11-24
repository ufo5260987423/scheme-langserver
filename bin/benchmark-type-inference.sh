#!/usr/bin/env bash
# Run each type-inference benchmark case in a fresh, resource-limited process.
# Usage: source .akku/bin/activate && bash bin/benchmark-type-inference.sh [basic|advance] [max-results]

set -e

if [ "$#" -gt 2 ]; then
  echo "Usage: bash bin/benchmark-type-inference.sh [basic|advance] [max-results]" >&2
  exit 1
fi

MODE=${1:-basic}
MAX_RESULTS=${2:-500}
if [ "${MODE}" != "basic" ] && [ "${MODE}" != "advance" ]; then
  echo "mode must be basic or advance" >&2
  exit 1
fi
case "${MAX_RESULTS}" in
  ''|*[!0-9]*|0) echo "max-results must be a positive integer" >&2; exit 1 ;;
esac

SCRIPT_DIR=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)
source "${SCRIPT_DIR}/benchmark-with-limits.sh"
OUTPUT_DIR=${BENCHMARK_OUTPUT_DIR:-/tmp/type-inference-benchmark/${MODE}-${MAX_RESULTS}}
mkdir -p "${OUTPUT_DIR}"

mapfile -t CASES < <(scheme --script bin/benchmark-type-inference.ss --list-cases)
OVERALL_STATUS=0

echo "mode: ${MODE}; max-results: ${MAX_RESULTS}; isolated process per case"
echo "timeout: ${BENCHMARK_TIMEOUT_SECONDS}s; max-as: ${BENCHMARK_MAX_AS_KIB} KiB; output: ${OUTPUT_DIR}"

for case_name in "${CASES[@]}"; do
  safe_name=$(printf '%s' "${case_name}" | tr ' ' '_' | tr -cd '[:alnum:]_-')
  json_file="${OUTPUT_DIR}/${safe_name}.json"
  log_file="${OUTPUT_DIR}/${safe_name}.log"
  metrics_file="${OUTPUT_DIR}/${safe_name}.metrics"
  rm -f "${json_file}" "${log_file}" "${metrics_file}"

  echo "--- ${case_name} ---"
  status=0
  if BENCHMARK_JSON_PATH="${json_file}" run_benchmark_limited "${metrics_file}" \
    scheme --script bin/benchmark-type-inference.ss "${MODE}" "${MAX_RESULTS}" \
      --case "${case_name}" >"${log_file}" 2>&1; then
    status=0
  else
    status=$?
    OVERALL_STATUS=1
  fi

  elapsed=$(benchmark_metric "${metrics_file}" elapsed_s)
  peak_rss=$(benchmark_metric "${metrics_file}" peak_rss_kib)
  echo "status: ${status}  elapsed: ${elapsed:-n/a}s  peak-rss: ${peak_rss:-n/a} KiB"
done

exit "${OVERALL_STATUS}"
