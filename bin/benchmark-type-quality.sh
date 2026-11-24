#!/usr/bin/env bash
# Compare basic/advance type quality with the same per-process resource limits.
# Usage: source .akku/bin/activate && bash bin/benchmark-type-quality.sh [max-results]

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

if [ "$#" -gt 1 ]; then
  echo "usage: bash bin/benchmark-type-quality.sh [max-results]" >&2
  exit 2
fi
MAX_RESULTS=${1:-100}
case "${MAX_RESULTS}" in
  ''|*[!0-9]*|0)
    echo "max-results must be a positive integer" >&2
    exit 2
    ;;
esac

OUTPUT_DIR=${BENCHMARK_OUTPUT_DIR:-/tmp/type-quality-benchmark}
mkdir -p "${OUTPUT_DIR}"
OVERALL_STATUS=0

for mode in basic advance; do
  for lib in "${LIBRARIES[@]}"; do
    safe_name=$(echo "${lib}" | tr -d '()' | tr ' ' '-')
    prefix="${OUTPUT_DIR}/${safe_name}-${mode}-${MAX_RESULTS}"
    out_file="${prefix}.txt"
    log_file="${prefix}.log"
    metrics_file="${prefix}.metrics"
    summary_file="${prefix}.quality.sexp"
    rm -f "${out_file}" "${log_file}" "${metrics_file}" "${summary_file}"

    echo "--- ${lib} [${mode}] ---"
    status=0
    if TYPE_INFERENCE_MODE="${mode}" \
      TYPE_QUALITY_SUMMARY_PATH="${summary_file}" \
      TYPE_INFERENCE_MAX_ALLOCATED_BYTES="${TYPE_INFERENCE_MAX_ALLOCATED_BYTES:-}" \
      run_benchmark_limited "${metrics_file}" \
        scheme --script bin/output-type-analysis.ss . "${lib}" "${out_file}" "${MAX_RESULTS}" \
        >"${log_file}" 2>&1; then
      status=0
    else
      status=$?
      OVERALL_STATUS=1
    fi

    elapsed=$(benchmark_metric "${metrics_file}" elapsed_s)
    peak_rss=$(benchmark_metric "${metrics_file}" peak_rss_kib)
    echo "status: ${status}  elapsed: ${elapsed:-n/a}s  peak-rss: ${peak_rss:-n/a} KiB"
    if [ -f "${summary_file}" ]; then
      cat "${summary_file}"
    fi
  done
done

echo "Benchmark complete. Results in ${OUTPUT_DIR}"
echo "precise/partial/imprecise/no-info classify return shapes; review signatures to identify wrong types."
exit "${OVERALL_STATUS}"
