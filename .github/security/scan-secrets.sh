#!/usr/bin/env bash
set +x
set -euo pipefail
umask 077

script_dir=$(CDPATH='' cd -- "$(dirname -- "$0")" && pwd)
scanner=${GITLEAKS_BINARY:?Gitleaks must be installed by the setup action}
work_dir=$(mktemp -d "${RUNNER_TEMP:-${TMPDIR:-/tmp}}/client-secrets.XXXXXX")
report="$work_dir/findings-redacted.json"
raw_report="$work_dir/raw-findings.json"
output="$work_dir/scanner-output"
trap 'rm -f -- "$output" "$raw_report"' EXIT
head=${SCAN_HEAD_SHA:-$(git rev-parse HEAD)}
base=${SCAN_BASE_SHA:-}
if [[ ! "$head" =~ ^[0-9a-f]{40}$ ]]; then
  printf 'ERROR: invalid secret-scan head SHA\n' >&2
  exit 2
fi
git rev-parse --verify "$head^{commit}" >/dev/null
if [[ ${SCAN_FULL_HISTORY:-false} == true || -z "$base" || "$base" =~ ^0{40}$ ]]; then
  log_options=--all
else
  if [[ ! "$base" =~ ^[0-9a-f]{40}$ ]]; then
    printf 'ERROR: invalid secret-scan base SHA\n' >&2
    exit 2
  fi
  if git cat-file -e "$base^{commit}" 2>/dev/null; then
    log_options="$base..$head"
  else
    printf 'WARNING: base commit unavailable; scanning all reachable history (removed commits cannot be recovered).\n' >&2
    log_options=--all
  fi
fi

status=0
GITLEAKS_REPORT_DIRECTORY="$work_dir" GITLEAKS_CONFIG_FILE="$script_dir/gitleaks.toml" \
  "$scanner" git --no-banner --redact=100 --log-level=error \
  --config "$script_dir/gitleaks.toml" --ignore-gitleaks-allow \
  --gitleaks-ignore-path /dev/null --log-opts="$log_options" \
  --timeout 600 --report-format json --report-path "$raw_report" >"$output" 2>&1 || status=$?
if [[ "$status" == 0 || "$status" == 1 ]]; then
  redact_arguments=("$raw_report" "$report")
  if [[ "$status" == 1 ]]; then
    redact_arguments+=(--log-locations)
  fi
  if ! python3 "$script_dir/redact_findings.py" "${redact_arguments[@]}"; then
    status=2
  fi
fi
if [[ "$status" == 0 ]]; then
  printf 'PASS: no credentials detected in the selected Git history\n'
  rm -rf -- "$work_dir"
elif [[ "$status" == 1 ]]; then
  printf 'ERROR: credentials detected. Only finding locations are shown above; rotate real credentials.\n' >&2
  printf 'Redacted report (not uploaded automatically): %s\n' "$report" >&2
else
  printf 'ERROR: secret scanner did not complete (exit %s); this is not a passing scan.\n' "$status" >&2
  # Gitleaks runs with --redact=100 and --log-level=error. Escape its diagnostics
  # so paths/control characters cannot become GitHub workflow commands.
  python3 - "$output" <<'PY' >&2
import json
import sys

with open(sys.argv[1], encoding="utf-8", errors="replace") as source:
    diagnostics = source.read(16384)
for line in diagnostics.splitlines():
    print("Gitleaks diagnostic: " + json.dumps(line))
PY
fi
exit "$status"
