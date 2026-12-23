#!/usr/bin/env bash
set +x
set -euo pipefail

script_dir=$(CDPATH='' cd -- "$(dirname -- "$0")" && pwd)
# Keep the image in a Dockerfile so Dependabot can maintain its tag and digest.
mapfile -t image_lines < "$script_dir/Dockerfile"
if [[ ${#image_lines[@]} != 1 ]]; then
  printf 'ERROR: expected one pinned scanner image\n' >&2
  exit 2
fi
read -r instruction image extra <<< "${image_lines[0]}"
if [[ "$instruction" != FROM || -n "$extra" || ! "$image" =~ ^ghcr.io/gitleaks/gitleaks:[^@[:space:]]+@sha256:[0-9a-f]{64}$ ]]; then
  printf 'ERROR: the scanner image must be pinned by digest\n' >&2
  exit 2
fi
repository=$(git rev-parse --show-toplevel)
mounts=(--volume "$repository:$repository:ro")
if [[ -n ${GITLEAKS_REPORT_DIRECTORY:-} ]]; then
  mounts+=(--volume "$GITLEAKS_REPORT_DIRECTORY:$GITLEAKS_REPORT_DIRECTORY")
fi
if [[ -n ${GITLEAKS_CONFIG_FILE:-} ]]; then
  mounts+=(--volume "$GITLEAKS_CONFIG_FILE:$GITLEAKS_CONFIG_FILE:ro")
fi
# No credentials or host environment are forwarded into the scanner container.
exec docker run --rm --pull=missing --network=none --user "$(id -u):$(id -g)" \
  "${mounts[@]}" --workdir "$repository" \
  "$image" "$@"
