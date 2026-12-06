#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 2 && $# != 3 ]]; then
  echo "Usage: bash scripts/check-installed-backend.sh REVIEWED_WHEEL BACKEND_VENV [JUDGMENTLLM_CHECKOUT_FOR_SAVED_AUDIT]" >&2
  exit 2
fi
if [[ ! -f "$1" ]]; then
  echo "The reviewed JudgmentLLM wheel is required. See inst/compatibility.json." >&2
  exit 1
fi
if [[ ! -x "$2/bin/python" || ! -x "$2/bin/judgmentllm" ]]; then
  echo "The installed JudgmentLLM console and Python are required in BACKEND_VENV." >&2
  exit 1
fi

wheel=$(realpath -- "$1")
venv=$(realpath -- "$2")
root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)
fixture_source=()
if [[ $# == 3 ]]; then
  fixture_source=("$(realpath -- "$3")")
fi
test_home=$(mktemp -d)
trap 'rm -rf -- "$test_home"' EXIT

# Clear startup state before either the Python check or the R integration.
env -i \
  HOME="$test_home" TMPDIR="$test_home" PATH="$PATH" LANG=C.UTF-8 \
  R_LIBS="${R_LIBS-}" R_LIBS_USER="${R_LIBS_USER-}" R_LIBS_SITE="${R_LIBS_SITE-}" \
  "$venv/bin/python" -IB "$root/scripts/check-installed-backend.py" "$wheel" "${fixture_source[@]}"
