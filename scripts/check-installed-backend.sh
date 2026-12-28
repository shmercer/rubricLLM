#!/usr/bin/env bash
set -euo pipefail

study_flag=${3-}
case "$study_flag" in
  --openai-study|--openai-combined-study|--anthropic-study|--decisions-study|--terra-batch-preview|--luna-batch-preview|--openai-direct-batch|--openai-direct-batch-collect|--ordinary-grouped-openai-decisions|--scoring-progress|--bound-decisions-progress|--ordinary-haiku-batch|--ordinary-sonnet-batch|--ordinary-anthropic-batch|--ordinary-openai-batch|--openai-batch-retry|--openai-batch-wave-retry|--openai-partitioned-retry|--openai-retry-wait|--anthropic-batch-retry|--settled-openai-batch|--settled-anthropic-batch) is_study=true ;;
  *) is_study=false ;;
esac
if [[ ( $# != 2 && $# != 3 && $# != 4 ) ||
      ( ( $study_flag == --grouped-decisions || $study_flag == --scoring-receipt ||
          $study_flag == --batch-progress || $study_flag == --synthetic-study ) && $# != 3 ) ||
      ( $is_study == true && $# != 4 ) ]]; then
  echo "Usage: bash scripts/check-installed-backend.sh REVIEWED_WHEEL BACKEND_VENV [AUDIT_CHECKOUT | WAIT_WHEEL WAIT_VENV | --batch-progress | --synthetic-study | --scoring-receipt | --grouped-decisions | --prepared-preview [STUDY_CHECKOUT] | --openai-study STUDY_CHECKOUT | --openai-combined-study STUDY_CHECKOUT | --anthropic-study STUDY_CHECKOUT | --decisions-study STUDY_CHECKOUT | --terra-batch-preview BACKEND_CHECKOUT | --luna-batch-preview BACKEND_CHECKOUT | --openai-direct-batch BACKEND_CHECKOUT | --openai-direct-batch-collect BACKEND_CHECKOUT | --ordinary-grouped-openai-decisions BACKEND_CHECKOUT | --scoring-progress BACKEND_CHECKOUT | --bound-decisions-progress BACKEND_CHECKOUT | --ordinary-haiku-batch BACKEND_CHECKOUT | --ordinary-sonnet-batch BACKEND_CHECKOUT | --ordinary-anthropic-batch BACKEND_CHECKOUT | --ordinary-openai-batch BACKEND_CHECKOUT | --openai-batch-retry BACKEND_CHECKOUT | --openai-batch-wave-retry BACKEND_CHECKOUT | --openai-partitioned-retry BACKEND_CHECKOUT | --openai-retry-wait BACKEND_CHECKOUT | --anthropic-batch-retry BACKEND_CHECKOUT | --settled-openai-batch BACKEND_CHECKOUT | --settled-anthropic-batch BACKEND_CHECKOUT]" >&2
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
extra=()
if [[ $study_flag == --prepared-preview || $study_flag == --grouped-decisions || $study_flag == --synthetic-study ||
      $study_flag == --scoring-receipt || $study_flag == --batch-progress || $is_study == true ]]; then
  extra=("$3")
  if [[ $# == 4 ]]; then
    extra+=("$(realpath -- "$4")")
  fi
elif [[ $# == 3 ]]; then
  extra=("$(realpath -- "$3")")
elif [[ $# == 4 ]]; then
  extra=("$(realpath -- "$3")" "$(realpath -- "$4")")
fi
driver=check-installed-backend.py
if [[ ${RUBRICLLM_CI_DECISIONS-} == 1 ]]; then
  # An interrupted check must leave its scratch intact and block reuse.
  driver=ci-decisions.py
  test_home="${RUNNER_TEMP:?}/rubricllm-decisions-active"
  mkdir -m 700 -- "$test_home"
  trap 'if [[ -f "$test_home/.reaped" ]]; then rm -rf -- "$test_home"; else echo "Unverified Decisions teardown. Retaining scratch." >&2; exit 1; fi' EXIT
else
  test_home=$(mktemp -d)
  trap 'rm -rf -- "$test_home"' EXIT
fi

# Clear startup state before either the Python check or the R integration.
env -i \
  HOME="$test_home" TMPDIR="$test_home" PATH="$PATH" LANG=C.UTF-8 \
  R_LIBS="${R_LIBS-}" R_LIBS_USER="${R_LIBS_USER-}" R_LIBS_SITE="${R_LIBS_SITE-}" \
  RUBRICLLM_TEST_NAMED_AUDIT_CONSOLE="${RUBRICLLM_TEST_NAMED_AUDIT_CONSOLE-}" \
  RUBRICLLM_TEST_OTHER_AUDIT_CONSOLE="${RUBRICLLM_TEST_OTHER_AUDIT_CONSOLE-}" \
  RUBRICLLM_TEST_SCORING_LEGACY_CONSOLE="${RUBRICLLM_TEST_SCORING_LEGACY_CONSOLE-}" \
  "$venv/bin/python" -IB "$root/scripts/$driver" "$wheel" "${extra[@]}"
