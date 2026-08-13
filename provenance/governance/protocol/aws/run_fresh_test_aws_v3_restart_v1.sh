#!/usr/bin/env bash

set -Eeuo pipefail

PROJECT_ROOT="${PAPERA_V3_AWS_PROJECT_ROOT:?missing project root}"
AUTHORITY_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-fresh-test-authority-release-v1.json"
AWS_ADDENDUM_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-execution-redeclaration-v1.json"
VALIDATOR_ADDENDUM_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-independent-validator-preoutcome-addendum-v1.json"
PREFLIGHT_RECEIPT_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-node-preflight-receipt-v1.json"
LAUNCH_REL="codebase/research/v3/confirmatory-restart/protocol/engine/launch_fresh_test_v3_restart_v1.R"
FINALIZER_REL="codebase/research/v3/confirmatory-restart/protocol/analysis/finalize_fresh_test_v3_restart_v1.R"
VALIDATOR_REL="codebase/research/v3/confirmatory-restart/protocol/analysis/independently_validate_fresh_test_v3_restart_v2.R"
MANIFEST_REL="codebase/research/v3/confirmatory-restart/protocol/artifacts/v3-restart-test-launch-manifest-v1.csv"
OUTPUT_REL="codebase/research/v3/confirmatory-restart/evaluation-runs/fresh-untouched-test-v1"
COMPLETION_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-run-completion-marker-v1.txt"
ARCHIVE_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-result-bundle-v1.tar.gz"

cd "$PROJECT_ROOT"

schedule_stop() {
  local delay_seconds="${1:-1800}"
  nohup bash -c "
    sleep ${delay_seconds}
    TOKEN=\$(curl -fsS --max-time 5 -X PUT \
      -H 'X-aws-ec2-metadata-token-ttl-seconds: 300' \
      http://169.254.169.254/latest/api/token || true)
    INSTANCE_ID=\$(curl -fsS --max-time 5 \
      -H \"X-aws-ec2-metadata-token: \$TOKEN\" \
      http://169.254.169.254/latest/meta-data/instance-id || true)
    REGION=\$(curl -fsS --max-time 5 \
      -H \"X-aws-ec2-metadata-token: \$TOKEN\" \
      http://169.254.169.254/latest/meta-data/placement/region || true)
    if [[ -n \"\$INSTANCE_ID\" && -n \"\$REGION\" ]]; then
      aws ec2 stop-instances --instance-ids \"\$INSTANCE_ID\" \
        --region \"\$REGION\" || sudo shutdown -h now
    else
      sudo shutdown -h now
    fi
  " > /tmp/papera-v3-aws-auto-stop.log 2>&1 &
}

on_exit() {
  local status="$?"
  if [[ "$status" -ne 0 ]]; then
    {
      echo "status=FAIL"
      echo "exit_status=$status"
      echo "cloud_provider=AWS_EC2_ONLY"
      echo "scientific_gate=NOT_EVALUATED_OR_NOT_FINALIZED"
      echo "timestamp_utc=$(date -u '+%Y-%m-%dT%H:%M:%SZ')"
    } > "$COMPLETION_REL"
    sync
    schedule_stop 900
  fi
}
trap on_exit EXIT

AUTHORITY_SHA="$(sha256sum "$AUTHORITY_REL" | awk '{print $1}')"
AWS_ADDENDUM_SHA="$(sha256sum "$AWS_ADDENDUM_REL" | awk '{print $1}')"
EXPECTED_AUTHORITY_SHA="${PAPERA_V3_AUTHORITY_SHA256:?missing authority hash}"
EXPECTED_AWS_ADDENDUM_SHA="${PAPERA_V3_AWS_ADDENDUM_SHA256:?missing AWS addendum hash}"
if [[ "$AUTHORITY_SHA" != "$EXPECTED_AUTHORITY_SHA" ]]; then
  echo "Authority hash mismatch" >&2
  exit 40
fi
if [[ "$AWS_ADDENDUM_SHA" != "$EXPECTED_AWS_ADDENDUM_SHA" ]]; then
  echo "AWS execution addendum hash mismatch" >&2
  exit 41
fi

Rscript -e "
  x <- jsonlite::read_json('$PREFLIGHT_RECEIPT_REL', simplifyVector=TRUE)
  stopifnot(
    identical(x\$status, 'PASS'),
    identical(x\$gate_id, 'G-V3.0C AWS_NODE_READY'),
    identical(x\$cloud_provider, 'AWS_EC2_ONLY'),
    identical(x\$scientific_outcome_rows_read, 0L),
    identical(x\$v2_r02_files_read, 0L)
  )
"

export PAPERA_V3_FRESH_TEST_ACCESS="G_V3_FRESH_TEST_RELEASED"
export PAPERA_V3_AUTHORITY_SHA256="$AUTHORITY_SHA"

Rscript --vanilla "$LAUNCH_REL" \
  --execute \
  --authority="$AUTHORITY_REL" \
  --launch-manifest="$MANIFEST_REL" \
  --output-root="$OUTPUT_REL"

Rscript --vanilla "$FINALIZER_REL" \
  --authority="$AUTHORITY_REL" \
  --output-root="$OUTPUT_REL"

Rscript --vanilla "$VALIDATOR_REL" \
  --authority="$AUTHORITY_REL" \
  --validation-addendum="$VALIDATOR_ADDENDUM_REL" \
  --output-root="$OUTPUT_REL"

GATE_RESULT="$OUTPUT_REL/final/interval-gate-result-v1.json"
RESULT_LOCK="$OUTPUT_REL/final/result-lock-v1.json"
VALIDATION_RECEIPT="$OUTPUT_REL/final/independent-validation-receipt-v2.json"
Rscript -e "
  gate <- jsonlite::read_json('$GATE_RESULT', simplifyVector=TRUE)
  lock <- jsonlite::read_json('$RESULT_LOCK', simplifyVector=TRUE)
  validation <- jsonlite::read_json(
    '$VALIDATION_RECEIPT', simplifyVector=TRUE
  )
  stopifnot(
    identical(lock\$status, 'LOCKED'),
    identical(validation\$status, 'PASS'),
    identical(gate\$status, validation\$scientific_gate_status),
    identical(gate\$gate_id, validation\$scientific_gate_id),
    identical(gate\$v2_r02_files_read, 0L),
    identical(gate\$threshold_metric_rows_consumed, 0L)
  )
"

{
  echo "status=PASS"
  echo "cloud_provider=AWS_EC2_ONLY"
  echo "timestamp_utc=$(date -u '+%Y-%m-%dT%H:%M:%SZ')"
  echo "authority_sha256=$AUTHORITY_SHA"
  echo "aws_execution_addendum_sha256=$AWS_ADDENDUM_SHA"
  echo "gate_result_sha256=$(sha256sum "$GATE_RESULT" | awk '{print $1}')"
  echo "result_lock_sha256=$(sha256sum "$RESULT_LOCK" | awk '{print $1}')"
  echo "independent_validation_sha256=$(sha256sum "$VALIDATION_RECEIPT" | awk '{print $1}')"
  Rscript -e "
    x <- jsonlite::read_json('$GATE_RESULT', simplifyVector=TRUE)
    cat('scientific_gate_status=', x\$status, '\\n', sep='')
    cat('scientific_gate_id=', x\$gate_id, '\\n', sep='')
    cat('criteria_passed=', x\$criteria_passed, '/', x\$criteria_total, '\\n', sep='')
  "
} > "$COMPLETION_REL"

tar czf "$ARCHIVE_REL" \
  "$OUTPUT_REL" \
  "$PREFLIGHT_RECEIPT_REL" \
  "$AWS_ADDENDUM_REL" \
  "$VALIDATOR_ADDENDUM_REL" \
  "$COMPLETION_REL"
sha256sum "$ARCHIVE_REL" > "${ARCHIVE_REL}.sha256"
sync
trap - EXIT
schedule_stop 1800
echo "AWS Paper A v3 run completed and result bundle is ready."
