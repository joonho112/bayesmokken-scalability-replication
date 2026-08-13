#!/usr/bin/env bash

set -Eeuo pipefail

PROJECT_ROOT="${PAPERA_V3_AWS_PROJECT_ROOT:?missing project root}"
EXPECTED_AUTHORITY_SHA="${PAPERA_V3_AUTHORITY_SHA256:?missing authority hash}"
EXPECTED_TRANSFER_AUTHORITY_SHA="${
  PAPERA_V3_TRANSFER_AUTHORITY_SHA256:?missing transfer authority hash
}"

AUTHORITY_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-fresh-test-authority-release-v1.json"
TRANSFER_AUTHORITY_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-postcompute-raw-transfer-authority-v1.json"
AWS_ADDENDUM_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-execution-redeclaration-v1.json"
PREFLIGHT_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-node-preflight-receipt-v1.json"
VALIDATOR_ADDENDUM_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-independent-validator-preoutcome-addendum-v1.json"
INTERRUPTION_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-local-preoutput-interruption-receipt-v1.json"
FAILURE_MARKER_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-run-completion-marker-v1.txt"
RUN_LOG_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-run-v1.log"
PACKAGER_REL="codebase/research/v3/confirmatory-restart/protocol/aws/package_completed_raw_aws_v3_restart_v1.sh"
OUTPUT_REL="codebase/research/v3/confirmatory-restart/evaluation-runs/fresh-untouched-test-v1"
MANIFEST_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-raw-transfer-manifest-v1.tsv"
RECEIPT_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-raw-transfer-receipt-v1.json"
BUNDLE_REL="codebase/research/v3/confirmatory-restart/governance/artifacts/v3-aws-raw-transfer-bundle-v1.tar.gz"

cd "$PROJECT_ROOT"

for path in \
  "$AUTHORITY_REL" \
  "$TRANSFER_AUTHORITY_REL" \
  "$AWS_ADDENDUM_REL" \
  "$PREFLIGHT_REL" \
  "$VALIDATOR_ADDENDUM_REL" \
  "$INTERRUPTION_REL" \
  "$FAILURE_MARKER_REL" \
  "$RUN_LOG_REL" \
  "$PACKAGER_REL"; do
  test -f "$path"
done
test -d "$OUTPUT_REL"
test ! -e "$OUTPUT_REL/final"
test ! -e "$MANIFEST_REL"
test ! -e "$RECEIPT_REL"
test ! -e "$BUNDLE_REL"
test ! -e "${BUNDLE_REL}.sha256"

AUTHORITY_SHA="$(sha256sum "$AUTHORITY_REL" | awk '{print $1}')"
TRANSFER_AUTHORITY_SHA="$(
  sha256sum "$TRANSFER_AUTHORITY_REL" | awk '{print $1}'
)"
if [[ "$AUTHORITY_SHA" != "$EXPECTED_AUTHORITY_SHA" ]]; then
  echo "Original authority hash mismatch" >&2
  exit 40
fi
if [[ "$TRANSFER_AUTHORITY_SHA" != "$EXPECTED_TRANSFER_AUTHORITY_SHA" ]]; then
  echo "Transfer authority hash mismatch" >&2
  exit 41
fi
grep -qx "status=FAIL" "$FAILURE_MARKER_REL"
grep -qx "scientific_gate=NOT_EVALUATED_OR_NOT_FINALIZED" \
  "$FAILURE_MARKER_REL"

MANIFEST_REL="$MANIFEST_REL" \
RECEIPT_TMP="$receipt_tmp" \
AUTHORITY_REL="$AUTHORITY_REL" \
TRANSFER_AUTHORITY_REL="$TRANSFER_AUTHORITY_REL" \
OUTPUT_REL="$OUTPUT_REL" \
Rscript --vanilla -e '
  root <- "codebase/research/v3/confirmatory-restart/evaluation-runs/fresh-untouched-test-v1"
  terminal_path <- file.path(
    root, "launch-metadata", "launch-terminal-receipt-v1.json"
  )
  terminal <- jsonlite::read_json(terminal_path, simplifyVector = TRUE)
  receipt_paths <- file.path(
    root, sprintf("worker-%02d/terminal-receipt-v1.json", 1:12)
  )
  stopifnot(
    identical(terminal$status, "PASS"),
    identical(terminal$gate_id, "G-V3.0 FRESH_TEST_LAUNCH_TERMINAL"),
    identical(terminal$worker_receipts_present, 12L),
    identical(terminal$worker_receipts_passed, 12L),
    identical(terminal$generated_replication_keys, 108000L),
    all(file.exists(receipt_paths))
  )
  expected <- unname(unlist(
    terminal$worker_receipt_sha256, use.names = FALSE
  ))
  observed <- unname(tools::sha256sum(receipt_paths))
  stopifnot(length(expected) == 12L, identical(observed, expected))
  receipts <- lapply(
    receipt_paths, jsonlite::read_json, simplifyVector = TRUE
  )
  for (worker_id in seq_len(12L)) {
    receipt <- receipts[[worker_id]]
    worker_root <- dirname(receipt_paths[[worker_id]])
    stopifnot(
      identical(receipt$status, "PASS"),
      identical(receipt$worker_id, worker_id),
      identical(receipt$worker_count, 12L),
      identical(receipt$owned_replication_keys, 9000L),
      identical(receipt$interval_rows, 54000L),
      identical(receipt$threshold_rows, 27000L)
    )
    roles <- c(
      "replication_features", "interval_endpoints", "threshold_scores"
    )
    for (role in roles) {
      record <- receipt$files[[role]]
      path <- file.path(worker_root, record$filename)
      stopifnot(
        file.exists(path),
        identical(unname(tools::sha256sum(path)), record$sha256)
      )
    }
  }
  cat(jsonlite::toJSON(list(
    status = "PASS",
    gate_id = "G-V3.0E RAW_TRANSFER_METADATA_READY",
    worker_receipts = 12L,
    replication_keys = 108000L,
    interval_rows = 648000L,
    threshold_rows = 324000L,
    receipt_hashes_positional_match = TRUE,
    data_file_hash_sets_passed = 12L,
    scientific_rows_read = 0L,
    scientific_gate_status = "NOT_EVALUATED"
  ), auto_unbox = TRUE), "\n")
'

manifest_tmp="${MANIFEST_REL}.tmp-$$"
receipt_tmp="${RECEIPT_REL}.tmp-$$"
cleanup() {
  rm -f "$manifest_tmp" "$receipt_tmp"
}
trap cleanup EXIT

printf "sha256\tbytes\tproject_relative_path\n" > "$manifest_tmp"
while IFS= read -r path; do
  sha="$(sha256sum "$path" | awk '{print $1}')"
  bytes="$(stat -c '%s' "$path")"
  printf "%s\t%s\t%s\n" "$sha" "$bytes" "$path" >> "$manifest_tmp"
done < <(find "$OUTPUT_REL" -type f -print | LC_ALL=C sort)

for path in \
  "$AUTHORITY_REL" \
  "$TRANSFER_AUTHORITY_REL" \
  "$AWS_ADDENDUM_REL" \
  "$PREFLIGHT_REL" \
  "$VALIDATOR_ADDENDUM_REL" \
  "$INTERRUPTION_REL" \
  "$FAILURE_MARKER_REL" \
  "$RUN_LOG_REL" \
  "$PACKAGER_REL"; do
  sha="$(sha256sum "$path" | awk '{print $1}')"
  bytes="$(stat -c '%s' "$path")"
  printf "%s\t%s\t%s\n" "$sha" "$bytes" "$path" >> "$manifest_tmp"
done
mv "$manifest_tmp" "$MANIFEST_REL"

Rscript --vanilla -e '
  manifest_path <- Sys.getenv("MANIFEST_REL")
  receipt_path <- Sys.getenv("RECEIPT_TMP")
  authority_path <- Sys.getenv("AUTHORITY_REL")
  transfer_authority_path <- Sys.getenv("TRANSFER_AUTHORITY_REL")
  output_root <- Sys.getenv("OUTPUT_REL")
  manifest <- read.delim(
    manifest_path, stringsAsFactors = FALSE, check.names = FALSE
  )
  raw <- grepl(
    paste0("^", output_root, "/"),
    manifest$project_relative_path
  )
  stopifnot(
    nrow(manifest) == 70L,
    sum(raw) == 61L,
    sum(grepl(
      "/worker-[0-9]{2}/replication-features-v1[.]csv$",
      manifest$project_relative_path
    )) == 12L,
    sum(grepl(
      "/worker-[0-9]{2}/interval-endpoints-v1[.]csv$",
      manifest$project_relative_path
    )) == 12L,
    sum(grepl(
      "/worker-[0-9]{2}/threshold-scores-v1[.]csv$",
      manifest$project_relative_path
    )) == 12L,
    sum(grepl(
      "/worker-[0-9]{2}/terminal-receipt-v1[.]json$",
      manifest$project_relative_path
    )) == 12L
  )
  receipt <- list(
    schema_version =
      "paperA-v3-confirmatory-restart-aws-raw-transfer-receipt-v1",
    status = "PASS",
    gate_id = "G-V3.0E RAW_TRANSFER_PACKAGED",
    cloud_provider = "AWS_EC2_ONLY",
    raw_output_files = sum(raw),
    raw_data_files = 36L,
    worker_receipts = 12L,
    launch_terminal_receipts = 1L,
    generated_replication_keys = 108000L,
    replication_feature_rows = 108000L,
    interval_endpoint_rows = 648000L,
    threshold_score_rows = 324000L,
    raw_output_bytes = sum(manifest$bytes[raw]),
    raw_manifest_sha256 = unname(tools::sha256sum(manifest_path)),
    original_authority_sha256 =
      unname(tools::sha256sum(authority_path)),
    transfer_authority_sha256 =
      unname(tools::sha256sum(transfer_authority_path)),
    scientific_outcome_rows_semantically_read = 0L,
    scientific_gate_status = "NOT_EVALUATED",
    v2_r02_files_read = 0L,
    next_action =
      "ARCHIVE_BYTE_EXACT_FILES_DOWNLOAD_VERIFY_BEFORE_EXTRACTION"
  )
  jsonlite::write_json(
    receipt, receipt_path, pretty = TRUE, auto_unbox = TRUE,
    null = "null", digits = NA
  )
  write("\n", file = receipt_path, append = TRUE)
'
mv "$receipt_tmp" "$RECEIPT_REL"

tar czf "$BUNDLE_REL" \
  "$OUTPUT_REL" \
  "$AUTHORITY_REL" \
  "$TRANSFER_AUTHORITY_REL" \
  "$AWS_ADDENDUM_REL" \
  "$PREFLIGHT_REL" \
  "$VALIDATOR_ADDENDUM_REL" \
  "$INTERRUPTION_REL" \
  "$FAILURE_MARKER_REL" \
  "$RUN_LOG_REL" \
  "$PACKAGER_REL" \
  "$MANIFEST_REL" \
  "$RECEIPT_REL"
sha256sum "$BUNDLE_REL" > "${BUNDLE_REL}.sha256"
sha256sum -c "${BUNDLE_REL}.sha256"

trap - EXIT
echo "AWS raw transfer bundle is ready."
