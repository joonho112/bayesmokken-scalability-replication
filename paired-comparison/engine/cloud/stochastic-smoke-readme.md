# GCP stochastic smoke — prepare in Step 5.5, execute in Phase 6

`gcp-stochastic-smoke.R` is payload code. It must never be executed locally. Local preparation is limited to syntax parsing. Sourcing the file only defines functions; its main function is entered by an explicit call or a direct `Rscript` invocation.

On the verified Phase 6 GCP machine, use a checksummed Module A manifest with all four original SF04 families, the eight fixed methods, and main B=2,000. A pilot manifest is preferred. The manifest must contain a regular N=60/J=3 LMCI condition. Supply three arguments:

```sh
Rscript "$PAYLOAD_ROOT/codebase/research/v4/revision-study/cloud/gcp-stochastic-smoke.R" \
  "$PAYLOAD_ROOT" "$MODULE_A_MANIFEST" "$NEW_REPORT_PATH"
```

Those variables are controller-provided paths, not values to infer from this document. Use a fresh report path for each attempt; an existing receipt is never overwritten. Do not expand this smoke into the full production schedule. A returned JSON status `PASS`, plus command exit status zero, is required for acceptance. `FAIL` receipts preserve the error; they are not successful pilot evidence.

The script first sources the definition-only runner and verifies GCP Linux metadata before any RNG operation. Before sampling it checks the complete payload SHA-256 table, the executing runner and smoke script membership in that table, exact R 4.6.0, mokken 3.1.2, and boot 1.3-32 (R normalizes that version to 1.3.32). It records digest/jsonlite versions, GCP identity, manifest hash, and full `sessionInfo()`.

The bounded checks are:

- One smallest regular scheduled job from each of LMCI, HMTC, AQNE, and CLDM. The factory and original sampler use the same locked parameters and SAMPLE seed. Matrix contents, canonical matrix hashes, full RNG kinds, raw final `.Random.seed` states, and final state hashes must agree.
- The original reference wrapper retains seed initialization and `on.exit` restoration. Only its final `force(code)` expression is instrumented to capture the state after generation. The four original sampler bodies and formal arguments must be identical to those used by the factory. The capture adds no draws and never assigns to `.Random.seed`.
- One regular LMCI N=60/J=3 sample receives B=2,000 and B=50,000 BB and NPB draws under identical domain seeds, using chunk sizes 7 and 257. Their first 2,000 H values must have identical undefined-draw masks and differ by no more than 1e-12. Exact equality is reported separately.
- The same LMCI job is evaluated twice at main B=2,000. Endpoint rows must match after adapter timings are removed; sample diagnostics and final RNG lineage must match exactly. The normal result validator checks complete method rows and status/definedness contracts. Invalid output types and `PACKAGE_ERROR`/`NUMERIC_ERROR` cause failure. Scientific refusal states and warnings remain visible in the receipt.
- Every seeded operation, and the full smoke, must restore the caller's RNG kind and state.

There are four distinct DGP jobs, four factory/reference parity pairs, two repeat evaluations of one of those jobs, and 52,000 draws per prefix domain on one small sample. No other scheduled jobs are executed. The result proves implementation parity under the pinned Phase 6 runtime. It does not establish historical SF04 matrix identity, interval coverage, or production readiness by itself.

The minimal payload must include the smoke script, this readme, the fixed spec files and two original DGP source files referenced by the supplied manifest, `R/sample-factory.R`, the common method modules, and `R/runner.R`. The protocol builder must add both cloud files to the input manifest before locking its hash. Credentials and SF03 outcomes are not inputs.
