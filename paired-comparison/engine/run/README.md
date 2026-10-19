# Step 4.6 runner scaffold

`R/runner.R` defines the manifest, paired endpoint worker, shard publication, and
RDS merger. Sourcing it consumes no randomness. The mandatory cloud entry point
is `run/run-shard.R`; the read-only independent checker is
`run/check-manifest.py`. No cloud job has been submitted by these files.

## Inputs to the Phase 5 lock

Call `v4_new_manifest()` with the complete finite condition/replicate table,
protocol revision, phase (`pilot`, `production`, or `empirical`), B grid, method
list, serialized condition specifications, and an explicit minimal relative
path/SHA-256 payload table. Supply the seed namespace, positive scalar seed
start, and any excluded historical seed ranges. These scientific inputs are
not finalized by this scaffold. `conditions` is passed unchanged to the locked
factory; a job may also carry `sample_spec_id`/`sample_spec_hash`. The factory can
attach those attributes to its returned binary matrix. They are retained in
sample diagnostics. No sealed outcomes or SF03 inputs are required.

The factory must define `v4_sample_factory(job, conditions)`, returning one
complete binary response matrix. Its definition and all required helper files
must be checksummed payload inputs. Retain only the relative project shape
needed by the deterministic legacy adapters' source map; include those frozen
helper files if screened diagnostics are requested. Do not transfer the entire
project. The entry point, every executing runner/method module, contract, and
factory must be in the checksummed payload.

`v4_write_manifest()` writes an immutable JSON file and byte SHA-256 sidecar.
R/Python validators check the complete schedule and seed map. An R manifest
loaded by `v4_read_manifest()` gets a hash-bound per-worker environment index for
constant-time job/seed lookup. In-memory manifest changes are rejected too.

## RNG and pairing

The positive signed 31-bit scalar seeds are injectively assigned by sorted
canonical full-manifest domain key, plus configurable seed start. The mapping
is materialized in the manifest and does not depend on worker count, shard
assignment, or job order. Range overflow, duplicate keys, duplicate seeds, and
excluded historical ranges cause validation failure. A changed schedule gets a
new manifest lock; it is not an append to an existing seed allocation.

Separate domains `SAMPLE`, `BB`, and `NPB` use the full RNG triple
`L'Ecuyer-CMRG / Inversion / Rejection`. One sample serves all methods. Raw and
calibrated BB share the same maximum-B draw vector; NPB percentile and BCa share
the same NPB vector. B sensitivity uses prefixes of those draw-major vectors.
The maximum-B generation costs are recorded once and linked endpoint component
costs preserve shared calls. Combined legacy calls have a combined measured
cost; their adapters' unavailable individual timings stay NA.

The baseline schema1 main/prefix path retains one BB/NPB seed pair per sample.
Phase 5's optional schema2 extension materializes independent pairs as described
below, preserving the same outer response matrix.

The stochastic worker, seed wrapper, and both draw generators require a token
from successful GCP Linux metadata verification. The cloud CLI rejects fixture
manifests and verifies GCP before loading the DGP factory. Random generators
have not been executed locally. Actual prefix/ABI/stochastic smoke verification
remains a Phase 6 GCP task.

## Shards, publication, restart, and merge

Cloud use (after Phase 5 lock and Phase 6 environment verification):

```sh
Rscript run/run-shard.R MANIFEST.json OUTPUT_DIR SHARD_ID JOB_IDS.txt PAYLOAD_ROOT SAMPLE_FACTORY.R
python3 run/check-manifest.py MANIFEST.json --payload-root PAYLOAD_ROOT --output-dir OUTPUT_DIR --require-complete
```

A newline-separated job-ID list selects work from the complete manifest. The
output directory binds to one manifest hash. Each shard has a single-writer
lock and an exact hash/assignment checkpoint. Per-job owner locks also prevent
concurrent overlap between shards. Locks are never auto-stolen: after a hard
kill, verify the recorded host/PID and remote process state before manually
removing the relevant stale lock. An incomplete manifest-binding directory also
requires inspection before restart.

Each attempt has an immutable RDS payload. A same-directory atomic rename
publishes it, followed by an atomic JSON commit containing its checksum and
manifest hash. The commit is authoritative; orphan payloads without commits are
not counted as completed. A checkpoint lagging behind an already published
commit resumes without duplicate worker execution. SHA failures and changed
manifest hashes stop the run instead of silently regenerating accepted data.
Atomic rename assumes a single ordinary local/GCP persistent-disk filesystem;
these paths are not an object-storage commit protocol.

Unexpected worker exceptions are saved as `EXECUTION_ERROR`, separately from
method status/refusal rows. They are not scientific interval misses. The CLI
returns status 2 if any technical execution errors remain. The default resume
retains them; `V4_RETRY_FAILED=1` retries the identical job and seed tuple and
archives the previous failure attempt. No replacement seed or replacement
replication is allocated. Investigation remains required before final analysis.

`v4_merge_shards()` validates RDS schema, exact method/B keys, shared sample
identity, timing references, RNG lineage, missing jobs, duplicate jobs, and
checksums. Python independently validates JSON schedule/seed/commit/checkpoint
metadata and byte checksums; it does not deserialize or interpret RDS endpoint
rows. Pass every output directory once to the R merger (and repeated
`--output-dir` arguments to Python). Require completeness only when all shards
for the full finite schedule have returned.

## Deterministic verification

```sh
Rscript codebase/research/v4/revision-study/tests/test-runner.R
```

The test uses explicit binary pattern counts, arithmetic synthetic draw
vectors, and fixed fake workers. It verifies domain/range collisions, order and
shard independence, shared prefixes, status preservation, measured component
timing, failed attempts, same-seed retry, commit-before-checkpoint interruption,
writer locks, hash mismatch, duplicate/missing jobs, and corrupt output bytes.
It asserts the session RNG kind, random-seed presence/value, and options are
unchanged. The fixture namespace/count/B grid in
`tests/runner-validation.json` is explicitly not the Phase 5 scientific lock.
That historical 49-check receipt is preserved; new extension evidence has a
separate receipt.


## Phase 5 schema2: Module D independent internal seeds

Pass `extension=TRUE` to `v4_new_manifest()` and include an integer
`inner_replicates` column in the complete outer job table. Use 3 for the locked
first 50 outer replication IDs in each selected D condition, and 1 for remaining
IDs. The runner accepts counts 1 through 3; the finite Phase 5 protocol determines
which jobs receive each count. Neither worker count nor restart changes it.

Schema2 adds BB2/NPB2 and BB3/NPB3 domains for count-3 jobs to the same injective
full-manifest allocator. SAMPLE is allocated and generated **once**, then its
unchanged X is reused by every inner pair. For each pair, generate maximum B once
and use prefixes 2000/10000/50000 (or the locked supplied grid). Every endpoint
and method-detail row identifies `inner_id`; resampling rows use 1/2/3, analytic
rows use 0. The schema2 endpoint key is job/method/B/inner. Do not create extra
outer jobs to obtain internal seeds. Timing component IDs distinguish inner
calls; shared generation remains recorded once per independent stream.

For a repeated-inner D manifest, `method_ids` must contain only the four primary
resampling IDs: BB raw/calibrated and NPB percentile/BCa. Put analytic comparators
in their ordinary separate comparison manifest, where they are B-insensitive.
Single-inner jobs retain the original method API. Schema1 manifests and their
original endpoint keys remain readable. Schema2 job envelopes have output
schema2; checkpoint/commit protocols still operate on one outer job.

`v4_evaluate_draws()` accepts lists of BB/NPB vectors for count-3 deterministic
fixtures; numeric vectors remain supported for a single inner pair. The GCP
worker supplies those lists itself without calling the sample factory again.

## Explicit scalar seed for original sample factories

The two-argument factory API remains `v4_sample_factory(job, conditions)`. For
generated samples, its job context now includes:

- `job$sample_seed`: the exact manifest's positive scalar SAMPLE seed;
- `job$sample_seed_key`: its complete domain key;
- `job$rng_kind`: the configured full three-part RNG kind.

The original scalar-seed sampler may consume `job$sample_seed` directly. The
runner's GCP-only seed wrapper also starts the call with that identical scalar
seed and RNG kind, and restores the caller's RNG afterwards. Recorded lineage
contains both the configured kind and effective kind returned by the factory,
plus a final state hash. Actual original-sampler parity is a GCP Phase 6 check;
local extension checks only inspect this context and never call a sampler.

## Phase 5 schema2: Module E exact stored BB reuse

Empirical jobs have a `source_id` instead of generating a new sample. Supply
`reuse_sources` as a list (or named registry) of source records; a direct-RDS
record has this shape:

```r
list(
  source_id = 'LOCKED-EMPIRICAL',
  response_matrix = list(path = 'inventory/empirical-X.rds', sha256 = X_SHA256),
  bb_draws = list(path = 'inventory/empirical-BB-draws.rds', sha256 = BB_SHA256),
  expected_n = 337L, expected_J = 11L, total_draws = 50000L,
  original_scalar_seed = 2026072611L,
  original_seed_key = 'historical-SRS-seed-2026072611',
  original_rng_kind = c("L'Ecuyer-CMRG", 'Inversion', 'Rejection'),
  source_run_id = 'LOCKED-HISTORICAL-SRS-RUN',
  historical_generation_runtime_seconds = NA_real_
)
```

Both paths and their exact hashes must also appear in `input_files`. An optional
`fields` character vector on either input selects a nested object in its RDS;
otherwise the file must contain the direct binary matrix or direct numeric BB
vector. The loader verifies byte hashes, matrix dimensions, and stored draw count
before evaluation. It preserves matrix row/item order and the exact numeric BB
vector (or an explicitly requested B prefix). Other provenance fields, such as
original draw-table hash, remain in the stored source diagnostic record.

A stored-source job allocates **only NPB**. It does not allocate or run SAMPLE or
BB generation, and supports one stored inner vector. The GCP worker generates the
new NPB draws, paired on exactly the stored X. It records SAMPLE_REUSED and
BB_REUSED source lineages, input hashes, and the original BB scalar seed/kind.
Endpoint rows say REUSED_STORED_BB_DRAWS rather than claiming new BB generation;
sample seed fields are NA/empty. Current input loading time is distinct from
historical generation time; unknown historical cost remains NA.

Pass `payload_root` to `v4_replication_worker()` or attach it as
`attr(runtime, 'payload_root')` in the cloud entry point. The local fixture
loader is deterministic; the stochastic worker remains GCP-only even when its
sample and BB vector are reused.

Run extension validation with:

```sh
Rscript codebase/research/v4/revision-study/tests/test-runner-extension.R
```

It reruns the baseline 49 deterministic checks into a separate temporary receipt,
then checks multi-inner keys, seed injectivity, same-X pairing, fixed 50000-draw
prefixes, explicit sample seed context, exact stored-source identity, source
checksum refusals, honest reuse lineage/timing, and independent Python parity.
Only fixed fixtures are read; no empirical outcomes, samplers, RNG, or cloud
calls are needed. The new result is `tests/runner-extension-validation.json`.
