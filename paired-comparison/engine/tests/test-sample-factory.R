# Deterministic fixed-spec selector/guard tests. No sample generator is run.
# PAPER cwd: Rscript codebase/research/v4/revision-study/tests/test-sample-factory.R
paper<-normalizePath(getwd(),mustWork=TRUE)
E<-file.path(paper,'codebase/research/v4/revision-study')
kind_before<-RNGkind();had_seed<-exists('.Random.seed',.GlobalEnv,inherits=FALSE)
seed_before<-if(had_seed)get('.Random.seed',.GlobalEnv,inherits=FALSE) else NULL
source(file.path(E,'R/sample-factory.R'))
stopifnot(requireNamespace('digest',quietly=TRUE),requireNamespace('jsonlite',quietly=TRUE))
negative<-function(operation,pattern) {
  result<-tryCatch({operation();NULL},error=identity)
  stopifnot(inherits(result,'error'),grepl(pattern,conditionMessage(result),fixed=TRUE))
  TRUE
}
checks<-list(source_does_not_create_RNG_state=identical(kind_before,RNGkind()) &&
  identical(had_seed,exists('.Random.seed',.GlobalEnv,inherits=FALSE)))
core_file<-'codebase/research/v4/revision-study/protocol/core-specs.rds'
matched_file<-'codebase/research/v4/revision-study/protocol/matched-specs.rds'
core<-readRDS(file.path(paper,core_file));matched<-readRDS(file.path(paper,matched_file))
core_sha<-v4_factory_file_hash(file.path(paper,core_file))
matched_sha<-v4_factory_file_hash(file.path(paper,matched_file))
descriptors<-lapply(names(core),function(key) {
  spec<-core[[key]]
  list(condition_id=key,spec_file=core_file,spec_key=key,spec_file_sha256=core_sha,
    sample_spec_id=key,sample_spec_hash=v4_factory_spec_hash(spec,
      'SHA256_OF_R_SERIALIZE_VERSION3_UNCOMPRESSED_BYTES'),
    spec_hash_convention='SHA256_OF_R_SERIALIZE_VERSION3_UNCOMPRESSED_BYTES',
    n=spec$revision_design$n,J=spec$J)
})
descriptors<-c(descriptors,lapply(matched$conditions,function(condition) {
  list(condition_id=condition$condition_id,spec_file=matched_file,
    spec_key=condition$sample_spec_id,spec_file_sha256=matched_sha,
    sample_spec_id=condition$sample_spec_id,sample_spec_hash=condition$sample_spec_hash,
    spec_hash_convention='SHA256_OF_CANONICAL_JSON_V1',n=condition$n,J=condition$J)
}))
sensitivity_count<-0L;sensitivity_file<-'codebase/research/v4/revision-study/protocol/sensitivity-specs.rds'
if(file.exists(file.path(paper,sensitivity_file))) {
  sensitivity<-readRDS(file.path(paper,sensitivity_file))
  sensitivity_sha<-v4_factory_file_hash(file.path(paper,sensitivity_file))
  sensitivity_count<-length(sensitivity$conditions)
  descriptors<-c(descriptors,lapply(sensitivity$conditions,function(condition) {
    list(condition_id=condition$condition_id,spec_file=sensitivity_file,
      spec_key=condition$sample_spec_id,spec_file_sha256=sensitivity_sha,
      sample_spec_id=condition$sample_spec_id,sample_spec_hash=condition$sample_spec_hash,
      spec_hash_convention='SHA256_OF_CANONICAL_JSON_V1',n=condition$n,J=condition$J)
  }))
}
validation<-v4_factory_validate_descriptors(descriptors,paper)
checks$all_core_32_and_matched_10_descriptors<-nrow(validation)==42L+sensitivity_count
if(sensitivity_count>0L) {
  checks$all_sensitivity_12_descriptors<-sensitivity_count==12L &&
    all(validation$actual_spec_hash[seq.int(43L,nrow(validation))]==
      vapply(sensitivity$conditions,`[[`,character(1),'sample_spec_hash'))
}
checks$all_four_family_dispatches<-setequal(unique(validation$family_id),
  c('DGP-LMCI-v1','DGP-HMTC-v1','DGP-AQNE-v1','DGP-CLDM-v1'))
checks$actual_hashes_match_locked_matched_bundle<-all(validation$actual_spec_hash[33:42]==
  vapply(matched$conditions,`[[`,character(1),'sample_spec_hash'))
before<-v4_factory_cache_receipt()
repeated<-v4_factory_validate_descriptors(descriptors,paper)
after<-v4_factory_cache_receipt()
file_count<-2L+as.integer(sensitivity_count>0L)
checks$cached_files_read_once<-before$RDS_reads==file_count && after$RDS_reads==file_count &&
  before$source_reads==2L && after$source_reads==2L && identical(validation,repeated)
checks$cached_descriptors_reused<-after$descriptor_cache_hits-before$descriptor_cache_hits==nrow(validation)
base<-descriptors[[1L]]
alias<-base;alias$condition_id<-'DETERMINISTIC-FIXED-SPEC-ALIAS'
alias_record<-v4_factory_select_spec(alias,paper)
checks$new_condition_can_reference_existing_fixed_spec<-identical(
  alias_record$actual_spec_hash,base$sample_spec_hash)
changed<-base;changed$sample_spec_hash<-paste(rep('0',64),collapse='')
checks$bad_spec_hash_rejected<-negative(function()v4_factory_select_spec(changed,paper),
  'specification content hash mismatch')
changed<-base;changed$spec_file_sha256<-paste(rep('0',64),collapse='')
checks$bad_RDS_hash_rejected<-negative(function()v4_factory_select_spec(changed,paper),
  'RDS file checksum mismatch')
changed<-base;changed$spec_key<-'MISSING_FIXED_KEY';changed$sample_spec_id<-changed$spec_key
checks$missing_spec_key_rejected<-negative(function()v4_factory_select_spec(changed,paper),
  'specification key not found')
changed<-base;changed$sample_spec_id<-'INCORRECT_SPEC_ID'
checks$wrong_spec_ID_rejected<-negative(function()v4_factory_select_spec(changed,paper),
  'Specification ID differs from locked specification key')
changed<-base;changed$J<-base$J+1L
checks$wrong_dimensions_rejected<-negative(function()v4_factory_select_spec(changed,paper),
  'dimensions/item IDs mismatch')
changed<-base;changed$spec_file<-'../forbidden.rds'
checks$path_traversal_rejected<-negative(function()v4_factory_select_spec(changed,paper),
  'Unsafe project-relative specification path')
changed<-base;changed$spec_file<-file.path(paper,core_file)
checks$absolute_path_rejected<-negative(function()v4_factory_select_spec(changed,paper),
  'Unsafe project-relative specification path')
checks$duplicate_conditions_rejected<-negative(function()
  v4_factory_conditions(list(base,base)),'Duplicate sample condition descriptors')
job<-list(condition_id=base$condition_id,sample_seed=1L,sample_seed_key='DETERMINISTIC_GUARD_TEST',
  rng_kind=v4_factory_rng)
checks$explicit_seed_context_validates<-isTRUE(v4_factory_validate_job_context(job))
bad_job<-job;bad_job$rng_kind<-c('Mersenne-Twister','Inversion','Rejection')
checks$wrong_explicit_RNG_contract_rejected<-negative(function()
  v4_factory_validate_job_context(bad_job),'RNG kind differs from locked contract')
checks$missing_seed_context_rejected<-negative(function()
  v4_factory_validate_job_context(list(condition_id=base$condition_id)),
  'Runner must supply explicit sample seed context')
# No sampler dispatch occurs: the real local/GCP platform guard is first.
checks$local_sample_factory_guard<-negative(function()v4_sample_factory(job,descriptors),
  'Sample generation is allowed only on verified GCP Linux')
forced<-FALSE
checks$local_seed_delegate_guard<-negative(function()
  v4_factory_delegate_seed(1L,{forced<<-TRUE}),
  'Sample generation is allowed only on verified GCP Linux')
checks$delegate_code_not_forced_locally<-identical(forced,FALSE)
authority<-v4_factory_load_sources(paper)
checks$cloud_recalibration_guard<-negative(function()
  authority$p6_make_lmci_spec('DGP-LMCI-v1-SF04',3L,.3),
  'constructor/calibration calls are forbidden')
original<-new.env(parent=baseenv())
for(path in v4_factory_sources$path)sys.source(file.path(paper,path),envir=original)
samplers<-c('p6_sample_lmci','p6_sample_hmtc','p6_sample_aqne','p6_sample_cldm')
checks$original_sampler_bodies_and_formals_identical<-all(vapply(samplers,function(name)
  identical(body(authority[[name]]),body(original[[name]])) &&
    identical(formals(authority[[name]]),formals(original[[name]])),logical(1)))
checks$delegating_wrapper_is_bound<-identical(authority$p6_with_scalar_seed,
  v4_factory_delegate_seed)
checks$original_source_hashes_unchanged<-all(vapply(v4_factory_sources$path,
  function(path)v4_factory_file_hash(file.path(paper,path)),character(1))==v4_factory_sources$sha256)
seed_after<-if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))
  get('.Random.seed',.GlobalEnv,inherits=FALSE) else NULL
checks$RNGkind_and_Random_seed_unchanged<-identical(kind_before,RNGkind()) &&
  identical(seed_before,seed_after) && identical(had_seed,
    exists('.Random.seed',.GlobalEnv,inherits=FALSE))
cache<-v4_factory_cache_receipt()
checks$zero_sampler_delegations<-cache$stochastic_sampler_delegations==0L
stopifnot(all(unlist(checks)))
receipt<-list(schema_version='paperA-v4-sample-factory-validation-1',step_id='5.5',
  status='PASS_DETERMINISTIC_GCP_RANDOM_PARITY_PENDING_PHASE6',
  local_R=as.character(getRversion()),tested_descriptors=nrow(validation),
  core_conditions=32L,matched_conditions=10L,sensitivity_conditions=sensitivity_count,
  source_hashes=v4_factory_sources,checks=checks,cache=cache,
  actual_spec_checks=validation,
  factory_sha256=v4_factory_file_hash(file.path(E,'R/sample-factory.R')),
  test_sha256=v4_factory_file_hash(file.path(E,'tests/test-sample-factory.R')),
  limitations='No local sampler invocation or draw parity. All4 original sampler bodies/formals are unchanged; only scalar-seed wrapper delegates to verified initialized runner context. Actual sampled-matrix parity and post-generation state hash must be checked in GCP Phase6.')
jsonlite::write_json(receipt,file.path(E,'tests/sample-factory-validation.json'),
  auto_unbox=TRUE,pretty=TRUE,digits=17,na='null',null='null')
cat(sprintf('PASS: %d descriptors, all4 families, cached verified files, seed/platform guards; zero RNG draws\n',
  nrow(validation)))
