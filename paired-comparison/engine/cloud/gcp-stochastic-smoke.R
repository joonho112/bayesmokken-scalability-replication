#!/usr/bin/env Rscript
# Step 5.5 payload preparation. Execute ONLY in Phase 6 on verified GCP.
# Sourcing defines helpers; it never calls main or any random generator.
v4_smoke_assert <- function(test,message) {
  if(!isTRUE(test))stop(message,call.=FALSE)
  invisible(TRUE)
}
v4_smoke_rng_snapshot <- function() {
  present<-exists('.Random.seed',.GlobalEnv,inherits=FALSE)
  list(kind=RNGkind(),seed_present=present,
    state=if(present)get('.Random.seed',.GlobalEnv,inherits=FALSE) else NULL)
}
v4_smoke_state_hash <- function(state,run) run$v4_runner_hash(run$v4_runner_json(state))
v4_smoke_response_hash <- function(X,run) {
  X<-run$v4_validate_X(X)
  run$v4_runner_hash(run$v4_runner_json(list(n=nrow(X),J=ncol(X),
    rows=unname(split(as.vector(t(X)),rep(seq_len(nrow(X)),each=ncol(X)))))))
}
v4_smoke_package_lock <- function() {
  v4_smoke_assert(identical(as.character(getRversion()),'4.6.0'),'Smoke requires exact R 4.6.0')
  for(package in c('digest','jsonlite','mokken','boot'))v4_smoke_assert(
    requireNamespace(package,quietly=TRUE),paste('Missing smoke package:',package))
  expected<-c(mokken='3.1.2',boot='1.3-32')
  for(package in names(expected))v4_smoke_assert(
    utils::packageVersion(package)==base::package_version(expected[[package]]),
    paste('Smoke package version mismatch:',package))
  list(R=as.character(getRversion()),mokken=as.character(utils::packageVersion('mokken')),
    boot=as.character(utils::packageVersion('boot')),digest=as.character(utils::packageVersion('digest')),
    jsonlite=as.character(utils::packageVersion('jsonlite')))
}
v4_smoke_verified_source <- function(relative,root,manifest,envir,run) {
  path<-normalizePath(file.path(root,relative),mustWork=TRUE)
  v4_smoke_assert(startsWith(path,paste0(root,'/')),'Smoke source escapes payload root')
  input<-manifest$input_files[manifest$input_files$path==relative,,drop=FALSE]
  v4_smoke_assert(nrow(input)==1L &&
    identical(run$v4_runner_file_hash(path),input$sha256),
    paste('Smoke source is not in checksummed payload:',relative))
  sys.source(path,envir=envir)
  invisible(path)
}
v4_smoke_instrument_reference <- function(reference) {
  original<-reference$p6_with_scalar_seed;original_body<-body(original)
  v4_smoke_assert(is.call(original_body) && identical(original_body[[1]],as.name('{')) &&
    identical(original_body[[length(original_body)]],quote(force(code))),
    'Original scalar-seed wrapper does not end in the expected force(code) expression')
  capture<-new.env(parent=emptyenv());reference$.v4_smoke_capture<-capture
  modified<-original_body
  modified[[length(modified)]]<-quote({
    value<-force(code)
    .v4_smoke_capture$state<-get('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
    .v4_smoke_capture$kind<-RNGkind()
    value
  })
  instrumented<-original;body(instrumented)<-modified
  v4_smoke_assert(identical(formals(original),formals(instrumented)) &&
    identical(as.list(original_body)[seq_len(length(original_body)-1L)],
      as.list(body(instrumented))[seq_len(length(original_body)-1L)]),
    'Reference instrumentation changed seed initialization or restoration')
  reference$p6_with_scalar_seed<-instrumented
  list(capture=capture,only_last_force_instrumented=TRUE,
    original_wrapper_body_sha256=digest::digest(serialize(original_body,NULL,version=3),
      algo='sha256',serialize=FALSE))
}
v4_smoke_sampler <- function(family,authority) switch(family,
  'DGP-LMCI-v1'=authority$p6_sample_lmci,
  'DGP-HMTC-v1'=authority$p6_sample_hmtc,
  'DGP-AQNE-v1'=authority$p6_sample_aqne,
  'DGP-CLDM-v1'=authority$p6_sample_cldm,
  stop('Unsupported smoke DGP family',call.=FALSE))
v4_smoke_pick_jobs <- function(manifest,factory,root,run) {
  registry<-factory$v4_factory_conditions(manifest$conditions)
  scheduled<-unique(manifest$jobs$condition_id)
  v4_smoke_assert(all(scheduled %in% names(registry)),'Scheduled smoke conditions lack descriptors')
  records<-lapply(registry[scheduled],factory$v4_factory_select_spec,payload_root=root)
  v4_smoke_assert(all(vapply(records,function(r)
    identical(r$spec$revision_design$schema_version,'paperA-v4-core-design-1'),logical(1))),
    'Supply a Module A manifest containing only fixed core SF04 conditions')
  families<-c('DGP-LMCI-v1','DGP-HMTC-v1','DGP-AQNE-v1','DGP-CLDM-v1')
  result<-setNames(vector('list',length(families)),families)
  for(family in families) {
    candidates<-Filter(function(r)identical(r$spec$family_id,family) &&
      identical(r$spec$revision_design$evaluation_domain,'PRIMARY_REGULAR'),records)
    v4_smoke_assert(length(candidates)>0L,paste('Manifest lacks regular representative:',family))
    order_id<-order(vapply(candidates,function(r)r$descriptor$n,integer(1)),
      vapply(candidates,function(r)r$descriptor$J,integer(1)),names(candidates),method='radix')
    record<-candidates[[order_id[1L]]]
    rows<-manifest$jobs[manifest$jobs$condition_id==record$descriptor$condition_id,,drop=FALSE]
    row<-rows[order(rows$replicate_id)[1L],,drop=FALSE];job<-as.list(row)
    v4_smoke_assert(!run$v4_job_reuses(job) && run$v4_job_inner_count(job)==1L,
      'Smoke representative must be one generated sample with one inner draw vector')
    seeds<-run$v4_job_seeds(manifest,job$job_id)
    result[[family]]<-list(job=job,seeds=seeds,record=record,
      context=run$v4_sample_context(job,seeds))
  }
  result
}
v4_smoke_compare_prefix <- function(short,long,tolerance=1e-12) {
  v4_smoke_assert(is.numeric(short) && is.null(dim(short)) && length(short)==2000L &&
    is.numeric(long) && is.null(dim(long)) && length(long)==50000L &&
    all(is.na(short)|is.finite(short)) && all(is.na(long)|is.finite(long)),
    'Prefix test returned invalid draw-vector types or infinite draws')
  prefix<-long[seq_len(2000L)]
  v4_smoke_assert(identical(is.na(short),is.na(prefix)),'Prefix undefined-draw masks differ')
  finite<-is.finite(short)
  delta<-if(any(finite))max(abs(short[finite]-prefix[finite])) else 0
  v4_smoke_assert(delta<=tolerance,'Draw-major prefix H values exceed numeric tolerance')
  list(short_B=2000L,long_B=50000L,prefix_exact=identical(short,prefix),
    maximum_finite_H_difference=delta,tolerance=tolerance,
    defined_short=sum(finite),defined_long=sum(is.finite(long)),
    undefined_mask_identical=TRUE)
}
v4_smoke_validate_endpoint_types <- function(result,run) {
  for(row in result$endpoint_rows) {
    for(field in c('point_estimate','lower','upper','interval_length','denominator_mass'))
      v4_smoke_assert(is.numeric(row[[field]]) && length(row[[field]])==1L,
        paste('Invalid endpoint numeric type:',field))
    v4_smoke_assert(is.logical(row$interval_defined) && length(row$interval_defined)==1L &&
      !is.na(row$interval_defined) && is.character(row$status) && length(row$status)==1L &&
      is.character(row$warning_messages) && is.character(row$error_message) &&
      length(row$error_message)==1L,'Invalid endpoint status/message types')
    v4_smoke_assert(!row$status %in% c('PACKAGE_ERROR','NUMERIC_ERROR'),
      paste('Smoke endpoint engine/package error:',row$method_id,row$status,row$error_message))
  }
  invisible(TRUE)
}
v4_stochastic_smoke_main <- function(payload_root,module_A_manifest,report_path) {
  root<-normalizePath(payload_root,mustWork=TRUE)
  study_relative<-'codebase/research/v4/revision-study'
  run<-new.env(parent=globalenv())
  # runner.R contains definitions only. This is the sole bootstrap source;
  # its bytes must subsequently match the supplied manifest before any draws.
  runner_path<-normalizePath(file.path(root,study_relative,'R/runner.R'),mustWork=TRUE)
  v4_smoke_assert(startsWith(runner_path,paste0(root,'/')),'Runner escapes payload root')
  sys.source(runner_path,envir=run)
  runtime<-run$v4_verify_gcp() # FIRST executable stochastic gate: before all RNG
  run$v4_require_gcp(runtime)
  caller_initial_RNG<-v4_smoke_rng_snapshot()
  v4_smoke_assert(!file.exists(report_path),'Refusing to overwrite an existing smoke receipt')
  report<-list(schema_version='paperA-v4-gcp-stochastic-smoke-1',
    status='RUNNING',execution_phase='6',prepared_in_step='5.5',
    scientific_scope='Implementation parity and reproducibility smoke; no coverage inference, no certification of historical SF04 response-matrix identity.',
    original_response_matrix_replay_certified=FALSE,
    started_UTC=format(Sys.time(),tz='UTC',usetz=TRUE),
    GCP=list(platform=runtime$platform,instance_id=runtime$instance_id,
      project_id=runtime$project_id,zone=runtime$zone))
  failure<-NULL
  tryCatch({
    report$package_versions<-v4_smoke_package_lock()
    # Verify the manifest bytes and payload BEFORE loading method definitions.
    # Full runner validation needs their method-ID constants, so this first
    # read only extracts the checksummed input table; it cannot trigger draws.
    manifest_hash<-run$v4_runner_file_hash(module_A_manifest)
    sidecar<-paste0(module_A_manifest,'.sha256')
    v4_smoke_assert(file.exists(sidecar) &&
      identical(trimws(readLines(sidecar,warn=FALSE)),manifest_hash),
      'Smoke manifest SHA-256 sidecar mismatch')
    manifest<-jsonlite::fromJSON(module_A_manifest,simplifyVector=FALSE)
    manifest$input_files<-run$v4_runner_rows(manifest$input_files)
    v4_smoke_assert(all(c('path','sha256') %in% names(manifest$input_files)) &&
      nrow(manifest$input_files)>0L && !anyDuplicated(manifest$input_files$path),
      'Smoke manifest lacks an explicit unique input checksum table')
    run$v4_verify_payload(manifest,root)
    inputs<-manifest$input_files
    runner_relative<-paste0(study_relative,'/R/runner.R')
    row<-inputs[inputs$path==runner_relative,,drop=FALSE]
    v4_smoke_assert(nrow(row)==1L && identical(run$v4_runner_file_hash(runner_path),row$sha256),
      'Bootstrapped runner is absent from checksummed payload')
    script_relative<-paste0(study_relative,'/cloud/gcp-stochastic-smoke.R')
    v4_smoke_assert(sum(inputs$path==script_relative)==1L,
      'Smoke script must belong to the checksummed minimal payload')
    for(module in c('method-interface.R','mokken-wald.R','npb-bca.R','legacy-adapters.R'))
      v4_smoke_verified_source(paste0(study_relative,'/R/',module),root,manifest,run,run)
    # Now validate the complete schedule and seed map through the runner.
    manifest<-run$v4_read_manifest(module_A_manifest)
    v4_smoke_assert(manifest$mode=='GCP' && manifest$phase %in% c('pilot','production') &&
      identical(as.integer(manifest$B_grid),2000L) &&
      setequal(manifest$method_ids,c('V4-BB-ET-T8-v1','V4-BB-CAL-G025-T8-v1',
        'V4-NPB-ET-T8-v1','V4-NPB-BCA-BOOT-v1','V4-MOKKEN-WALD-v1',
        'V4-MOKKEN-RP-v1','V4-DIAG-SCREENED-IF-WALD-v1','V4-DIAG-SCREENED-BB-BCA-v1')),
      'Smoke requires the complete Module A method set and main B=2000')
    factory<-new.env(parent=run)
    v4_smoke_verified_source(paste0(study_relative,'/R/sample-factory.R'),root,manifest,factory,run)
    factory$v4_factory_bind(root,runtime)
    report$manifest_hash<-attr(manifest,'manifest_hash')
    report$manifest_phase<-manifest$phase
    report$payload_inputs_verified<-nrow(inputs)
    report$session_info<-capture.output(utils::sessionInfo())
    representatives<-v4_smoke_pick_jobs(manifest,factory,root,run)
    # Source pristine original functions separately and instrument only the
    # wrapper's final force(code). Original initialization and on.exit remain.
    reference<-new.env(parent=baseenv())
    for(path in factory$v4_factory_sources$path)
      v4_smoke_verified_source(path,root,manifest,reference,run)
    instrumentation<-v4_smoke_instrument_reference(reference)
    report$reference_instrumentation<-instrumentation[setdiff(names(instrumentation),'capture')]
    authority<-factory$v4_factory_load_sources(root)
    sampler_names<-c('p6_sample_lmci','p6_sample_hmtc','p6_sample_aqne','p6_sample_cldm')
    v4_smoke_assert(all(vapply(sampler_names,function(name)
      identical(body(authority[[name]]),body(reference[[name]])) &&
        identical(formals(authority[[name]]),formals(reference[[name]])),logical(1))),
      'Factory modified an original sampler body or formal argument')
    report$original_sampler_bodies_and_formals_unchanged<-TRUE
    initial<-caller_initial_RNG
    v4_smoke_assert(identical(initial,v4_smoke_rng_snapshot()),
      'Package/source loading changed caller RNG state before generation')
    report$package_and_source_loading_RNG_unchanged<-TRUE
    report$DGP_parity<-list();samples<-list()
    for(family in names(representatives)) {
      representative<-representatives[[family]];job<-representative$context
      observed<-new.env(parent=emptyenv());before<-v4_smoke_rng_snapshot()
      generated<-run$v4_with_seed(job$sample_seed,runtime,function() {
        X<-factory$v4_sample_factory(job,manifest$conditions)
        observed$state<-get('.Random.seed',.GlobalEnv,inherits=FALSE)
        observed$kind<-RNGkind();X
      })
      v4_smoke_assert(identical(before,v4_smoke_rng_snapshot()),'Factory runner RNG restoration failed')
      original_X<-v4_smoke_sampler(family,reference)(representative$record$spec,
        representative$record$descriptor$n,job$sample_seed)
      v4_smoke_assert(identical(before,v4_smoke_rng_snapshot()),'Original wrapper RNG restoration failed')
      X<-generated$value;captured<-instrumentation$capture
      equal_matrix<-identical(dim(X),dim(original_X)) &&
        identical(as.vector(X),as.vector(original_X)) && identical(colnames(X),colnames(original_X))
      reference_hash<-v4_smoke_state_hash(captured$state,run)
      v4_smoke_assert(equal_matrix && identical(observed$state,captured$state) &&
        identical(observed$kind,run$v4_runner_rng) && identical(captured$kind,run$v4_runner_rng) &&
        identical(generated$effective_rng_kind,run$v4_runner_rng) &&
        identical(generated$final_state_hash,reference_hash) &&
        identical(generated$final_state_hash,v4_smoke_state_hash(observed$state,run)),
        paste('DGP matrix or actual post-generation RNG-state parity failed:',family))
      sample_hash<-v4_smoke_response_hash(X,run)
      v4_smoke_assert(identical(sample_hash,v4_smoke_response_hash(original_X,run)),
        'Canonical sample fingerprints differ')
      report$DGP_parity[[family]]<-list(job_id=job$job_id,condition_id=job$condition_id,
        n=nrow(X),J=ncol(X),sample_seed=job$sample_seed,sample_seed_key=job$sample_seed_key,
        sample_hash=sample_hash,spec_hash=representative$record$actual_spec_hash,
        matrix_exact=TRUE,raw_final_state_exact=TRUE,final_state_hash=generated$final_state_hash,
        final_state=observed$state,full_RNG_kind=observed$kind,RNG_restored=TRUE)
      samples[[family]]<-X
    }
    # One smallest regular LMCI sample only; two draw vectors per domain.
    representative<-representatives[['DGP-LMCI-v1']];X<-samples[['DGP-LMCI-v1']]
    v4_smoke_assert(nrow(X)==60L && ncol(X)==3L,
      'Bounded prefix smoke requires the existing regular LMCI N60/J3 representative')
    report$draw_prefix<-list()
    for(domain in c('BB','NPB')) {
      seed<-representative$seeds$seed[representative$seeds$domain==domain]
      generator<-if(domain=='BB')run$v4_generate_bb else run$v4_generate_npb
      before<-v4_smoke_rng_snapshot()
      short<-run$v4_with_seed(seed,runtime,function()generator(X,2000L,runtime,chunk_size=7L))
      v4_smoke_assert(identical(before,v4_smoke_rng_snapshot()),'Short-prefix RNG restoration failed')
      long<-run$v4_with_seed(seed,runtime,function()generator(X,50000L,runtime,chunk_size=257L))
      v4_smoke_assert(identical(before,v4_smoke_rng_snapshot()) &&
        identical(short$effective_rng_kind,run$v4_runner_rng) &&
        identical(long$effective_rng_kind,run$v4_runner_rng),'Long-prefix RNG restoration/kind failed')
      report$draw_prefix[[domain]]<-c(v4_smoke_compare_prefix(short$value,long$value),
        list(seed=seed,short_chunk=7L,long_chunk=257L,
          short_final_state_hash=short$final_state_hash,long_final_state_hash=long$final_state_hash,
          full_RNG_kind=long$effective_rng_kind,RNG_restored=TRUE))
    }
    before<-v4_smoke_rng_snapshot();job<-representative$job
    repeated<-lapply(seq_len(2L),function(attempt) {
      result<-run$v4_replication_worker(job,manifest,representative$seeds,
        factory$v4_sample_factory,runtime,payload_root=root)
      run$v4_validate_job_result(result,manifest,job$job_id)
      v4_smoke_validate_endpoint_types(result,run)
      v4_smoke_assert(identical(before,v4_smoke_rng_snapshot()),'Replication worker RNG restoration failed')
      result
    })
    stable_endpoints<-function(result)lapply(result$endpoint_rows,function(row)
      row[setdiff(names(row),'adapter_runtime_seconds')])
    v4_smoke_assert(identical(stable_endpoints(repeated[[1L]]),stable_endpoints(repeated[[2L]])) &&
      identical(repeated[[1L]]$sample_diagnostics,repeated[[2L]]$sample_diagnostics) &&
      identical(repeated[[1L]]$rng_lineage,repeated[[2L]]$rng_lineage),
      'Repeated same-seed worker endpoint, sample, or RNG-lineage mismatch')
    v4_smoke_assert(identical(repeated[[1L]]$sample_diagnostics$sample_hash,
      report$DGP_parity[['DGP-LMCI-v1']]$sample_hash),
      'Worker sample differs from independently checked factory sample')
    report$worker_repeat<-list(job_id=job$job_id,attempts=2L,main_B=2000L,
      endpoint_rows_per_attempt=length(repeated[[1L]]$endpoint_rows),
      endpoints_identical_ignoring_adapter_runtime=TRUE,sample_diagnostics_identical=TRUE,
      RNG_lineage_identical=TRUE,RNG_restored=TRUE,
      method_statuses=lapply(repeated[[1L]]$endpoint_rows,function(row)
        list(method_id=row$method_id,status=row$status,warnings=row$warning_messages)),
      sample_hash=repeated[[1L]]$sample_diagnostics$sample_hash)
    v4_smoke_assert(identical(initial,v4_smoke_rng_snapshot()),'Full smoke changed caller RNG state')
    report$caller_RNG_state_restored<-TRUE
    report$finite_scope<-list(distinct_DGP_jobs=4L,factory_parity_generations=4L,
      original_reference_generations=4L,repeated_worker_generations=2L,
      prefix_domains=2L,prefix_sample_n=60L,prefix_sample_J=3L,
      prefix_draws_per_domain=52000L,main_worker_B=2000L,
      no_full_production_schedule_execution=TRUE)
    report$factory_cache<-factory$v4_factory_cache_receipt()
    report$status<-'PASS'
  },error=function(error) {
    failure<<-conditionMessage(error);report$status<<-'FAIL';report$error_message<<-failure
  })
  report$finished_UTC<-format(Sys.time(),tz='UTC',usetz=TRUE)
  v4_smoke_assert(requireNamespace('jsonlite',quietly=TRUE),
    'Smoke failed and jsonlite is unavailable; preserve console error and rerun with a new report path')
  run$v4_runner_atomic(report_path,function(path)jsonlite::write_json(report,path,
    auto_unbox=TRUE,pretty=TRUE,digits=17,na='null',null='null'))
  if(!is.null(failure))stop(paste('GCP smoke FAIL:',failure),call.=FALSE)
  cat('PASS: four-family sample/state parity, BB/NPB prefixes, repeated worker endpoints\n')
  invisible(report)
}
if(sys.nframe()==0L) {
  arguments<-commandArgs(trailingOnly=TRUE)
  if(length(arguments)!=3L)stop('Usage: Rscript gcp-stochastic-smoke.R PAYLOAD_ROOT MODULE_A_MANIFEST REPORT.json')
  v4_stochastic_smoke_main(arguments[1L],arguments[2L],arguments[3L])
}
