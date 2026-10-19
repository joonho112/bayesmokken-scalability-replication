# Phase5 runner extension: fixed matrices/arithmetic draw vectors only.
script_arg<-grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)
script<-normalizePath(sub('^--file=','',script_arg[1L]),mustWork=TRUE)
study<-dirname(dirname(script))
for(module in c('method-interface.R','mokken-wald.R','npb-bca.R','legacy-adapters.R','runner.R'))source(file.path(study,'R',module))
source(file.path(study,'tests/fixtures/binary-fixtures.R'))
had_seed<-exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
old_seed<-if(had_seed)get('.Random.seed',envir=.GlobalEnv,inherits=FALSE)else NULL
old_kind<-RNGkind();old_options<-options()
checks<-list();check<-function(name,value){checks[[name]]<<-isTRUE(value);if(!isTRUE(value))stop(paste('FAILED:',name))}
throws<-function(operation,pattern=NULL){error<-tryCatch({operation();NULL},error=identity)
  inherits(error,'error')&&(is.null(pattern)||grepl(pattern,conditionMessage(error)))}
work<-file.path(study,'tests',paste0('.runner-extension-fixture-',Sys.getpid()))
if(dir.exists(work))stop('Fixture scratch already exists')
dir.create(work)
receipt_path<-file.path(study,'tests/runner-validation.json');receipt_before<-v4_runner_file_hash(receipt_path)
# Execute the earlier deterministic harness in an isolated environment, changing
# only its output filename so the historical Step4.6 receipt cannot be touched.
base_output<-paste0('tests/.runner-base-compat-',Sys.getpid(),'.json')
base_code<-readLines(file.path(study,'tests/test-runner.R'),warn=FALSE)
base_code<-gsub('tests/runner-validation.json',base_output,base_code,fixed=TRUE)
base_env<-new.env(parent=globalenv());eval(parse(text=base_code),envir=base_env)
check('schema1_49_check_backward_compatibility',base_env$report$status=='PASS'&&base_env$report$check_count==49L)
unlink(file.path(study,base_output))
check('historical49_receipt_unchanged',identical(receipt_before,v4_runner_file_hash(receipt_path)))
inputs<-data.frame(path='protocol/method-contract.yaml',sha256=v4_runner_file_hash(file.path(study,'protocol/method-contract.yaml')))
# Tiny fixed outer table deliberately straddles first50 threshold; no samples generated.
jobs<-data.frame(condition_id=rep('D-FIXED',3),replicate_id=c(1L,50L,51L),
  inner_replicates=c(3L,3L,1L))
methods<-v4_method_ids[1:4]
manifest<-v4_new_manifest(jobs,'EXTENSION_FIXTURE_ONLY',1401L,'FIXTURE-EXT-v1','fixture',
  c(2000L,10000L,50000L),inputs,method_ids=methods,extension=TRUE,mode='FIXTURE')
manifest<-v4_write_manifest(manifest,file.path(work,'D-manifest.json'))
check('schema2_explicit_version',identical(manifest$schema_version,v4_runner_extension_schema))
check('first50_three_later_one_internal_pair',nrow(manifest$seeds)==17L&&
  all(vapply(seq_len(nrow(manifest$jobs)),function(i){job<-as.list(manifest$jobs[i,,drop=FALSE]);
    nrow(v4_job_seeds(manifest,job$job_id))==if(job$replicate_id<=50L)7L else 3L},logical(1))))
check('outer_job_count_not_tripled',nrow(manifest$jobs)==3L)
check('inner_domain_seed_injectivity',length(unique(manifest$seeds$seed))==17L&&
  setequal(manifest$seed_domains,c('SAMPLE','BB','NPB','BB2','NPB2','BB3','NPB3')))
reverse<-v4_allocate_seeds(jobs[3:1,],'EXTENSION_FIXTURE_ONLY',1401L)
check('extended_seed_map_order_independent',identical(manifest$seeds,reverse$seeds))
check('analytic_inner_repetition_rejected',throws(function()v4_new_manifest(jobs,'FIXTURE',1L,
  'FIXTURE-v1','fixture',2000L,inputs,method_ids=v4_method_ids,extension=TRUE,mode='FIXTURE'),'four primary'))
check('more_than_three_inner_rejected',throws(function(){bad<-jobs;bad$inner_replicates[1]<-4L;
  v4_allocate_seeds(bad,'FIXTURE',1L)},'range'))
# Factory seed context can be inspected without invoking any sampler/seed wrapper.
job<-as.list(manifest$jobs[1,,drop=FALSE]);seeds<-v4_job_seeds(manifest,job$job_id)
context<-v4_sample_context(job,seeds)
check('factory_explicit_same_SAMPLE_scalar_seed',identical(context$sample_seed,seeds$seed[seeds$domain=='SAMPLE'])&&
  identical(context$sample_seed_key,seeds$seed_key[seeds$domain=='SAMPLE'])&&identical(context$rng_kind,v4_runner_rng))
fixture_worker<-function(job,manifest,seeds) {
  X<-v4_fixtures$X$regular;count<-v4_job_inner_count(job)
  bb<-lapply(seq_len(count),function(inner)seq(-0.4,0.7,length.out=50000)+inner/1000)
  npb<-lapply(seq_len(count),function(inner)seq(-0.3,0.8,length.out=50000)+inner/2000)
  lineage<-lapply(seq_len(nrow(seeds)),function(i)list(domain=seeds$domain[i],inner_id=v4_domain_inner(seeds$domain[i]),
    seed_key=seeds$seed_key[i],initial_scalar_seed=seeds$seed[i],rng_kind=v4_runner_rng,
    generator='FIXED_FIXTURE_NO_RANDOM_GENERATION',final_state_hash=NA_character_))
  v4_evaluate_draws(X,bb,npb,manifest,job,seeds,rng_lineage=lineage)
}
output<-file.path(work,'D-output');state<-v4_run_shard(manifest,output,'D',manifest$jobs$job_id,fixture_worker)
check('extended_shard_complete',state$status=='COMPLETE')
merged<-v4_merge_shards(manifest,output)
for(envelope in merged$jobs) {
  result<-envelope$result;job<-as.list(manifest$jobs[v4_job_index(manifest,envelope$job_id)$job_row,,drop=FALSE])
  check(paste0('same_X_every_inner_outer_',job$replicate_id),
    length(unique(vapply(result$endpoint_rows,`[[`,character(1),'sample_hash')))==1L)
  check(paste0('exact_inner_B_method_keys_outer_',job$replicate_id),
    length(result$endpoint_rows)==4L*3L*v4_job_inner_count(job))
  for(inner in seq_len(v4_job_inner_count(job)))for(B in manifest$B_grid) {
    bb<-seq(-0.4,0.7,length.out=50000)[seq_len(B)]+inner/1000
    reference<-v4_bb_intervals(bb,result$sample_diagnostics$point_estimate,nrow(v4_fixtures$X$regular))$raw
    got<-Filter(function(row)row$method_id==methods[1]&&row$B_draws==B&&row$inner_id==inner,result$endpoint_rows)[[1L]]
    check(paste0('exact_fixed_prefix_outer_',job$replicate_id,'_inner_',inner,'_B_',B),
      identical(c(got$lower,got$upper),c(reference$lower,reference$upper)))
  }
}
result<-merged$jobs[[1]]$result
bad<-result;bad$endpoint_rows[[2]]$inner_id<-bad$endpoint_rows[[1]]$inner_id;
bad$endpoint_rows[[2]]$B_draws<-bad$endpoint_rows[[1]]$B_draws;bad$endpoint_rows[[2]]$method_id<-bad$endpoint_rows[[1]]$method_id
check('duplicate_inner_endpoint_rejected',throws(function()v4_validate_job_result(bad,manifest,merged$jobs[[1]]$job_id),'duplicate'))
python<-system2('python3',c(shQuote(file.path(study,'run/check-manifest.py')),
  shQuote(attr(manifest,'manifest_path')),'--payload-root',shQuote(study),
  '--output-dir',shQuote(output),'--require-complete'),stdout=TRUE,stderr=TRUE)
check('Python_extended_seed_map_and_commit_parity',is.null(attr(python,'status')))
# Entire stored-source path uses explicit fixed inputs, never empirical outcomes.
X_path<-file.path(work,'fixed-X.rds');bb_path<-file.path(work,'fixed-BB.rds')
saveRDS(v4_fixtures$X$regular,X_path,version=3);stored_bb<-seq(-0.4,0.7,length.out=50000)
saveRDS(stored_bb,bb_path,version=3)
relative<-function(path)substring(path,nchar(study)+2L)
source<-list(source_id='FIXED-EMPIRICAL-REUSE',response_matrix=list(path=relative(X_path),sha256=v4_runner_file_hash(X_path)),
  bb_draws=list(path=relative(bb_path),sha256=v4_runner_file_hash(bb_path)),expected_n=nrow(v4_fixtures$X$regular),
  expected_J=ncol(v4_fixtures$X$regular),total_draws=50000L,original_scalar_seed=2026072611L,
  original_seed_key='FIXED-HISTORICAL-PROVENANCE-NO-SEED-EXECUTION',original_rng_kind=v4_runner_rng,
  source_run_id='FIXED-SOURCE-v1',historical_generation_runtime_seconds=NA_real_)
reuse_inputs<-rbind(inputs,data.frame(path=c(relative(X_path),relative(bb_path)),sha256=c(source$response_matrix$sha256,source$bb_draws$sha256)))
emp<-v4_new_manifest(data.frame(condition_id='E-FIXED',replicate_id=1L,source_id=source$source_id),
  'EMPIRICAL_FIXTURE_ONLY',2401L,'FIXTURE-E-v1','fixture',50000L,reuse_inputs,
  method_ids=methods,reuse_sources=list(source),mode='FIXTURE')
emp<-v4_write_manifest(emp,file.path(work,'E-manifest.json'));emp_job<-as.list(emp$jobs[1,,drop=FALSE])
check('empirical_allocates_only_fresh_NPB_seed',nrow(emp$seeds)==1L&&identical(emp$seeds$domain,'NPB'))
loaded<-v4_load_reuse_source(emp,emp_job,study)
check('stored_BB_exact_vector_identity',identical(loaded$bb_draws,stored_bb))
check('stored_response_matrix_exact_identity',identical(unname(loaded$X),unname(structure(v4_fixtures$X$regular,
  sample_spec_id=source$source_id,sample_spec_hash=source$response_matrix$sha256))))
check('stored_BB_checksums_bound',identical(loaded$provenance$bb_draws$sha256,v4_runner_file_hash(bb_path)))
reuse_worker<-function(job,manifest,seeds) {
  loaded<-v4_load_reuse_source(manifest,job,study)
  npb<-seq(-0.3,0.8,length.out=50000)
  lineages<-c(v4_reuse_lineage(loaded$provenance),list(list(domain='NPB',inner_id=1L,
    initial_scalar_seed=seeds$seed,seed_key=seeds$seed_key,rng_kind=v4_runner_rng,
    generator='FIXED_NEW_NPB_VECTOR_NO_RANDOM_GENERATION')))
  component<-list(list(component_id=paste(job$job_id,'STORED_SOURCE_LOAD',sep=':'),job_id=job$job_id,
    inner_id=1L,B_draws=50000L,component='stored_source_load',runtime_seconds=0,
    cost_scope='INPUT_LOAD_ONLY_NOT_NEW_BB_GENERATION',historical_generation_runtime_seconds=NA_real_))
  v4_evaluate_draws(loaded$X,loaded$bb_draws,npb,manifest,job,seeds,component,lineages,loaded$provenance)
}
emp_output<-file.path(work,'E-output');emp_state<-v4_run_shard(emp,emp_output,'E',emp$jobs$job_id,reuse_worker)
check('empirical_fixed_reuse_shard_complete',emp_state$status=='COMPLETE')
emp_result<-v4_merge_shards(emp,emp_output)$jobs[[1]]$result
bbrows<-Filter(function(row)grepl('BB',row$method_id,fixed=TRUE),emp_result$endpoint_rows)
check('stored_BB_rows_honest_source_label_and_hash',all(vapply(bbrows,function(row)row$draw_source=='REUSED_STORED_BB_DRAWS'&&
  row$draw_source_sha256==source$bb_draws$sha256&&row$internal_seed==source$original_scalar_seed,logical(1))))
check('stored_sample_no_new_SAMPLE_seed_claim',all(vapply(emp_result$endpoint_rows,function(row)is.na(row$sample_seed)&&row$sample_seed_key=='',logical(1))))
check('stored_BB_no_new_generation_component',all(!vapply(emp_result$timing_components,function(component)
  grepl('bb_generation',component$component,fixed=TRUE),logical(1))))
check('historical_BB_cost_unknown_remains_NA',is.na(emp_result$timing_components[[1]]$historical_generation_runtime_seconds))
check('stored_input_lineages_appear_once',setequal(vapply(emp_result$rng_lineage,`[[`,character(1),'domain'),c('SAMPLE_REUSED','BB_REUSED','NPB')))
emp_python<-system2('python3',c(shQuote(file.path(study,'run/check-manifest.py')),shQuote(attr(emp,'manifest_path')),
  '--payload-root',shQuote(study),'--output-dir',shQuote(emp_output),'--require-complete'),stdout=TRUE,stderr=TRUE)
check('Python_stored_source_seed_and_checksum_parity',is.null(attr(emp_python,'status')))
# Corrupt the deterministic stored fixture and verify refusal before reuse.
bytes<-readBin(bb_path,'raw',file.info(bb_path)$size);connection<-file(bb_path,'ab');writeBin(as.raw(0),connection);close(connection)
check('stored_source_checksum_corruption_rejected',throws(function()v4_load_reuse_source(emp,emp_job,study),'checksum'))
writeBin(bytes,bb_path)
check('extension_stochastic_worker_still_GCP_guarded',throws(function()v4_replication_worker(emp_job,emp,emp$seeds,NULL,NULL),'verified GCP'))
check('RNGkind_unchanged',identical(old_kind,RNGkind()))
check('random_seed_unchanged',identical(had_seed,exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))&&
  (!had_seed||identical(old_seed,get('.Random.seed',envir=.GlobalEnv,inherits=FALSE))))
check('session_options_unchanged',identical(old_options,options()))
check('historical49_receipt_still_unchanged',identical(receipt_before,v4_runner_file_hash(receipt_path)))
report<-list(schema_version='paperA-v4-runner-extension-validation-1',status='PASS',
  evidence='FIXED_PATTERN_COUNTS_ARITHMETIC_50000_DRAW_VECTORS_ONLY_NO_RNG_OR_SAMPLERS_EXECUTED',
  checks=checks,check_count=length(checks),baseline_compatibility_checks=49L,
  D_fixture_outer_jobs=3L,D_fixture_domain_seeds=17L,E_fixture_fresh_seeds=1L,
  historical49_receipt_sha256=receipt_before,cloud_stochastic_checks='NOT_EXECUTED_GCP_PHASE6_REQUIRED',
  source_sha256=as.list(setNames(vapply(file.path(study,c('R/runner.R','run/check-manifest.py','run/README.md',
    'tests/test-runner-extension.R')),v4_runner_file_hash,character(1)),
    c('R/runner.R','run/check-manifest.py','run/README.md','tests/test-runner-extension.R'))),
  python_D=paste(python,collapse='\n'),python_E=paste(emp_python,collapse='\n'),
  regeneration_command='Rscript codebase/research/v4/revision-study/tests/test-runner-extension.R')
jsonlite::write_json(report,file.path(study,'tests/runner-extension-validation.json'),auto_unbox=TRUE,pretty=TRUE,digits=17,na='null')
unlink(work,recursive=TRUE)
cat('PASS:',length(checks),'runner extension checks; 49 baseline compatibility checks\n')
