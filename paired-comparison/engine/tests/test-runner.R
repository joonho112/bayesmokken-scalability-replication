# Exact Step 4.6 deterministic checks. No RNG/seed/resampling/DGP is executed.
script_arg<-grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)
script<-normalizePath(sub('^--file=','',script_arg[1L]),mustWork=TRUE)
study<-dirname(dirname(script))
for(module in c('method-interface.R','mokken-wald.R','npb-bca.R','legacy-adapters.R','runner.R'))
  source(file.path(study,'R',module))
source(file.path(study,'tests/fixtures/binary-fixtures.R'))
had_seed<-exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
old_seed<-if(had_seed)get('.Random.seed',envir=.GlobalEnv,inherits=FALSE) else NULL
old_kind<-RNGkind();old_options<-options()
checks<-list()
check<-function(name,value){checks[[name]]<<-isTRUE(value);if(!isTRUE(value))stop(paste('FAILED:',name))}
throws<-function(operation,pattern=NULL){e<-tryCatch({operation();NULL},error=identity)
  inherits(e,'error') && (is.null(pattern)||grepl(pattern,conditionMessage(e)))}
# A fixed scratch name, then process-specific suffix, avoids random temp names.
work<-file.path(study,'tests',paste0('.runner-fixture-',Sys.getpid()))
if(dir.exists(work))stop('Fixture scratch exists; inspect before deleting')
dir.create(work)
jobs<-data.frame(condition_id=c('fixed-b','fixed-a','fixed-a','fixed-b'),replicate_id=c(2L,1L,2L,1L))
inputs<-data.frame(path='protocol/method-contract.yaml',sha256=v4_runner_file_hash(file.path(study,'protocol/method-contract.yaml')))
manifest<-v4_new_manifest(jobs,'FIXTURE_ONLY_NOT_PHASE5',1101L,'FIXTURE-v1',
  'fixture',c(100L,200L),inputs,conditions=list(placeholder='FIXED_FIXTURE'),mode='FIXTURE')
manifest_path<-file.path(work,'manifest.json')
manifest<-v4_write_manifest(manifest,manifest_path)
mutated<-manifest;mutated$conditions<-list(unlocked='change')
check('in_memory_manifest_mutation_rejected',throws(function()v4_validate_manifest(mutated),'mutated'))
check('manifest_checksum_roundtrip',identical(attr(manifest,'manifest_hash'),v4_runner_file_hash(manifest_path)))
reverse<-v4_allocate_seeds(jobs[4:1,],'FIXTURE_ONLY_NOT_PHASE5',1101L)
check('seed_map_worker_and_input_order_independent',identical(manifest$seeds,reverse$seeds))
check('sample_BB_NPB_seeds_distinct',length(unique(manifest$seeds$seed))==12L && all(table(manifest$seeds$job_id)==3L))
check('duplicate_replication_rejected',throws(function()v4_allocate_seeds(rbind(jobs,jobs[1,]),'FIXTURE',1L),'Duplicate'))
check('31bit_range_overflow_rejected',throws(function()v4_allocate_seeds(jobs,'FIXTURE',2147483647),'range'))
check('historical_range_overlap_rejected',throws(function()v4_allocate_seeds(jobs,'FIXTURE',1101L,
  data.frame(lower=1105L,upper=1110L)),'historical'))
corrupt<-manifest;corrupt$seeds$seed[2]<-corrupt$seeds$seed[1]
check('seed_collision_rejected',throws(function()v4_validate_manifest(corrupt),'Seed map'))
check('payload_minimal_input_hash_checked',isTRUE(v4_verify_payload(manifest,study)))
check('local_stochastic_worker_blocked',throws(function()v4_replication_worker(NULL,NULL,NULL,NULL,NULL),'verified GCP'))
check('local_BB_generator_blocked',throws(function()v4_generate_bb(v4_fixtures$X$regular,100L,NULL),'verified GCP'))
check('local_NPB_generator_blocked',throws(function()v4_generate_npb(v4_fixtures$X$regular,100L,NULL),'verified GCP'))
check('local_set_seed_wrapper_blocked',throws(function()v4_with_seed(1L,NULL,function()stop('should not run')),'verified GCP'))
check('hash_bound_index_cache',identical(v4_job_index(manifest,manifest$jobs$job_id[1])$job_row,1L))
wrong_cache<-manifest;attr(wrong_cache,'manifest_hash')<-paste(rep('f',64),collapse='')
check('foreign_index_cache_rejected',throws(function()v4_job_index(wrong_cache,manifest$jobs$job_id[1]),'another hash'))
calls<-character();seen_seeds<-list()
fixture_worker<-function(job,manifest,seeds) {
  calls<<-c(calls,job$job_id);seen_seeds[[job$job_id]]<<-seeds
  X<-v4_fixtures$X$regular
  attr(X,'sample_spec_id')<-'FIXED-NO-DGP';attr(X,'sample_spec_hash')<-v4_runner_hash('EXPLICIT_FIXED_PATTERN_COUNTS')
  bb<-seq(-0.4,0.7,length.out=max(manifest$B_grid))
  npb<-seq(-0.3,0.8,length.out=max(manifest$B_grid))
  lineage<-lapply(seq_len(nrow(seeds)),function(i)list(domain=seeds$domain[i],seed_key=seeds$seed_key[i],
    initial_scalar_seed=seeds$seed[i],rng_kind=v4_runner_rng,
    generator='DETERMINISTIC_FIXTURE_NO_RANDOM_GENERATION',final_state_hash=NA_character_))
  v4_evaluate_draws(X,bb,npb,manifest,job,seeds,rng_lineage=lineage)
}
output_a<-file.path(work,'order-a');ids<-manifest$jobs$job_id
state<-v4_run_shard(manifest,output_a,'one',ids,fixture_worker)
check('all_jobs_committed_once',state$status=='COMPLETE' && length(calls)==4L)
merged_a<-v4_merge_shards(manifest,output_a)
result<-merged_a$jobs[[ids[1]]]$result
check('all_methods_share_sample_hash',length(unique(vapply(result$endpoint_rows,`[[`,character(1),'sample_hash')))==1L)
check('factory_spec_hash_retained',identical(result$sample_diagnostics$sample_spec_id,'FIXED-NO-DGP') && nzchar(result$sample_diagnostics$sample_spec_hash))
# Confirm exact supplied prefixes and sharing using independent direct adapters.
for(B in manifest$B_grid) {
  bb<-seq(-0.4,0.7,length.out=200)[seq_len(B)];npb<-seq(-0.3,0.8,length.out=200)[seq_len(B)]
  refs<-c(v4_bb_intervals(bb,result$sample_diagnostics$point_estimate,nrow(v4_fixtures$X$regular)),
    list(v4_npb_percentile(npb,result$sample_diagnostics$point_estimate)),
    list(v4_npb_bca(v4_fixtures$X$regular,npb,result$sample_diagnostics$point_estimate)))
  for(ref in refs) {
    got<-Filter(function(row)row$method_id==ref$method_id && row$B_draws==B,result$endpoint_rows)[[1L]]
    check(paste0('prefix_endpoint_',ref$method_id,'_B',B),
      identical(c(got$lower,got$upper),c(ref$lower,ref$upper)) && identical(got$status,ref$status))
  }
}
check('raw_cal_shared_timing',all(vapply(manifest$B_grid,function(B) {
  rows<-Filter(function(r)r$B_draws==B && r$method_id %in% c('V4-BB-ET-T8-v1','V4-BB-CAL-G025-T8-v1'),result$endpoint_rows)
  length(unique(vapply(rows,`[[`,character(1),'component_runtime_id')))==1L
},logical(1))))
check('legacy_shared_cost_honest',any(vapply(result$timing_components,function(c)c$cost_scope=='SHARED_LEGACY_CALL_ONCE_NO_INVENTED_SPLIT',logical(1))))
check('central_timing_nonnegative',all(vapply(result$timing_components,function(c)is.finite(c$runtime_seconds)&&c$runtime_seconds>=0,logical(1))))
check('adapter_NA_timing_preserved',any(vapply(result$endpoint_rows,function(r)is.na(r$adapter_runtime_seconds),logical(1))))
before<-length(calls);invisible(v4_run_shard(manifest,output_a,'one',ids,fixture_worker))
check('resume_skips_checksum_verified_commits',length(calls)==before)
output_b<-file.path(work,'order-b')
invisible(v4_run_shard(manifest,output_b,'b',rev(ids[1:2]),fixture_worker))
invisible(v4_run_shard(manifest,output_b,'a',rev(ids[3:4]),fixture_worker))
merged_b<-v4_merge_shards(manifest,output_b)
endpoints<-function(merged)lapply(merged$jobs,function(x)lapply(x$result$endpoint_rows,
  function(row)row[c('job_id','method_id','B_draws','lower','upper','status','sample_hash','seed_key','internal_seed')]))
check('shard_merge_worker_order_endpoint_identity',identical(endpoints(merged_a),endpoints(merged_b)))
check('duplicate_shard_merge_rejected',throws(function()v4_merge_shards(manifest,c(output_a,output_b)),'Duplicate'))
check('missing_jobs_rejected',throws(function()v4_merge_shards(manifest,file.path(work,'absent')),'Missing'))
# A second writer lock fails before a worker call; no stale lock is auto-stolen.
lock<-v4_runner_lock(output_a,'locked',attr(manifest,'manifest_hash'))
check('single_writer_lock_rejected',throws(function()v4_run_shard(manifest,output_a,'locked',ids,fixture_worker),'writer'))
unlink(lock,recursive=TRUE)
check('changed_shard_assignment_rejected',throws(function()v4_run_shard(manifest,output_a,'one',rev(ids),fixture_worker),'identical'))
changed<-v4_new_manifest(jobs,'FIXTURE_ONLY_NOT_PHASE5',1201L,'FIXTURE-v2','fixture',c(100L,200L),inputs,mode='FIXTURE')
changed<-v4_write_manifest(changed,file.path(work,'changed-manifest.json'))
check('changed_manifest_resume_rejected',throws(function()v4_run_shard(changed,output_a,'one',ids,fixture_worker),'another manifest'))
# Fail once, persist the technical exception, then retry that exact seed tuple.
output_fail<-file.path(work,'failure');failed_ids<-ids[1:2];fail_id<-ids[1]
failed_once<-FALSE
failing_worker<-function(job,manifest,seeds) {
  if(job$job_id==fail_id && !failed_once){failed_once<<-TRUE;stop('FIXED_FAULT_INJECTION')}
  fixture_worker(job,manifest,seeds)
}
failed<-v4_run_shard(manifest,output_fail,'retry',failed_ids,failing_worker)
check('technical_exception_preserved',failed$status=='COMPLETE_WITH_EXECUTION_ERRORS' &&
  identical(v4_read_commit(output_fail,fail_id,attr(manifest,'manifest_hash'))$error_message,'FIXED_FAULT_INJECTION'))
before<-length(calls);invisible(v4_run_shard(manifest,output_fail,'retry',failed_ids,fixture_worker))
check('failed_jobs_not_replaced_or_implicitly_retried',length(calls)==before)
retry<-v4_run_shard(manifest,output_fail,'retry',failed_ids,fixture_worker,retry_failed=TRUE)
retried<-v4_read_commit(output_fail,fail_id,attr(manifest,'manifest_hash'))
check('retry_same_job_same_seed_tuple',retry$status=='COMPLETE' && retried$attempt==2L &&
  identical(retried$seeds,v4_job_seeds(manifest,fail_id)))
check('failed_attempt_archived',file.exists(file.path(output_fail,'attempts',paste0(fail_id,'-attempt-1.rds'))))
# Fault after atomic commit but before checkpoint; resume reconstructs from commit.
output_crash<-file.path(work,'checkpoint-fault');fault<-TRUE
check('checkpoint_fault_injected',throws(function()v4_run_shard(manifest,output_crash,'crash',ids[1:2],fixture_worker,
  after_publish=function(id){if(fault){fault<<-FALSE;stop('AFTER_COMMIT_FAULT')}}),'AFTER_COMMIT'))
before<-length(calls);recovered<-v4_run_shard(manifest,output_crash,'crash',ids[1:2],fixture_worker)
check('commit_before_checkpoint_resume_exactly_once',recovered$status=='COMPLETE' && length(calls)==before+1L)
# Corrupt bytes are never accepted as completed results.
commit_path<-file.path(output_a,'commits',paste0(ids[1],'.json'))
commit<-jsonlite::fromJSON(commit_path);payload_path<-file.path(output_a,'jobs',commit$payload_file)
bytes<-readBin(payload_path,'raw',file.info(payload_path)$size)
connection<-file(payload_path,'ab');writeBin(as.raw(0),connection);close(connection)
check('corrupt_payload_resume_rejected',throws(function()v4_run_shard(manifest,output_a,'one',ids,fixture_worker),'checksum'))
writeBin(bytes,payload_path)
# Independent Python validation inspects finite keys plus published bytes.
python<-system2('python3',c(shQuote(file.path(study,'run/check-manifest.py')),shQuote(manifest_path),
  '--payload-root',shQuote(study),'--output-dir',shQuote(output_a),'--require-complete'),stdout=TRUE,stderr=TRUE)
check('independent_python_manifest_and_commit_check',is.null(attr(python,'status')) && grepl('"status": "PASS"',paste(python,collapse='\n')))
python_duplicate<-suppressWarnings(system2('python3',c(shQuote(file.path(study,'run/check-manifest.py')),shQuote(manifest_path),
  '--output-dir',shQuote(output_a),'--output-dir',shQuote(output_b),'--require-complete'),stdout=TRUE,stderr=TRUE))
check('independent_python_duplicate_detection',identical(attr(python_duplicate,'status'),1L))
check('RNGkind_unchanged',identical(old_kind,RNGkind()))
check('random_seed_unchanged',identical(had_seed,exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)) &&
  (!had_seed || identical(old_seed,get('.Random.seed',envir=.GlobalEnv,inherits=FALSE))))
check('session_options_unchanged',identical(old_options,options()))
report<-list(schema_version='paperA-v4-runner-validation-1',step='4.6',status='PASS',
  evidence='FIXED_BINARY_RESPONSE_COUNTS_DETERMINISTIC_DRAW_PREFIXES_AND_FAKE_WORKERS_ONLY',
  R_version=R.version.string,checks=checks,check_count=length(checks),fixture_jobs=nrow(jobs),
  fixture_domain_keys=nrow(manifest$seeds),fixture_B_grid=manifest$B_grid,
  stochastic_GCP_verification='NOT_RUN_PHASE6_REQUIRED',phase5_seed_namespace='NOT_LOCKED',
  limitations=c('Main paired and B-prefix path uses one internal seed per sample; Module D independent-inner-seed study needs a Phase 5 domain extension.',
    'Python checks JSON and byte checksums; R merger validates the RDS row schema.',
    'Hard-kill stale writer locks require owner/process verification before manual removal.'),
  source_sha256=as.list(setNames(vapply(file.path(study,c('R/runner.R','tests/test-runner.R',
    'run/run-shard.R','run/check-manifest.py','run/README.md')),v4_runner_file_hash,character(1)),
    c('R/runner.R','tests/test-runner.R','run/run-shard.R','run/check-manifest.py','run/README.md'))),
  independent_python_output=paste(python,collapse='\n'),
  regeneration_command='Rscript codebase/research/v4/revision-study/tests/test-runner.R')
jsonlite::write_json(report,file.path(study,'tests/runner-validation.json'),auto_unbox=TRUE,pretty=TRUE,digits=17,na='null')
unlink(work,recursive=TRUE)
cat('PASS:',length(checks),'deterministic runner checks\n')
