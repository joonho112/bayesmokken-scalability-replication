# Step 4.6: finite-manifest runner. Sourcing this file does not touch the RNG.
# Random generators below are callable only after verified GCP metadata checks.
v4_runner_schema <- 'paperA-v4-runner-manifest-1'
v4_runner_extension_schema <- 'paperA-v4-runner-manifest-2'
v4_runner_rng <- c("L'Ecuyer-CMRG", 'Inversion', 'Rejection')
v4_runner_domains <- c('SAMPLE', 'BB', 'NPB')
v4_runner_hash <- function(x) digest::digest(x, algo='sha256', serialize=FALSE)
v4_runner_file_hash <- function(path) digest::digest(file=path, algo='sha256')
v4_runner_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox=TRUE,
  null='null', na='null', digits=17, dataframe='rows', pretty=FALSE))
v4_runner_key <- function(...) v4_runner_json(unname(list(...)))
v4_runner_integer <- function(x, label, minimum=1, maximum=.Machine$integer.max) {
  if (!is.numeric(x) || length(x)!=1L || !is.finite(x) || x<minimum ||
      x>maximum || x!=floor(x)) stop(paste(label,'is outside its integer range'))
  as.integer(x)
}
v4_runner_id <- function(x, label) {
  if (!is.character(x) || length(x)!=1L || is.na(x) ||
      !grepl('^[A-Za-z0-9][A-Za-z0-9_.-]*$',x)) stop(paste('Invalid',label))
  x
}
v4_runner_rows <- function(x) {
  if (is.data.frame(x)) return(x)
  if (!length(x)) return(data.frame())
  do.call(rbind,lapply(x,function(row) as.data.frame(row,stringsAsFactors=FALSE)))
}
v4_job_inner_count <- function(job) {
  if(is.null(job$inner_replicates))return(1L)
  v4_runner_integer(job$inner_replicates,'inner_replicates',maximum=3L)
}
v4_job_reuses <- function(job) !is.null(job$source_id) && !is.na(job$source_id) && nzchar(job$source_id)
v4_job_domains <- function(job) {
  count<-v4_job_inner_count(job)
  if(v4_job_reuses(job)) {
    if(count!=1L)stop('Stored empirical source supports one inner draw vector')
    return('NPB')
  }
  c(v4_runner_domains,if(count>=2L)c('BB2','NPB2'),if(count>=3L)c('BB3','NPB3'))
}
v4_domain_inner <- function(domain) {
  if(domain=='SAMPLE')0L else if(domain %in% c('BB','NPB'))1L else as.integer(sub('^(BB|NPB)','',domain))
}
v4_inner_domain <- function(base,inner_id) if(inner_id==1L)base else paste0(base,inner_id)
# Injective ranks are assigned across the FULL finite manifest, never per shard.
# Namespace/range/exclusions are inputs to Phase 5, not finalized here.
v4_allocate_seeds <- function(jobs, namespace, seed_start, excluded_ranges=NULL) {
  namespace <- v4_runner_id(namespace,'seed namespace')
  jobs <- v4_runner_rows(jobs)
  if (!all(c('condition_id','replicate_id') %in% names(jobs)) || nrow(jobs)<1L)
    stop('A nonempty finite condition/replicate job table is required')
  jobs$condition_id <- vapply(as.character(jobs$condition_id),v4_runner_id,character(1),'condition_id')
  jobs$replicate_id <- vapply(jobs$replicate_id,v4_runner_integer,integer(1),'replicate_id')
  keys <- mapply(function(c,r)v4_runner_key(c,as.character(r)),jobs$condition_id,jobs$replicate_id)
  if (anyDuplicated(keys)) stop('Duplicate condition/replicate IDs')
  jobs$job_id <- vapply(keys,function(k)paste0('r-',v4_runner_hash(k)),character(1))
  if (anyDuplicated(jobs$job_id)) stop('Job hash collision')
  jobs <- jobs[order(jobs$job_id,method='radix'),,drop=FALSE]
  rows <- lapply(seq_len(nrow(jobs)),function(i) {
    domains<-v4_job_domains(as.list(jobs[i,,drop=FALSE]))
    data.frame(job_id=jobs$job_id[i],domain=domains,
      seed_key=vapply(domains,function(domain)v4_runner_key(
        namespace,jobs$condition_id[i],as.character(jobs$replicate_id[i]),domain),character(1)),
      stringsAsFactors=FALSE)
  })
  seeds <- do.call(rbind,rows)
  seeds <- seeds[order(seeds$seed_key,method='radix'),,drop=FALSE]
  start <- v4_runner_integer(seed_start,'seed_start')
  last <- as.double(start)+nrow(seeds)-1
  if (last>.Machine$integer.max) stop('Seed allocation exceeds signed 31-bit positive range')
  seeds$seed <- as.integer(as.double(start)+seq_len(nrow(seeds))-1)
  if (!is.null(excluded_ranges) && length(excluded_ranges)) {
    ranges <- v4_runner_rows(excluded_ranges)
    if (!all(c('lower','upper') %in% names(ranges))) stop('Invalid excluded seed ranges')
    for (i in seq_len(nrow(ranges))) {
      lower <- v4_runner_integer(ranges$lower[i],'excluded lower')
      upper <- v4_runner_integer(ranges$upper[i],'excluded upper',minimum=lower)
      if (any(seeds$seed>=lower & seeds$seed<=upper)) stop('Seed overlaps an excluded historical namespace/range')
    }
  }
  rownames(jobs)<-rownames(seeds)<-NULL
  list(jobs=jobs,seeds=seeds)
}
v4_new_manifest <- function(jobs, namespace, seed_start, protocol_revision,
  phase, B_grid, input_files, method_ids=v4_method_ids, conditions=list(),
  excluded_ranges=list(), mode=c('GCP','FIXTURE'),extension=FALSE,reuse_sources=list()) {
  mode <- match.arg(mode)
  if (!phase %in% c('pilot','production','empirical','fixture')) stop('Unknown phase')
  if (mode=='FIXTURE' && phase!='fixture') stop('Fixture manifests cannot be scientific runs')
  protocol_revision <- v4_runner_id(protocol_revision,'protocol_revision')
  B_grid <- sort(unique(vapply(B_grid,v4_runner_integer,integer(1),'B_draws')))
  if (!length(B_grid)) stop('B_grid must be nonempty')
  if (!length(method_ids) || anyDuplicated(method_ids) || any(!method_ids %in% v4_method_ids)) stop('Invalid method list')
  extension<-isTRUE(extension) || 'inner_replicates' %in% names(v4_runner_rows(jobs)) || length(reuse_sources)>0L
  allocated <- v4_allocate_seeds(jobs,namespace,seed_start,excluded_ranges)
  inputs <- v4_runner_rows(input_files)
  if (!all(c('path','sha256') %in% names(inputs)) || nrow(inputs)<1L || anyDuplicated(inputs$path))
    stop('Explicit minimal code/protocol input manifest is required')
  if (any(!grepl('^[0-9a-f]{64}$',inputs$sha256))) stop('Invalid input SHA-256')
  manifest<-list(schema_version=if(extension)v4_runner_extension_schema else v4_runner_schema,protocol_revision=protocol_revision,
    phase=phase,mode=mode,namespace=namespace,seed_start=as.integer(seed_start),
    allocator='SORTED_FULL_FINITE_DOMAIN_KEY_CONTIGUOUS_V1',
    rng_kind=v4_runner_rng,seed_domains=unique(allocated$seeds$domain),
    excluded_ranges=excluded_ranges,B_grid=B_grid,method_ids=method_ids,
    conditions=conditions,input_files=inputs,jobs=allocated$jobs,seeds=allocated$seeds,
    shared_randomness=list(all_methods='ONE_RESPONSE_MATRIX_PER_JOB',
      BB_raw_calibrated='SAME_DRAW_VECTOR',NPB_percentile_BCa='SAME_DRAW_VECTOR',
      sensitivity='PREFIX_OF_MAX_B_DRAW_MAJOR_VECTOR'),
    retry_policy='SAME_JOB_SAME_SEEDS_NO_REPLACEMENT')
  if(extension) {
    manifest$reuse_sources<-reuse_sources
    manifest$sample_factory_seed_contract<-'EXPLICIT_SAMPLE_SEED_IN_JOB_CONTEXT_V1'
    manifest$endpoint_key_contract<-'JOB_METHOD_B_INNER_ID_V2'
  } else manifest$seed_domains<-v4_runner_domains
  v4_validate_manifest(manifest)
  manifest
}
# Atomic publication uses a same-directory deterministic temp name under a
# single-writer lock. No tempfile() or random name is needed.
v4_runner_atomic <- function(path, write) {
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  temporary <- paste0(path,'.tmp-',Sys.getpid())
  if (file.exists(temporary)) unlink(temporary)
  on.exit(if(file.exists(temporary))unlink(temporary),add=TRUE)
  write(temporary)
  if (!file.rename(temporary,path)) stop(paste('Atomic rename failed:',path))
  invisible(path)
}
v4_write_manifest <- function(manifest,path) {
  v4_validate_manifest(manifest)
  if (file.exists(path)) stop('Refusing to overwrite an existing manifest')
  v4_runner_atomic(path,function(p)writeLines(v4_runner_json(manifest),p,useBytes=TRUE))
  hash <- v4_runner_file_hash(path)
  v4_runner_atomic(paste0(path,'.sha256'),function(p)writeLines(hash,p))
  v4_read_manifest(path)
}
v4_read_manifest <- function(path) {
  actual <- v4_runner_file_hash(path)
  sidecar <- paste0(path,'.sha256')
  if (!file.exists(sidecar) || !identical(trimws(readLines(sidecar,warn=FALSE)),actual))
    stop('Manifest SHA-256 sidecar mismatch')
  manifest <- jsonlite::fromJSON(path,simplifyVector=FALSE)
  for (key in c('B_grid','method_ids','rng_kind','seed_domains')) manifest[[key]]<-unlist(manifest[[key]],use.names=FALSE)
  for (key in c('jobs','seeds','input_files')) manifest[[key]]<-v4_runner_rows(manifest[[key]])
  attr(manifest,'manifest_hash')<-actual
  attr(manifest,'manifest_path')<-normalizePath(path,mustWork=TRUE)
  attr(manifest,'manifest_content_hash')<-v4_runner_hash(v4_runner_json(manifest))
  v4_validate_manifest(manifest)
  v4_index_manifest(manifest)
}
v4_validate_manifest <- function(manifest) {
  extended<-identical(manifest$schema_version,v4_runner_extension_schema)
  if (!manifest$schema_version %in% c(v4_runner_schema,v4_runner_extension_schema) ||
      !manifest$mode %in% c('GCP','FIXTURE') ||
      !identical(manifest$allocator,'SORTED_FULL_FINITE_DOMAIN_KEY_CONTIGUOUS_V1') ||
      !identical(unname(manifest$rng_kind),v4_runner_rng)) stop('Unsupported manifest contract')
  expected <- v4_allocate_seeds(manifest$jobs,manifest$namespace,manifest$seed_start,manifest$excluded_ranges)
  jobs <- v4_runner_rows(manifest$jobs);seeds<-v4_runner_rows(manifest$seeds)
  domains<-if(extended)unique(expected$seeds$domain) else v4_runner_domains
  if(!identical(unname(manifest$seed_domains),domains))stop('Seed domain contract mismatch')
  if(!extended && (any(vapply(seq_len(nrow(jobs)),function(i)v4_job_inner_count(as.list(jobs[i,,drop=FALSE]))!=1L ||
      v4_job_reuses(as.list(jobs[i,,drop=FALSE])),logical(1)))))stop('Extension requires manifest schema2')
  if(extended)v4_validate_extensions(manifest)
  for (key in c('job_id','condition_id','replicate_id'))
    if (!identical(jobs[[key]],expected$jobs[[key]])) stop('Job table does not match canonical full schedule')
  for (key in c('job_id','domain','seed_key','seed'))
    if (!identical(as.character(seeds[[key]]),as.character(expected$seeds[[key]]))) stop('Seed map collision, range, or allocator mismatch')
  if (anyDuplicated(seeds$seed) || anyDuplicated(seeds$seed_key)) stop('Duplicate seed or seed key')
  if (length(manifest$B_grid)==0L || anyDuplicated(manifest$B_grid) ||
      !identical(as.integer(manifest$B_grid),sort(vapply(manifest$B_grid,v4_runner_integer,integer(1),'B_draws')))) stop('Invalid B prefix grid')
  if (length(manifest$method_ids)==0L || anyDuplicated(manifest$method_ids) || any(!manifest$method_ids %in% v4_method_ids)) stop('Invalid method IDs')
  if (!manifest$phase %in% c('pilot','production','empirical','fixture') ||
      (manifest$mode=='FIXTURE' && manifest$phase!='fixture')) stop('Invalid phase/mode')
  inputs <- v4_runner_rows(manifest$input_files)
  if (!nrow(inputs) || !all(c('path','sha256') %in% names(inputs)) ||
      anyDuplicated(inputs$path) || any(!grepl('^[0-9a-f]{64}$',inputs$sha256))) stop('Invalid payload inputs')
  content_hash<-attr(manifest,'manifest_content_hash')
  if(!is.null(content_hash) && !identical(content_hash,v4_runner_hash(v4_runner_json(manifest))))
    stop('Loaded manifest was mutated; create a new protocol lock')
  path<-attr(manifest,'manifest_path')
  if(!is.null(path) && (!file.exists(path) || !identical(v4_runner_file_hash(path),attr(manifest,'manifest_hash'))))
    stop('Saved manifest bytes have changed')
  invisible(TRUE)
}
v4_get_reuse_source <- function(manifest,job) {
  if(!v4_job_reuses(job))return(NULL)
  sources<-manifest$reuse_sources
  # Support either named source registry or an unnamed JSON row list.
  if(!is.null(names(sources)) && job$source_id %in% names(sources))source<-sources[[job$source_id]]
  else {
    matches<-Filter(function(source)identical(source$source_id,job$source_id),sources)
    if(length(matches)!=1L)stop('Stored source ID is absent or duplicated')
    source<-matches[[1L]]
  }
  source$original_rng_kind<-unlist(source$original_rng_kind,use.names=FALSE)
  if(is.null(source$historical_generation_runtime_seconds))source$historical_generation_runtime_seconds<-NA_real_
  source
}
v4_validate_extensions <- function(manifest) {
  if(!identical(manifest$sample_factory_seed_contract,'EXPLICIT_SAMPLE_SEED_IN_JOB_CONTEXT_V1') ||
    !identical(manifest$endpoint_key_contract,'JOB_METHOD_B_INNER_ID_V2'))stop('Unknown extension contract')
  resampling<-c('V4-BB-ET-T8-v1','V4-BB-CAL-G025-T8-v1','V4-NPB-ET-T8-v1','V4-NPB-BCA-BOOT-v1')
  jobs<-v4_runner_rows(manifest$jobs);inputs<-v4_runner_rows(manifest$input_files)
  for(i in seq_len(nrow(jobs))) {
    job<-as.list(jobs[i,,drop=FALSE]);count<-v4_job_inner_count(job)
    if(count>1L && any(!manifest$method_ids %in% resampling))stop('Repeated inner draws are restricted to the four primary resampling methods')
    if(!v4_job_reuses(job))next
    source<-v4_get_reuse_source(manifest,job)
    if(!identical(source$source_id,job$source_id))stop('Stored source key mismatch')
    for(name in c('response_matrix','bb_draws')) {
      input<-source[[name]]
      if(is.null(input$path) || is.null(input$sha256) ||
        !grepl('^[0-9a-f]{64}$',input$sha256) ||
        grepl('(^/|(^|/)\\.\\.(/|$))',input$path))stop('Invalid stored source path/hash')
      row<-inputs[inputs$path==input$path,,drop=FALSE]
      if(nrow(row)!=1L || !identical(row$sha256,input$sha256))stop('Stored source must be in the exact input checksum manifest')
    }
    v4_runner_integer(source$expected_n,'stored n',minimum=2L)
    v4_runner_integer(source$expected_J,'stored J',minimum=2L)
    if(v4_runner_integer(source$total_draws,'stored BB count')<max(manifest$B_grid))stop('Stored BB draws do not cover requested B prefixes')
    v4_runner_integer(source$original_scalar_seed,'historical BB scalar seed')
    if(!is.character(source$original_seed_key) || length(source$original_seed_key)!=1L || !nzchar(source$original_seed_key) ||
      !is.character(source$source_run_id) || length(source$source_run_id)!=1L || !nzchar(source$source_run_id) ||
      length(source$original_rng_kind)!=3L)stop('Stored BB original RNG/source provenance is incomplete')
  }
  invisible(TRUE)
}
v4_load_reuse_source <- function(manifest,job,payload_root) {
  source<-v4_get_reuse_source(manifest,job)
  if(is.null(source))stop('Job does not reference a stored source')
  read_input<-function(input) {
    path<-file.path(payload_root,input$path)
    if(!file.exists(path) || !identical(v4_runner_file_hash(path),input$sha256))stop('Stored source input checksum mismatch')
    value<-readRDS(path)
    if(!is.null(input$fields))for(field in unlist(input$fields,use.names=FALSE))value<-value[[field]]
    value
  }
  X<-v4_validate_X(read_input(source$response_matrix));draws<-read_input(source$bb_draws)
  if(nrow(X)!=source$expected_n || ncol(X)!=source$expected_J)stop('Stored matrix dimensions differ from lock')
  if(!is.numeric(draws) || !is.null(dim(draws)) || length(draws)!=source$total_draws)stop('Stored BB draw vector differs from lock')
  attr(X,'sample_spec_id')<-source$source_id;attr(X,'sample_spec_hash')<-source$response_matrix$sha256
  list(X=X,bb_draws=draws[seq_len(max(manifest$B_grid))],provenance=source)
}
v4_reuse_lineage <- function(source) {
  list(list(domain='SAMPLE_REUSED',inner_id=0L,generator='LOCKED_INPUT_REUSE_NO_NEW_RANDOM_GENERATION',
    source_id=source$source_id,source_sha256=source$response_matrix$sha256,initial_scalar_seed=NA_integer_,
    seed_key='',rng_kind=character(),source_run_id=source$source_run_id),
    list(domain='BB_REUSED',inner_id=1L,generator='LOCKED_INPUT_REUSE_NO_NEW_RANDOM_GENERATION',
    source_id=source$source_id,source_sha256=source$bb_draws$sha256,
    initial_scalar_seed=source$original_scalar_seed,seed_key=source$original_seed_key,
    rng_kind=source$original_rng_kind,source_run_id=source$source_run_id,
    historical_generation_runtime_seconds=source$historical_generation_runtime_seconds))
}
v4_verify_payload <- function(manifest,payload_root) {
  for (i in seq_len(nrow(manifest$input_files))) {
    relative <- manifest$input_files$path[i]
    if (grepl('(^/|(^|/)\\.\\.(/|$))',relative)) stop('Payload paths must be safe relative paths')
    path <- file.path(payload_root,relative)
    if (!file.exists(path) || !identical(v4_runner_file_hash(path),manifest$input_files$sha256[i]))
      stop(paste('Payload SHA-256 mismatch:',relative))
  }
  invisible(TRUE)
}
.v4_gcp_token <- new.env(parent=emptyenv())
v4_verify_gcp <- function() {
  if (!identical(Sys.info()[['sysname']],'Linux')) stop('Stochastic execution requires verified GCP Linux')
  query <- function(field) {
    result <- system2('curl',c('-fsS','--max-time','3','-H',shQuote('Metadata-Flavor: Google'),
      shQuote(paste0('http://metadata.google.internal/computeMetadata/v1/',field))),stdout=TRUE,stderr=FALSE)
    if (!is.null(attr(result,'status')) || length(result)!=1L || !nzchar(result)) stop('GCP metadata verification failed')
    result
  }
  list(platform='GCP',instance_id=query('instance/id'),project_id=query('project/project-id'),
    zone=query('instance/zone'),verified_token=.v4_gcp_token)
}
v4_require_gcp <- function(runtime) {
  if (!is.list(runtime) || !identical(runtime$verified_token,.v4_gcp_token) ||
      !identical(runtime$platform,'GCP') || !identical(Sys.info()[['sysname']],'Linux'))
    stop('Random generation is allowed only on verified GCP')
  invisible(TRUE)
}
v4_with_seed <- function(seed,runtime,operation) {
  v4_require_gcp(runtime)
  kind <- RNGkind();had_seed<-exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
  old_seed <- if(had_seed)get('.Random.seed',envir=.GlobalEnv,inherits=FALSE) else NULL
  on.exit({do.call(RNGkind,as.list(kind));if(had_seed)assign('.Random.seed',old_seed,envir=.GlobalEnv)
    else if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)},add=TRUE)
  do.call(RNGkind,as.list(v4_runner_rng));set.seed(seed)
  value <- operation()
  list(value=value,initial_scalar_seed=seed,effective_rng_kind=RNGkind(),final_state_hash=v4_runner_hash(
    v4_runner_json(get('.Random.seed',envir=.GlobalEnv,inherits=FALSE))))
}
# Draw-major chunks preserve the first B draws regardless of requested max B.
v4_generate_bb <- function(X,B,runtime,chunk_size=256L) {
  v4_require_gcp(runtime);n<-nrow(X);values<-numeric(B)
  for(start in seq.int(1L,B,by=chunk_size)) {
    end<-min(B,start+chunk_size-1L);count<-end-start+1L
    weights<-matrix(stats::rexp(n*count),nrow=count,byrow=TRUE)
    values[start:end]<-v4_h_draws(X,weights)$H
  }
  values
}
v4_generate_npb <- function(X,B,runtime,chunk_size=256L) {
  v4_require_gcp(runtime);n<-nrow(X);values<-numeric(B)
  for(start in seq.int(1L,B,by=chunk_size)) {
    end<-min(B,start+chunk_size-1L);count<-end-start+1L
    weights<-matrix(0,count,n)
    for(k in seq_len(count))weights[k,]<-tabulate(sample.int(n,n,replace=TRUE),nbins=n)
    values[start:end]<-v4_h_draws(X,weights)$H
  }
  values
}
v4_timed <- function(operation) {
  started<-proc.time()[['elapsed']];value<-operation()
  list(value=value,seconds=unname(proc.time()[['elapsed']]-started))
}
v4_index_manifest <- function(manifest) {
  hash<-attr(manifest,'manifest_hash')
  if(is.null(hash))stop('Cannot index an unsaved manifest')
  index<-new.env(hash=TRUE,parent=emptyenv(),size=max(29L,nrow(manifest$jobs)))
  seed_rows<-split(seq_len(nrow(manifest$seeds)),manifest$seeds$job_id)
  seed_rows<-seed_rows[manifest$jobs$job_id]
  for(i in seq_len(nrow(manifest$jobs))) {
    id<-manifest$jobs$job_id[i]
    assign(id,list(job_row=i,seed_rows=seed_rows[[i]]),envir=index)
  }
  attr(manifest,'row_index')<-list(manifest_hash=hash,index=index)
  manifest
}
v4_job_index <- function(manifest,job_id) {
  cache<-attr(manifest,'row_index')
  if(is.null(cache) || !identical(cache$manifest_hash,attr(manifest,'manifest_hash')))
    stop('Manifest lookup cache is missing or belongs to another hash')
  if(!exists(job_id,envir=cache$index,inherits=FALSE))stop('Unscheduled job ID')
  get(job_id,envir=cache$index,inherits=FALSE)
}
v4_job_seeds <- function(manifest,job_id) {
  seeds<-manifest$seeds[v4_job_index(manifest,job_id)$seed_rows,,drop=FALSE]
  job<-as.list(manifest$jobs[v4_job_index(manifest,job_id)$job_row,,drop=FALSE])
  domains<-v4_job_domains(job)
  if(nrow(seeds)!=length(domains) || !setequal(seeds$domain,domains))stop('Job seed lineage is incomplete')
  seeds[match(domains,seeds$domain),,drop=FALSE]
}
# One deterministic endpoint orchestration also supports fixed-fixture tests.
# Generation costs live ONCE in components; endpoint rows reference component
# IDs. Combined raw/cal and analytic/legacy calls retain honest shared cost.
v4_evaluate_draws_one <- function(X,bb_draws,npb_draws,manifest,job,seeds,
  generation_components=list(),rng_lineage=list(),inner_id=1L,source_provenance=NULL) {
  spec_id<-attr(X,'sample_spec_id');spec_hash<-attr(X,'sample_spec_hash')
  if(is.null(spec_id))spec_id<-if(is.null(job$sample_spec_id))'' else job$sample_spec_id
  if(is.null(spec_hash))spec_hash<-if(is.null(job$sample_spec_hash))'' else job$sample_spec_hash
  X<-v4_validate_X(X);state<-v4_h_state(X);sample_hash<-v4_runner_hash(v4_runner_json(
    list(n=nrow(X),J=ncol(X),rows=unname(split(as.vector(t(X)),rep(seq_len(nrow(X)),each=ncol(X)))))))
  maxB<-max(manifest$B_grid)
  if(length(bb_draws)!=maxB || length(npb_draws)!=maxB)stop('Shared draw vectors must match maximum B')
  components<-generation_components;rows<-list();details<-list()
  add <- function(name,timed,B,shared) {
    id<-paste(job$job_id,name,if(is.na(B))'ALL' else B,inner_id,sep=':')
    components[[length(components)+1L]]<<-list(component_id=id,job_id=job$job_id,
      B_draws=B,component=name,runtime_seconds=timed$seconds,cost_scope=shared)
    timed$value
  }
  add_result <- function(result,B,component_id,draw_domain) {
    draw_domain<-if(draw_domain=='NONE')'NONE' else v4_inner_domain(draw_domain,inner_id)
    lineage <- if(draw_domain=='NONE')NULL else seeds[seeds$domain==draw_domain,,drop=FALSE]
    reused<-!is.null(source_provenance) && draw_domain=='BB'
    sample_row<-seeds[seeds$domain=='SAMPLE',,drop=FALSE]
    rows[[length(rows)+1L]]<<-list(job_id=job$job_id,condition_id=job$condition_id,
      replicate_id=job$replicate_id,phase=manifest$phase,method_id=result$method_id,
      engine_id=result$engine_id,B_draws=B,inner_id=if(B==0L)0L else inner_id,point_estimate=result$point_estimate,
      lower=result$lower,upper=result$upper,interval_defined=result$interval_defined,
      interval_length=result$interval_length,status=result$status,
      warning_messages=result$warning_messages,error_message=result$error_message,
      defined_draws=result$defined_draws,total_draws=result$total_draws,
      defined_fraction=if(result$total_draws)result$defined_draws/result$total_draws else NA_real_,
      n=nrow(X),J=ncol(X),denominator_mass=state$B,sample_hash=sample_hash,
      sample_seed_key=if(nrow(sample_row))sample_row$seed_key else '',
      sample_seed=if(nrow(sample_row))sample_row$seed else NA_integer_,
      seed_key=if(reused)source_provenance$original_seed_key else if(is.null(lineage)||!nrow(lineage))'' else lineage$seed_key,
      internal_seed=if(reused)source_provenance$original_scalar_seed else if(is.null(lineage)||!nrow(lineage))NA_integer_ else lineage$seed,
      sample_source=if(is.null(source_provenance))if(manifest$mode=='FIXTURE')'FIXED_TEST_RESPONSE_MATRIX' else 'GENERATED_RESPONSE_MATRIX' else 'LOCKED_STORED_EMPIRICAL_MATRIX',
      draw_source=if(reused)'REUSED_STORED_BB_DRAWS' else if(draw_domain=='NONE')'ANALYTIC' else if(manifest$mode=='FIXTURE')'FIXED_TEST_DRAWS' else 'NEW_GENERATED_DRAWS',
      draw_source_sha256=if(reused)source_provenance$bb_draws$sha256 else '',
      draw_source_rng_kind=if(reused)source_provenance$original_rng_kind else v4_runner_rng,
      rng_kind=v4_runner_rng,component_runtime_id=component_id,
      package_versions=if(is.null(result$package_versions))list(R=as.character(getRversion())) else result$package_versions,
      adapter_runtime_seconds=result$runtime_seconds)
    details[[length(details)+1L]]<<-list(method_id=result$method_id,B_draws=B,inner_id=if(B==0L)0L else inner_id,result=result)
  }
  analytic_ids<-c('V4-MOKKEN-WALD-v1','V4-MOKKEN-RP-v1')
  if(any(analytic_ids %in% manifest$method_ids)) {
    name<-'mokken_shared';result<-add(name,v4_timed(function()v4_mokken_intervals(X,state$H)),NA_integer_,'SHARED_BY_WALD_AND_RP_ONCE')
    for(r in result)if(r$method_id %in% manifest$method_ids)
      add_result(r,0L,paste(job$job_id,name,'ALL',inner_id,sep=':'),'NONE')
  }
  for(B in manifest$B_grid) {
    bb<-bb_draws[seq_len(B)];npb<-npb_draws[seq_len(B)]
    if(any(c('V4-BB-ET-T8-v1','V4-BB-CAL-G025-T8-v1') %in% manifest$method_ids)) {
      name<-'bb_endpoints_shared';result<-add(name,v4_timed(function()v4_bb_intervals(bb,state$H,nrow(X))),B,'SHARED_RAW_CALIBRATED_ONCE')
      for(r in result)if(r$method_id %in% manifest$method_ids)add_result(r,B,paste(job$job_id,name,B,inner_id,sep=':'),'BB')
    }
    if('V4-NPB-ET-T8-v1' %in% manifest$method_ids) {
      name<-'npb_percentile_endpoint';r<-add(name,v4_timed(function()v4_npb_percentile(npb,state$H)),B,'SINGLE_METHOD')
      add_result(r,B,paste(job$job_id,name,B,inner_id,sep=':'),'NPB')
    }
    if('V4-NPB-BCA-BOOT-v1' %in% manifest$method_ids) {
      name<-'npb_bca_endpoint';r<-add(name,v4_timed(function()v4_npb_bca(X,npb,state$H)),B,'SINGLE_METHOD_INCLUDING_DELETE_ONE')
      add_result(r,B,paste(job$job_id,name,B,inner_id,sep=':'),'NPB')
    }
    if(any(c('V4-DIAG-SCREENED-IF-WALD-v1','V4-DIAG-SCREENED-BB-BCA-v1') %in% manifest$method_ids)) {
      name<-'legacy_diagnostics_shared';result<-add(name,v4_timed(function()v4_screened_diagnostics(X,bb,state$H)),B,'SHARED_LEGACY_CALL_ONCE_NO_INVENTED_SPLIT')
      for(r in result)if(r$method_id %in% manifest$method_ids)add_result(r,B,paste(job$job_id,name,B,inner_id,sep=':'),
        if(r$method_id=='V4-DIAG-SCREENED-IF-WALD-v1')'NONE' else 'BB')
    }
  }
  list(endpoint_rows=rows,sample_diagnostics=list(job_id=job$job_id,
    condition_id=job$condition_id,replicate_id=job$replicate_id,n=nrow(X),J=ncol(X),
    sample_hash=sample_hash,sample_spec_id=spec_id,sample_spec_hash=spec_hash,
    point_estimate=state$H,denominator_mass=state$B,
    sample_status=state$status,near_zero_denominator=state$near_zero,
    nonconstant_items=state$nonconstant,marginal=state$marginal,
    minimum_marginal_gap=state$minimum_marginal_gap,phase=manifest$phase,
    sample_source_provenance=source_provenance),
    timing_components=components,rng_lineage=rng_lineage,method_details=details)
}
v4_evaluate_draws <- function(X,bb_draws,npb_draws,manifest,job,seeds,
  generation_components=list(),rng_lineage=list(),source_provenance=NULL) {
  count<-v4_job_inner_count(job)
  vectors<-function(draws)if(is.list(draws))draws else list(draws)
  bb<-vectors(bb_draws);npb<-vectors(npb_draws)
  if(length(bb)!=count || length(npb)!=count)stop('Incorrect independent internal vector count')
  results<-lapply(seq_len(count),function(inner)v4_evaluate_draws_one(X,bb[[inner]],npb[[inner]],
    manifest,job,seeds,inner_id=inner,source_provenance=source_provenance))
  combined<-results[[1L]]
  combined$endpoint_rows<-unlist(lapply(results,`[[`,'endpoint_rows'),recursive=FALSE)
  combined$method_details<-unlist(lapply(results,`[[`,'method_details'),recursive=FALSE)
  combined$timing_components<-c(generation_components,unlist(lapply(results,`[[`,'timing_components'),recursive=FALSE))
  combined$rng_lineage<-rng_lineage
  combined
}
v4_sample_context <- function(job,seeds) {
  row<-seeds[seeds$domain=='SAMPLE',,drop=FALSE]
  if(nrow(row)!=1L)stop('Generated sample requires exactly one SAMPLE seed')
  job$sample_seed<-row$seed;job$sample_seed_key<-row$seed_key;job$rng_kind<-v4_runner_rng
  job
}
v4_replication_worker <- function(job,manifest,seeds,sample_factory,runtime,payload_root=NULL) {
  v4_require_gcp(runtime)
  components<-lineages<-list()
  call <- function(domain,operation) {
    row<-seeds[seeds$domain==domain,,drop=FALSE]
    if(nrow(row)!=1L)stop('Missing internal seed domain')
    measured<-v4_timed(function()v4_with_seed(row$seed,runtime,operation))
    components[[length(components)+1L]]<<-list(component_id=paste(job$job_id,domain,'GEN',sep=':'),
      job_id=job$job_id,inner_id=v4_domain_inner(domain),B_draws=if(domain=='SAMPLE')0L else max(manifest$B_grid),
      component=paste0(tolower(domain),'_generation'),runtime_seconds=measured$seconds,cost_scope='SHARED_GENERATED_ONCE')
    lineages[[length(lineages)+1L]]<<-list(domain=domain,inner_id=v4_domain_inner(domain),seed_key=row$seed_key,
      initial_scalar_seed=row$seed,rng_kind=v4_runner_rng,effective_rng_kind=measured$value$effective_rng_kind,
      final_state_hash=measured$value$final_state_hash,
      generator=if(domain=='SAMPLE')'PHASE5_LOCKED_FACTORY_EXPLICIT_SAMPLE_SEED' else if(startsWith(domain,'BB'))
        'EXP1_RESPONDENT_DRAW_MAJOR_NORMALIZATION' else 'SAMPLE_INT_DRAW_MAJOR_MULTINOMIAL_COUNTS')
    measured$value$value
  }
  source<-NULL
  if(v4_job_reuses(job)) {
    if(is.null(payload_root))payload_root<-attr(runtime,'payload_root')
    if(is.null(payload_root))stop('Stored source needs an explicit checksummed payload_root')
    loaded<-v4_timed(function()v4_load_reuse_source(manifest,job,payload_root))
    X<-loaded$value$X;stored_bb<-loaded$value$bb_draws;source<-loaded$value$provenance
    components[[1L]]<-list(component_id=paste(job$job_id,'STORED_SOURCE_LOAD',sep=':'),job_id=job$job_id,
      inner_id=1L,B_draws=max(manifest$B_grid),component='stored_empirical_matrix_and_BB_load',
      runtime_seconds=loaded$seconds,cost_scope='INPUT_LOAD_ONLY_NOT_NEW_BB_GENERATION',
      historical_generation_runtime_seconds=source$historical_generation_runtime_seconds)
    lineages<-v4_reuse_lineage(source)
  } else {
    context<-v4_sample_context(job,seeds)
    X<-call('SAMPLE',function()v4_validate_X(sample_factory(context,manifest$conditions)))
  }
  B<-max(manifest$B_grid);count<-v4_job_inner_count(job);bb<-npb<-vector('list',count)
  for(inner in seq_len(count)) {
    bb[[inner]]<-if(is.null(source))call(v4_inner_domain('BB',inner),function()v4_generate_bb(X,B,runtime)) else stored_bb
    npb[[inner]]<-call(v4_inner_domain('NPB',inner),function()v4_generate_npb(X,B,runtime))
  }
  v4_evaluate_draws(X,bb,npb,manifest,job,seeds,components,lineages,source)
}
v4_runner_lock <- function(output_dir,shard_id,manifest_hash) {
  path<-file.path(output_dir,paste0('shard-',v4_runner_id(shard_id,'shard_id'),'.lock'))
  if(!dir.create(path,showWarnings=FALSE))stop('Shard already has a writer or an unresolved lock; inspect owner, do not auto-steal')
  writeLines(v4_runner_json(list(pid=Sys.getpid(),host=Sys.info()[['nodename']],
    shard_id=shard_id,manifest_hash=manifest_hash,started_utc=format(Sys.time(),tz='UTC',usetz=TRUE))),file.path(path,'owner.json'))
  path
}
v4_endpoint_key <- function(manifest,job_id,method_id,B,inner_id) {
  if(identical(manifest$schema_version,v4_runner_extension_schema))paste(job_id,method_id,B,inner_id,sep=':')
  else paste(job_id,method_id,B,sep=':')
}
v4_expected_endpoint_keys <- function(manifest,job_id) {
  job<-as.list(manifest$jobs[v4_job_index(manifest,job_id)$job_row,,drop=FALSE])
  analytic<-c('V4-MOKKEN-WALD-v1','V4-MOKKEN-RP-v1')
  unlist(lapply(manifest$method_ids,function(id) {
    if(id %in% analytic)return(v4_endpoint_key(manifest,job_id,id,0L,0L))
    unlist(lapply(seq_len(v4_job_inner_count(job)),function(inner)vapply(manifest$B_grid,
      function(B)v4_endpoint_key(manifest,job_id,id,B,inner),character(1))),use.names=FALSE)
  }),use.names=FALSE)
}
v4_validate_job_result <- function(result,manifest,job_id) {
  if(!is.list(result) || !all(c('endpoint_rows','sample_diagnostics','timing_components','rng_lineage','method_details') %in% names(result)))stop('Worker result has incomplete table schema')
  actual<-vapply(result$endpoint_rows,function(row)v4_endpoint_key(manifest,row$job_id,row$method_id,row$B_draws,
    if(is.null(row$inner_id))if(row$B_draws==0L)0L else 1L else row$inner_id),character(1))
  expected<-v4_expected_endpoint_keys(manifest,job_id)
  if(anyDuplicated(actual) || !setequal(actual,expected))stop('Missing, duplicate, or unexpected endpoint rows')
  required<-c('job_id','condition_id','replicate_id','phase','method_id','engine_id','B_draws',
    'point_estimate','lower','upper','interval_defined','interval_length','status','warning_messages',
    'error_message','defined_draws','total_draws','defined_fraction','n','J','denominator_mass',
    'sample_hash','sample_seed_key','sample_seed','seed_key','internal_seed','rng_kind',
    'component_runtime_id','package_versions','adapter_runtime_seconds')
  if(identical(manifest$schema_version,v4_runner_extension_schema))required<-c(required,'inner_id','sample_source','draw_source','draw_source_sha256','draw_source_rng_kind')
  seed_map<-v4_job_seeds(manifest,job_id)
  job<-manifest$jobs[v4_job_index(manifest,job_id)$job_row,,drop=FALSE]
  statuses<-c('OK','OK_WITH_UNDEFINED_DRAWS','OK_WITH_WARNINGS','UNDEFINED_POINT_ESTIMATE',
    'INSUFFICIENT_DEFINED_BB_DRAWS','INSUFFICIENT_DEFINED_NPB_DRAWS','NONFINITE_OR_REVERSED_INTERVAL',
    'PACKAGE_ERROR','BCA_ERROR','RP_TRANSFORM_UNDEFINED','NUMERIC_ERROR','SCREEN_REFUSAL')
  for(row in result$endpoint_rows) {
    if(!all(required %in% names(row)) || !row$status %in% statuses ||
      !identical(row$engine_id,v4_engine_id) || !identical(row$phase,manifest$phase) ||
      !identical(row$condition_id,job$condition_id) || row$replicate_id!=job$replicate_id)
      stop('Endpoint common schema or protocol lineage mismatch')
    defined<-is.finite(row$lower)&&is.finite(row$upper)&&row$lower<=row$upper
    if(!identical(row$interval_defined,defined) ||
      !identical(defined,row$status %in% c('OK','OK_WITH_UNDEFINED_DRAWS','OK_WITH_WARNINGS')) ||
      (defined && !is.finite(row$point_estimate)))stop('Endpoint status/definedness mismatch')
    if(row$defined_draws<0 || row$total_draws<row$defined_draws ||
      !identical(row$rng_kind,v4_runner_rng))stop('Endpoint draw count or RNG kind mismatch')
    if(!v4_job_reuses(as.list(job)) && (row$sample_seed!=seed_map$seed[seed_map$domain=='SAMPLE'] ||
      !identical(row$sample_seed_key,seed_map$seed_key[seed_map$domain=='SAMPLE'])))stop('Endpoint sample RNG lineage mismatch')
    if(v4_job_reuses(as.list(job)) && (!is.na(row$sample_seed) || nzchar(row$sample_seed_key)))stop('Stored sample mislabeled as newly generated')
    domain<-if(grepl('NPB',row$method_id,fixed=TRUE))'NPB' else if(grepl('BB',row$method_id,fixed=TRUE))'BB' else 'NONE'
    inner<-if(is.null(row$inner_id))1L else row$inner_id
    domain<-if(domain=='NONE')'NONE' else v4_inner_domain(domain,inner)
    if(v4_job_reuses(as.list(job)) && domain=='BB') {
      source<-v4_get_reuse_source(manifest,as.list(job))
      if(!identical(row$draw_source,'REUSED_STORED_BB_DRAWS') ||
        !identical(row$draw_source_sha256,source$bb_draws$sha256) ||
        !identical(row$seed_key,source$original_seed_key) || row$internal_seed!=source$original_scalar_seed ||
        !identical(row$draw_source_rng_kind,unlist(source$original_rng_kind,use.names=FALSE)))stop('Stored BB provenance mismatch')
    } else if(domain!='NONE' && (row$internal_seed!=seed_map$seed[seed_map$domain==domain] ||
      !identical(row$seed_key,seed_map$seed_key[seed_map$domain==domain])))stop('Endpoint internal RNG lineage mismatch')
  }
  if(!identical(result$sample_diagnostics$job_id,job_id))stop('Sample diagnostic job mismatch')
  hashes<-vapply(result$endpoint_rows,`[[`,character(1),'sample_hash')
  if(length(unique(hashes))!=1L || !identical(hashes[1L],result$sample_diagnostics$sample_hash))stop('Methods do not share one sample')
  ids<-vapply(result$timing_components,`[[`,character(1),'component_id')
  if(anyDuplicated(ids))stop('Duplicate timing components')
  if(any(!vapply(result$timing_components,function(component)is.numeric(component$runtime_seconds) &&
    length(component$runtime_seconds)==1L && is.finite(component$runtime_seconds) &&
    component$runtime_seconds>=0,logical(1))))stop('Invalid component timing')
  lineage_domains<-vapply(result$rng_lineage,`[[`,character(1),'domain')
  expected_domains<-v4_job_domains(as.list(job))
  if(v4_job_reuses(as.list(job)))expected_domains<-c(expected_domains,'SAMPLE_REUSED','BB_REUSED')
  if(anyDuplicated(lineage_domains) || !setequal(lineage_domains,expected_domains))stop('Incomplete RNG domains')
  for(lineage in result$rng_lineage) {
    if(lineage$domain %in% c('SAMPLE_REUSED','BB_REUSED')) {
      source<-v4_get_reuse_source(manifest,as.list(job))
      expected_hash<-if(lineage$domain=='SAMPLE_REUSED')source$response_matrix$sha256 else source$bb_draws$sha256
      if(!identical(lineage$source_sha256,expected_hash) || !identical(lineage$generator,'LOCKED_INPUT_REUSE_NO_NEW_RANDOM_GENERATION'))stop('Stored source lineage mismatch')
      next
    }
    seed<-seed_map[seed_map$domain==lineage$domain,,drop=FALSE]
    if(lineage$initial_scalar_seed!=seed$seed || !identical(lineage$seed_key,seed$seed_key) ||
      !identical(lineage$rng_kind,v4_runner_rng))stop('RNG lineage mismatch')
  }
  if(any(!vapply(result$endpoint_rows,`[[`,character(1),'component_runtime_id') %in% ids))stop('Endpoint timing component missing')
  invisible(TRUE)
}
v4_read_commit <- function(output_dir,job_id,manifest_hash) {
  path<-file.path(output_dir,'commits',paste0(job_id,'.json'))
  if(!file.exists(path))return(NULL)
  commit<-jsonlite::fromJSON(path,simplifyVector=FALSE)
  if(!identical(commit$job_id,job_id) || !identical(commit$manifest_hash,manifest_hash))stop('Committed result manifest/job mismatch')
  if(!is.character(commit$payload_file) || length(commit$payload_file)!=1L ||
    !identical(commit$payload_file,paste0(job_id,'-attempt-',commit$attempt,'.rds')))stop('Unsafe committed payload path')
  payload<-file.path(output_dir,'jobs',commit$payload_file)
  if(!file.exists(payload) || !identical(v4_runner_file_hash(payload),commit$payload_sha256))stop('Committed result checksum mismatch')
  envelope<-readRDS(payload)
  if(!identical(envelope$manifest_hash,manifest_hash) || !identical(envelope$job_id,job_id))stop('Payload lineage mismatch')
  envelope
}
v4_run_shard <- function(manifest,output_dir,shard_id,job_ids,worker,runtime=NULL,
  retry_failed=FALSE,after_publish=NULL) {
  v4_validate_manifest(manifest);hash<-attr(manifest,'manifest_hash')
  if(is.null(hash))stop('Use a saved, SHA-256 verified manifest')
  if(is.null(attr(manifest,'row_index')))manifest<-v4_index_manifest(manifest)
  if(manifest$mode=='GCP')v4_require_gcp(runtime)
  if(anyDuplicated(job_ids) || !length(job_ids) || any(!job_ids %in% manifest$jobs$job_id))stop('Invalid shard job IDs')
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  binding<-file.path(output_dir,'manifest-binding')
  if(dir.create(binding,showWarnings=FALSE))writeLines(hash,file.path(binding,'sha256'))
  if(!file.exists(file.path(binding,'sha256')) ||
    !identical(trimws(readLines(file.path(binding,'sha256'),warn=FALSE)),hash))
    stop('Output directory is bound to another manifest or has an incomplete binding')
  lock<-v4_runner_lock(output_dir,shard_id,hash);on.exit(unlink(lock,recursive=TRUE),add=TRUE)
  checkpoint_path<-file.path(output_dir,paste0('shard-',shard_id,'-checkpoint.json'))
  if(file.exists(checkpoint_path)) {
    previous<-jsonlite::fromJSON(checkpoint_path,simplifyVector=FALSE)
    if(!identical(previous$manifest_hash,hash) || !identical(unlist(previous$job_ids,use.names=FALSE),job_ids))stop('Resume requires identical manifest hash and shard assignment')
  }
  state<-list(schema_version='paperA-v4-shard-checkpoint-1',manifest_hash=hash,
    shard_id=shard_id,job_ids=job_ids,completed=character(),failed=character())
  checkpoint<-function()v4_runner_atomic(checkpoint_path,function(p)writeLines(v4_runner_json(state),p,useBytes=TRUE))
  checkpoint()
  for(job_id in job_ids) {
    existing<-v4_read_commit(output_dir,job_id,hash)
    if(!is.null(existing) && (existing$execution_status=='SUCCESS' || !retry_failed)) {
      if(existing$execution_status=='SUCCESS') {
        v4_validate_job_result(existing$result,manifest,job_id);state$completed<-c(state$completed,job_id)
      } else state$failed<-c(state$failed,job_id)
      checkpoint();next
    }
    # Per-job claim prevents overlapping shards with different writer locks.
    claim<-file.path(output_dir,paste0(job_id,'.lock'))
    if(!dir.create(claim,showWarnings=FALSE))stop('Job already claimed by another writer or unresolved lock')
    writeLines(v4_runner_json(list(job_id=job_id,shard_id=shard_id,manifest_hash=hash,
      pid=Sys.getpid(),host=Sys.info()[['nodename']])),file.path(claim,'owner.json'))
    captured<-tryCatch({
      job<-as.list(manifest$jobs[v4_job_index(manifest,job_id)$job_row,,drop=FALSE]);seeds<-v4_job_seeds(manifest,job_id)
      result<-worker(job,manifest,seeds)
      v4_validate_job_result(result,manifest,job_id)
      list(execution_status='SUCCESS',result=result,error_message='')
    },error=function(e)list(execution_status='EXECUTION_ERROR',result=NULL,error_message=conditionMessage(e)))
    old_attempt<-if(is.null(existing))0L else existing$attempt
    envelope<-c(list(schema_version=if(identical(manifest$schema_version,v4_runner_extension_schema))
      'paperA-v4-job-output-2' else 'paperA-v4-job-output-1',manifest_hash=hash,
      job_id=job_id,shard_id=shard_id,attempt=old_attempt+1L,seeds=v4_job_seeds(manifest,job_id)),captured)
    payload_file<-paste0(job_id,'-attempt-',envelope$attempt,'.rds')
    path<-file.path(output_dir,'jobs',payload_file)
    # Preserve the failed attempt before replacing it with an identical-seed retry.
    if(!is.null(existing)) {
      archive<-file.path(output_dir,'attempts',paste0(job_id,'-attempt-',old_attempt,'.rds'))
      v4_runner_atomic(archive,function(p)saveRDS(existing,p,version=3))
    }
    v4_runner_atomic(path,function(p)saveRDS(envelope,p,version=3))
    commit<-list(schema_version='paperA-v4-job-commit-1',manifest_hash=hash,job_id=job_id,
      execution_status=captured$execution_status,attempt=envelope$attempt,
      payload_file=payload_file,payload_sha256=v4_runner_file_hash(path))
    v4_runner_atomic(file.path(output_dir,'commits',paste0(job_id,'.json')),
      function(p)writeLines(v4_runner_json(commit),p,useBytes=TRUE))
    unlink(claim,recursive=TRUE)
    if(!is.null(after_publish))after_publish(job_id)
    if(captured$execution_status=='SUCCESS')state$completed<-c(state$completed,job_id) else state$failed<-c(state$failed,job_id)
    checkpoint()
  }
  state$status<-if(length(state$failed))'COMPLETE_WITH_EXECUTION_ERRORS' else 'COMPLETE'
  checkpoint();state
}
v4_merge_shards <- function(manifest,output_dirs,require_complete=TRUE) {
  hash<-attr(manifest,'manifest_hash');if(is.null(hash))stop('Saved verified manifest required')
  v4_validate_manifest(manifest)
  if(is.null(attr(manifest,'row_index')))manifest<-v4_index_manifest(manifest)
  # Preallocated job slots and hashed lookup avoid quadratic production merges.
  envelopes<-vector('list',nrow(manifest$jobs));seen<-rep(FALSE,nrow(manifest$jobs))
  for(directory in output_dirs) {
    paths<-list.files(file.path(directory,'commits'),pattern='^r-[0-9a-f]{64}\\.json$',full.names=TRUE)
    for(path in paths) {
      id<-sub('\\.json$','',basename(path))
      if(!exists(id,envir=attr(manifest,'row_index')$index,inherits=FALSE))stop('Unscheduled committed job')
      slot<-v4_job_index(manifest,id)$job_row
      if(seen[slot])stop('Duplicate job across merged shards')
      envelope<-v4_read_commit(directory,id,hash)
      if(envelope$execution_status=='SUCCESS')v4_validate_job_result(envelope$result,manifest,id)
      seen[slot]<-TRUE;envelopes[[slot]]<-envelope
    }
  }
  missing<-manifest$jobs$job_id[!seen]
  if(require_complete && length(missing))stop('Missing scheduled jobs')
  envelopes<-envelopes[seen];names(envelopes)<-manifest$jobs$job_id[seen]
  list(manifest_hash=hash,scheduled_jobs=nrow(manifest$jobs),committed_jobs=length(envelopes),
    execution_errors=vapply(envelopes,function(x)x$execution_status!='SUCCESS',logical(1)),
    missing_job_ids=missing,jobs=envelopes)
}
