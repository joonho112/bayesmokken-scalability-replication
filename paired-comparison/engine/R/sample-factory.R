# Step 5.5: fixed-spec cloud sample factory. Sourcing performs no RNG calls.
# Bind once with v4_factory_bind(payload_root, verified_runtime), or inherit
# `root` and `runtime` from run/run-shard.R. Pure descriptor validation is local.
v4_factory_schema <- 'paperA-v4-locked-sample-factory-1'
v4_factory_rng <- c("L'Ecuyer-CMRG",'Inversion','Rejection')
v4_factory_hash_conventions <- c('SHA256_OF_R_SERIALIZE_VERSION3_UNCOMPRESSED_BYTES',
  'SHA256_OF_CANONICAL_JSON_V1')
v4_factory_sources <- data.frame(role=c('truth_oracle','generator'),path=c(
  'codebase/research/v3/confirmatory-restart/dgp/R/dgp_truth_oracle_v3_restart_v1.R',
  'codebase/research/v3/confirmatory-restart/dgp/R/dgp_generators_v3_restart_v1.R'),
  sha256=c('ca73df50a39a97ecd36cc860dcdc41ffb096513edfcef11f00f44f30c91c12c3',
    '27d38fbafeaf0b175a53d520d5227e71573c121a8ea8cc81e7fbca32632d5d15'),
  stringsAsFactors=FALSE)
.v4_factory_state <- new.env(parent=emptyenv())
.v4_factory_state$files<-new.env(hash=TRUE,parent=emptyenv())
.v4_factory_state$records<-new.env(hash=TRUE,parent=emptyenv())
.v4_factory_state$root<-NULL;.v4_factory_state$runtime<-NULL
.v4_factory_state$authority<-NULL;.v4_factory_state$active<-NULL
.v4_factory_state$registry_input<-NULL;.v4_factory_state$registry<-NULL
.v4_factory_state$rds_reads<-0L;.v4_factory_state$source_reads<-0L
.v4_factory_state$descriptor_cache_hits<-0L;.v4_factory_state$delegations<-0L
v4_factory_assert <- function(test,message) {
  if(!isTRUE(test))stop(message,call.=FALSE)
  invisible(TRUE)
}
v4_factory_string <- function(value,label) {
  v4_factory_assert(is.character(value) && length(value)==1L && !is.na(value) &&
    nzchar(value),paste('Invalid',label));value
}
v4_factory_integer <- function(value,label) {
  v4_factory_assert(is.numeric(value) && length(value)==1L && is.finite(value) &&
    value>=2 && value<=.Machine$integer.max && value==floor(value),paste('Invalid',label))
  as.integer(value)
}
v4_factory_sha256 <- function(value,label) {
  value<-v4_factory_string(value,label)
  v4_factory_assert(grepl('^[0-9a-f]{64}$',value),paste('Invalid SHA-256:',label));value
}
v4_factory_file_hash <- function(path) digest::digest(file=path,algo='sha256')
v4_factory_json <- function(value) as.character(jsonlite::toJSON(value,
  auto_unbox=TRUE,null='null',na='null',digits=17,dataframe='rows',pretty=FALSE))
v4_factory_spec_hash <- function(spec,convention) {
  v4_factory_assert(convention %in% v4_factory_hash_conventions,'Unknown specification hash convention')
  value<-if(convention=='SHA256_OF_R_SERIALIZE_VERSION3_UNCOMPRESSED_BYTES')
    serialize(spec,NULL,version=3) else v4_factory_json(spec)
  digest::digest(value,algo='sha256',serialize=FALSE)
}
v4_factory_safe_path <- function(relative,payload_root) {
  relative<-v4_factory_string(relative,'project-relative specification path')
  v4_factory_assert(!grepl('(^/|^[A-Za-z]:|\\\\|(^|/)\\.\\.?(/|$))',relative),
    'Unsafe project-relative specification path')
  root<-normalizePath(payload_root,mustWork=TRUE)
  absolute<-normalizePath(file.path(root,relative),mustWork=TRUE)
  v4_factory_assert(startsWith(absolute,paste0(root,'/')),'Specification path escapes payload root')
  absolute
}
v4_factory_bind <- function(payload_root,runtime=NULL) {
  root<-normalizePath(payload_root,mustWork=TRUE)
  v4_factory_assert(is.null(.v4_factory_state$root) ||
    identical(.v4_factory_state$root,root),'Sample factory is already bound to another payload root')
  if(!is.null(runtime)) {
    v4_factory_assert(exists('v4_require_gcp',mode='function',inherits=TRUE),
      'Runner GCP runtime guard is unavailable')
    v4_require_gcp(runtime)
    .v4_factory_state$runtime<-runtime
  }
  .v4_factory_state$root<-root
  invisible(TRUE)
}
v4_factory_root <- function(payload_root=NULL) {
  if(!is.null(payload_root))v4_factory_bind(payload_root)
  if(is.null(.v4_factory_state$root)) {
    scope<-environment(v4_sample_factory)
    v4_factory_assert(exists('root',envir=scope,inherits=TRUE),
      'Bind a checksummed payload root before using the sample factory')
    v4_factory_bind(get('root',envir=scope,inherits=TRUE))
  }
  .v4_factory_state$root
}
v4_factory_require_runtime <- function() {
  # Fail before disk reads, metadata queries, seed access, or sampler dispatch
  # on a local machine. Metadata is queried at most once per factory instance.
  v4_factory_assert(identical(Sys.info()[['sysname']],'Linux'),
    'Sample generation is allowed only on verified GCP Linux')
  v4_factory_assert(exists('v4_require_gcp',mode='function',inherits=TRUE) &&
    exists('v4_verify_gcp',mode='function',inherits=TRUE),'Runner GCP runtime guard is unavailable')
  if(is.null(.v4_factory_state$runtime)) {
    scope<-environment(v4_sample_factory)
    candidate<-if(exists('runtime',envir=scope,inherits=TRUE))
      get('runtime',envir=scope,inherits=TRUE) else v4_verify_gcp()
    v4_require_gcp(candidate)
    .v4_factory_state$runtime<-candidate
  }
  v4_require_gcp(.v4_factory_state$runtime) # constant-time token/platform check
  invisible(TRUE)
}
v4_factory_conditions <- function(conditions) {
  if(is.data.frame(conditions))conditions<-lapply(seq_len(nrow(conditions)),
    function(i)as.list(conditions[i,,drop=FALSE]))
  v4_factory_assert(is.list(conditions) && length(conditions)>0L,'Nonempty condition descriptors required')
  ids<-vapply(conditions,function(d)v4_factory_string(d$condition_id,'condition_id'),character(1))
  v4_factory_assert(!anyDuplicated(ids),'Duplicate sample condition descriptors')
  names(conditions)<-ids;conditions
}
v4_factory_descriptor <- function(descriptor) {
  required<-c('condition_id','spec_file','spec_key','spec_file_sha256',
    'sample_spec_id','sample_spec_hash','spec_hash_convention','n','J')
  v4_factory_assert(is.list(descriptor) && all(required %in% names(descriptor)),
    'Incomplete fixed specification descriptor')
  result<-descriptor[required]
  for(field in c('condition_id','spec_file','spec_key','sample_spec_id','spec_hash_convention'))
    result[[field]]<-v4_factory_string(result[[field]],field)
  result$spec_file_sha256<-v4_factory_sha256(result$spec_file_sha256,'spec_file_sha256')
  result$sample_spec_hash<-v4_factory_sha256(result$sample_spec_hash,'sample_spec_hash')
  result$n<-v4_factory_integer(result$n,'n');result$J<-v4_factory_integer(result$J,'J')
  v4_factory_assert(identical(result$sample_spec_id,result$spec_key),
    'Specification ID differs from locked specification key')
  v4_factory_assert(result$spec_hash_convention %in% v4_factory_hash_conventions,
    'Unknown specification hash convention')
  result
}
v4_factory_validate_parameters <- function(spec,descriptor) {
  families<-c('DGP-LMCI-v1','DGP-HMTC-v1','DGP-AQNE-v1','DGP-CLDM-v1')
  v4_factory_assert(is.list(spec) && spec$family_id %in% families &&
    identical(spec$fixed_scale,TRUE) && identical(spec$item_selection_performed,FALSE) &&
    identical(spec$response_scale,'binary_0_1'),'Unsupported fixed binary specification')
  J<-v4_factory_integer(spec$J,'specification J')
  v4_factory_assert(J==descriptor$J && length(spec$item_ids)==J &&
    !anyDuplicated(spec$item_ids),'Specification dimensions/item IDs mismatch')
  if(!is.null(spec$revision_design$condition_id))v4_factory_assert(
    identical(spec$revision_design$condition_id,descriptor$spec_key),'Specification key metadata mismatch')
  if(!is.null(spec$revision_design$n))v4_factory_assert(
    spec$revision_design$n==descriptor$n,'Specification sample-size metadata mismatch')
  p<-spec$parameters
  vector_ok<-function(x,positive=FALSE)is.numeric(x) && length(x)==J &&
    all(is.finite(x)) && (!positive || all(x>0))
  scalar_ok<-function(x,lower=-Inf,upper=Inf)is.numeric(x) && length(x)==1L &&
    is.finite(x) && x>lower && x<upper
  interior<-function(x)is.matrix(x) && is.numeric(x) && ncol(x)==J &&
    all(is.finite(x)) && all(x>0 & x<1)
  ok<-switch(spec$family_id,
    'DGP-LMCI-v1'=vector_ok(p$intercept) && vector_ok(p$positive_slope,TRUE) &&
      scalar_ok(p$signal,0) && identical(p$latent_distribution,'standard_normal'),
    'DGP-HMTC-v1'=scalar_ok(p$class_probability,0,1) && interior(p$conditional_probability) &&
      nrow(p$conditional_probability)==2L,
    'DGP-AQNE-v1'=is.numeric(p$class_weight) && all(is.finite(p$class_weight)) &&
      all(p$class_weight>0) && abs(sum(p$class_weight)-1)<=1e-12 &&
      interior(p$conditional_probability) && nrow(p$conditional_probability)==length(p$class_weight),
    'DGP-CLDM-v1'={
      if(!vector_ok(p$marginal,TRUE) || any(p$marginal>=1) ||
        !vector_ok(p$global_loading,TRUE) || !scalar_ok(p$global_signal,0) ||
        !scalar_ok(p$class_probability,0,1) || !scalar_ok(p$local_strength) ||
        p$local_strength<0 ||
        !is.matrix(p$local_loading) || nrow(p$local_loading)!=J ||
        ncol(p$local_loading)<1L || any(!is.finite(p$local_loading)))FALSE else {
        shift<-p$local_strength*rowSums(abs(p$local_loading))
        all(p$marginal-p$global_signal*p$class_probability*p$global_loading-shift>0) &&
          all(p$marginal+p$global_signal*(1-p$class_probability)*p$global_loading+shift<1)
      }
    })
  v4_factory_assert(ok,'Fixed sampler parameter dimensions or probability domain invalid')
  invisible(TRUE)
}
v4_factory_checked_file <- function(descriptor,payload_root) {
  absolute<-v4_factory_safe_path(descriptor$spec_file,payload_root)
  key<-paste(absolute,descriptor$spec_file_sha256,sep='|')
  if(exists(key,envir=.v4_factory_state$files,inherits=FALSE))
    return(get(key,envir=.v4_factory_state$files,inherits=FALSE))
  actual<-v4_factory_file_hash(absolute)
  v4_factory_assert(identical(actual,descriptor$spec_file_sha256),'Specification RDS file checksum mismatch')
  bundle<-readRDS(absolute);.v4_factory_state$rds_reads<-.v4_factory_state$rds_reads+1L
  specs<-if(is.list(bundle) && is.list(bundle$specs))bundle$specs else bundle
  v4_factory_assert(is.list(specs) && length(specs)>0L && !is.null(names(specs)) &&
    all(nzchar(names(specs))) && !anyDuplicated(names(specs)),'Specification RDS must contain a named spec list or bundle$specs')
  record<-list(specs=specs,actual_file_sha256=actual,absolute_path=absolute)
  assign(key,record,envir=.v4_factory_state$files);record
}
v4_factory_select_spec <- function(descriptor,payload_root=NULL) {
  descriptor<-v4_factory_descriptor(descriptor);root<-v4_factory_root(payload_root)
  fingerprint<-digest::digest(v4_factory_json(descriptor),algo='sha256',serialize=FALSE)
  if(exists(fingerprint,envir=.v4_factory_state$records,inherits=FALSE)) {
    .v4_factory_state$descriptor_cache_hits<-.v4_factory_state$descriptor_cache_hits+1L
    return(get(fingerprint,envir=.v4_factory_state$records,inherits=FALSE))
  }
  file<-v4_factory_checked_file(descriptor,root)
  v4_factory_assert(descriptor$spec_key %in% names(file$specs),'Locked specification key not found')
  spec<-file$specs[[descriptor$spec_key]]
  actual<-v4_factory_spec_hash(spec,descriptor$spec_hash_convention)
  v4_factory_assert(identical(actual,descriptor$sample_spec_hash),'Locked specification content hash mismatch')
  v4_factory_validate_parameters(spec,descriptor)
  record<-list(spec=spec,descriptor=descriptor,actual_spec_hash=actual,
    actual_file_sha256=file$actual_file_sha256)
  assign(fingerprint,record,envir=.v4_factory_state$records);record
}
v4_factory_load_sources <- function(payload_root=NULL) {
  if(!is.null(.v4_factory_state$authority))return(.v4_factory_state$authority)
  root<-v4_factory_root(payload_root);authority<-new.env(parent=baseenv())
  receipt<-v4_factory_sources
  for(i in seq_len(nrow(receipt))) {
    path<-v4_factory_safe_path(receipt$path[i],root)
    actual<-v4_factory_file_hash(path)
    v4_factory_assert(identical(actual,receipt$sha256[i]),'Original DGP source checksum mismatch')
    receipt$actual_sha256[i]<-actual
    sys.source(path,envir=authority)
    .v4_factory_state$source_reads<-.v4_factory_state$source_reads+1L
  }
  authority$p6_with_scalar_seed<-v4_factory_delegate_seed
  forbidden<-function(...)stop('Cloud sampling must read fixed parameters; constructor/calibration calls are forbidden',call.=FALSE)
  for(name in c('p6_make_lmci_spec','p6_make_hmtc_spec','p6_make_aqne_spec',
    'p6_make_cldm_spec','p6_numeric_target_h'))assign(name,forbidden,envir=authority)
  .v4_factory_state$source_receipt<-receipt;.v4_factory_state$authority<-authority
  authority
}
v4_factory_validate_job_context <- function(job) {
  v4_factory_assert(is.list(job) && all(c('condition_id','sample_seed','sample_seed_key','rng_kind') %in% names(job)),
    'Runner must supply explicit sample seed context')
  seed<-job$sample_seed
  v4_factory_assert(is.numeric(seed) && length(seed)==1L && is.finite(seed) &&
    seed>=1 && seed<=.Machine$integer.max && seed==floor(seed),'Invalid explicit sample scalar seed')
  v4_factory_string(job$sample_seed_key,'sample_seed_key')
  v4_factory_assert(identical(unlist(job$rng_kind,use.names=FALSE),v4_factory_rng),
    'Explicit sample RNG kind differs from locked contract')
  invisible(TRUE)
}
v4_factory_delegate_seed <- function(seed,code) {
  v4_factory_require_runtime()
  active<-.v4_factory_state$active
  v4_factory_assert(!is.null(active) && seed==active$sample_seed &&
    identical(RNGkind(),v4_factory_rng) && exists('.Random.seed',.GlobalEnv,inherits=FALSE),
    'Original sampler seed does not match initialized runner context')
  .v4_factory_state$delegations<-.v4_factory_state$delegations+1L
  # No RNGkind(), set.seed(), or restoration here. The runner owns that outer
  # scope and records the actual post-sampler state before its own restoration.
  force(code)
}
v4_sample_factory <- function(job,conditions) {
  v4_factory_require_runtime() # hard local guard precedes sampler/seed handling
  v4_factory_validate_job_context(job)
  v4_factory_assert(identical(RNGkind(),v4_factory_rng) &&
    exists('.Random.seed',.GlobalEnv,inherits=FALSE),'Runner sample RNG context has not been initialized')
  if(is.null(.v4_factory_state$registry) ||
    !identical(conditions,.v4_factory_state$registry_input)) {
    .v4_factory_state$registry<-v4_factory_conditions(conditions)
    .v4_factory_state$registry_input<-conditions
  }
  registry<-.v4_factory_state$registry
  v4_factory_assert(job$condition_id %in% names(registry),'Unscheduled sample condition')
  record<-v4_factory_select_spec(registry[[job$condition_id]])
  d<-record$descriptor;spec<-record$spec
  for(field in c('sample_spec_id','sample_spec_hash'))if(!is.null(job[[field]]))
    v4_factory_assert(identical(job[[field]],d[[field]]),'Job/spec descriptor lineage mismatch')
  authority<-v4_factory_load_sources()
  v4_factory_assert(is.null(.v4_factory_state$active),'Sample factory does not support reentrant generation')
  .v4_factory_state$active<-job;before<-.v4_factory_state$delegations
  on.exit({.v4_factory_state$active<-NULL},add=TRUE)
  sampler<-switch(spec$family_id,'DGP-LMCI-v1'=authority$p6_sample_lmci,
    'DGP-HMTC-v1'=authority$p6_sample_hmtc,'DGP-AQNE-v1'=authority$p6_sample_aqne,
    'DGP-CLDM-v1'=authority$p6_sample_cldm)
  X<-sampler(spec,d$n,job$sample_seed)
  v4_factory_assert(.v4_factory_state$delegations-before==1L && is.matrix(X) &&
    identical(dim(X),c(d$n,d$J)) && all(!is.na(X) & X %in% c(0,1)),
    'Original sampler output or delegated RNG scope mismatch')
  attr(X,'sample_spec_id')<-d$sample_spec_id
  attr(X,'sample_spec_hash')<-record$actual_spec_hash
  attr(X,'sample_spec_file_sha256')<-record$actual_file_sha256
  attr(X,'sample_spec_hash_convention')<-d$spec_hash_convention
  X
}
v4_factory_validate_descriptors <- function(conditions,payload_root) {
  registry<-v4_factory_conditions(conditions)
  records<-lapply(registry,v4_factory_select_spec,payload_root=payload_root)
  v4_factory_load_sources(payload_root)
  data.frame(condition_id=names(records),family_id=vapply(records,
    function(r)r$spec$family_id,character(1)),n=vapply(records,
    function(r)r$descriptor$n,integer(1)),J=vapply(records,
    function(r)r$descriptor$J,integer(1)),actual_spec_hash=vapply(records,
    function(r)r$actual_spec_hash,character(1)),actual_file_sha256=vapply(records,
    function(r)r$actual_file_sha256,character(1)),stringsAsFactors=FALSE)
}
v4_factory_cache_receipt <- function() list(schema_version=v4_factory_schema,
  RDS_reads=.v4_factory_state$rds_reads,source_reads=.v4_factory_state$source_reads,
  cached_RDS_files=length(ls(.v4_factory_state$files)),
  cached_descriptors=length(ls(.v4_factory_state$records)),
  descriptor_cache_hits=.v4_factory_state$descriptor_cache_hits,
  stochastic_sampler_delegations=.v4_factory_state$delegations,
  verified_GCP_runtime_cached=!is.null(.v4_factory_state$runtime),
  source_receipt=.v4_factory_state$source_receipt)
