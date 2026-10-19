# Phase 5 / Step 5.1: fixed fresh-paired SF04 design. No random generation.
# Run from PAPER: Rscript codebase/research/v4/revision-study/R/core-design.R --build
# Original source and locks are read-only inputs. Sampling belongs to GCP.

v4_core_schema <- 'paperA-v4-core-design-1'
v4_core_study_id <- 'PAPERA-V4-CORE-FRESH-PAIRED-v1'
v4_core_primary_methods <- c('V4-BB-ET-T8-v1','V4-BB-CAL-G025-T8-v1',
  'V4-NPB-ET-T8-v1','V4-NPB-BCA-BOOT-v1','V4-MOKKEN-WALD-v1','V4-MOKKEN-RP-v1')
v4_core_diagnostic_methods <- c('V4-DIAG-SCREENED-IF-WALD-v1',
  'V4-DIAG-SCREENED-BB-BCA-v1')
v4_core_input_lock <- data.frame(
  role=c('generator','truth_oracle','launch_manifest','truth_lock',
    'original_dispatcher','method_contract'),
  path=c(
    'codebase/research/v3/confirmatory-restart/dgp/R/dgp_generators_v3_restart_v1.R',
    'codebase/research/v3/confirmatory-restart/dgp/R/dgp_truth_oracle_v3_restart_v1.R',
    'codebase/research/v3/confirmatory-restart/protocol/artifacts/v3-restart-test-launch-manifest-v1.csv',
    'codebase/research/v3/confirmatory-restart/dgp/artifacts/v3-restart-sf04-truth-lock-v1.csv',
    'codebase/research/v2/evaluation-runs/phase07-training/engine/phase07_engine_core_v1.R',
    'codebase/research/v4/revision-study/protocol/method-contract.yaml'),
  sha256=c(
    '27d38fbafeaf0b175a53d520d5227e71573c121a8ea8cc81e7fbca32632d5d15',
    'ca73df50a39a97ecd36cc860dcdc41ffb096513edfcef11f00f44f30c91c12c3',
    'e6c8c69782431b2b8fc8d8f539613ca1123be8e1573cab7f400dc6d4f7f53621',
    '242fd62bcb0de99bd7dc0ac5f6788b13fbd5ab2dc05f4ccafb21d9bc5ac7fb8a',
    '05ff33b43475945336b73341111822db6db3abcb8aa8ecf789606ba4fd20bcf5',
    'd06d2780beb4d4fdafbbef74dcd4eb7e989943c9fe1af8bbf270a553cd4c9a21'),
  stringsAsFactors=FALSE)

v4_core_file_hash <- function(path) digest::digest(file=path,algo='sha256')
v4_core_spec_hash <- function(spec) {
  digest::digest(serialize(spec,NULL,version=3),algo='sha256',serialize=FALSE)
}
v4_core_assert <- function(test,message) {
  if(!isTRUE(test))stop(message,call.=FALSE)
  invisible(TRUE)
}
v4_core_check_inputs <- function(paper_root,input_lock=v4_core_input_lock) {
  input<-input_lock
  input$absolute_path<-file.path(normalizePath(paper_root,mustWork=TRUE),input$path)
  v4_core_assert(all(file.exists(input$absolute_path)),'Missing pinned core input')
  input$actual_sha256<-vapply(input$absolute_path,v4_core_file_hash,character(1))
  v4_core_assert(all(input$actual_sha256==input$sha256),'Pinned core input SHA-256 mismatch')
  input
}
v4_core_load_sources <- function(paper_root) {
  input<-v4_core_check_inputs(paper_root)
  authority<-new.env(parent=baseenv())
  source(input$absolute_path[input$role=='truth_oracle'],local=authority)
  source(input$absolute_path[input$role=='generator'],local=authority)
  # Original vapply(..., exists) uses an implicit search environment. Bind its
  # presence check explicitly to this isolated authority; constructor math is
  # unchanged and no definitions are installed in the caller's global scope.
  authority$p6_require_truth_oracle<-function() {
    required<-c('p6_scale_h_from_moments','p6_truth_from_finite_mixture',
      'p6_truth_from_normal_logistic','p6_numeric_target_h')
    if(!all(vapply(required,function(name)exists(name,envir=authority,
      mode='function',inherits=FALSE),logical(1))))stop('Missing isolated truth oracle')
    invisible(TRUE)
  }
  # An accidental call fails before touching RNGkind, .Random.seed, or draws.
  forbidden<-function(...)stop('Stochastic generation is forbidden during local design construction',call.=FALSE)
  for(name in c('p6_with_scalar_seed','p6_sample_lmci','p6_sample_hmtc',
    'p6_sample_aqne','p6_sample_cldm'))assign(name,forbidden,envir=authority)
  authority
}
v4_core_read_csv <- function(path) {
  utils::read.csv(path,check.names=FALSE,colClasses='character',
    na.strings=character(),stringsAsFactors=FALSE)
}
v4_core_read_allocation <- function(paper_root) {
  input<-v4_core_check_inputs(paper_root)
  launch<-v4_core_read_csv(input$absolute_path[input$role=='launch_manifest'])
  truth<-v4_core_read_csv(input$absolute_path[input$role=='truth_lock'])
  # Exact positional schema; never let duplicate header names overwrite data.
  truth_header<-c('schema_version','schema_version','evidence_state','cell_ordinal',
    'cell_id','family_id','subfamily_id','original_stratum_id','parent_stratum_id',
    'stratum_subtype_id','evaluation_domain','domain_variant','stress_reason',
    'local_strength','primary_regular_gate_eligible','n','j','target_h',
    'replications','primary_bb_draws','outcome_information_used',
    'performance_outcomes_present','truth_h','truth_h_c99','truth_residual',
    'truth_status','outcome_information_used','performance_outcomes_present')
  v4_core_assert(identical(names(truth),truth_header),'Unexpected truth-lock positional schema')
  v4_core_assert(all(truth[[1]]=='paperA-v3-confirmatory-restart-truth-lock-v1') &&
    all(truth[[2]]=='paperA-v3-confirmatory-restart-cell-allocation-v1'),
    'Duplicate schema_version fields do not match their distinct documented roles')
  v4_core_assert(identical(truth[[21]],truth[[27]]) &&
    identical(truth[[22]],truth[[28]]),'Duplicated outcome flags disagree')
  v4_core_assert(all(truth[[21]]=='NONE') && all(truth[[22]]=='FALSE') &&
    all(launch$outcome_information_used=='NONE') &&
    all(launch$performance_outcomes_present=='FALSE'),'Allocation contains performance outcomes')
  v4_core_assert(nrow(launch)==32L && nrow(truth)==32L &&
    !anyDuplicated(launch$cell_id) && !anyDuplicated(truth[[5]]),'SF04 key/count mismatch')
  launch<-launch[order(as.integer(launch$cell_ordinal)),,drop=FALSE]
  truth<-truth[match(launch$cell_id,truth[[5]]),,drop=FALSE]
  v4_core_assert(identical(as.integer(launch$cell_ordinal),96:127),'Original SF04 ordinal mismatch')
  for(field in setdiff(unique(truth_header),c('schema_version','truth_residual','truth_status'))) {
    if(field %in% names(launch))v4_core_assert(
      identical(launch[[field]],truth[[which(truth_header==field)[1]]]),
      paste('Launch/truth-lock mismatch:',field))
  }
  v4_core_assert(all(launch$evidence_state=='UNTOUCHED_TEST') &&
    all(grepl('-SF04$',launch$subfamily_id)),'Non-SF04 design input')
  list(launch=launch,truth=truth,input=input,duplicate_schema=list(
    schema_version_positions=c(1L,2L),schema_version_roles='truth_lock_and_allocation_distinct',
    outcome_information_used_positions=c(21L,27L),
    performance_outcomes_present_positions=c(22L,28L),duplicate_outcome_flags_identical=TRUE))
}
v4_core_make_spec <- function(cell,authority) {
  switch(cell$family_id,
    'DGP-LMCI-v1'=authority$p6_make_lmci_spec(cell$subfamily_id,cell$j,
      cell$target_h,domain_variant=cell$domain_variant),
    'DGP-HMTC-v1'=authority$p6_make_hmtc_spec(cell$subfamily_id,cell$j,
      cell$target_h,domain_variant=cell$domain_variant),
    'DGP-AQNE-v1'=authority$p6_make_aqne_spec(cell$subfamily_id,cell$j,
      cell$target_h,domain_variant=cell$domain_variant),
    'DGP-CLDM-v1'=authority$p6_make_cldm_spec(cell$subfamily_id,cell$j,
      cell$target_h,local_strength=cell$local_strength,domain_variant=cell$domain_variant),
    stop('Unknown core DGP family',call.=FALSE))
}
# Direct pair loops are separate from the constructor truth aggregation.
v4_core_pair_oracle <- function(marginal,joint) {
  A<-B<-0;minimum_gap<-minimum_pair_denominator<-Inf
  for(i in seq_len(length(marginal)-1L))for(j in seq.int(i+1L,length(marginal))) {
    denominator<-min(marginal[i],marginal[j])-marginal[i]*marginal[j]
    A<-A+joint[i,j]-marginal[i]*marginal[j];B<-B+denominator
    minimum_gap<-min(minimum_gap,abs(marginal[i]-marginal[j]))
    minimum_pair_denominator<-min(minimum_pair_denominator,denominator)
  }
  list(A=A,B=B,H=A/B,minimum_gap=minimum_gap,
    minimum_pair_denominator=minimum_pair_denominator)
}
v4_core_recompute_truth <- function(spec,authority) {
  p<-spec$parameters
  switch(spec$family_id,
    'DGP-LMCI-v1'=authority$p6_truth_from_normal_logistic(p$intercept,
      p$positive_slope,p$signal,rel_tolerance=1e-11,subdivisions=500L),
    'DGP-HMTC-v1'=authority$p6_truth_from_finite_mixture(
      c(1-p$class_probability,p$class_probability),p$conditional_probability),
    'DGP-AQNE-v1'=authority$p6_truth_from_finite_mixture(
      p$class_weight,p$conditional_probability),
    'DGP-CLDM-v1'={
      covariance<-p$global_signal^2*p$class_probability*(1-p$class_probability)*
        outer(p$global_loading,p$global_loading)+p$local_strength^2*tcrossprod(p$local_loading)
      diag(covariance)<-0
      authority$p6_truth_from_margin_covariance(p$marginal,covariance)
    })
}
# Deterministic integration of every residual-factor sign and global class.
# This is a population-law witness, not sampled-data or RNG equivalence.
v4_core_cldm_witness <- function(spec,authority) {
  p<-spec$parameters;k<-ncol(p$local_loading)
  U<-as.matrix(expand.grid(rep(list(c(-1,1)),k)))
  shifts<-p$local_strength*U%*%t(p$local_loading)
  base<-rbind(p$marginal-p$global_signal*p$class_probability*p$global_loading,
    p$marginal+p$global_signal*(1-p$class_probability)*p$global_loading)
  conditional<-rbind(sweep(shifts,2L,base[1L,],`+`),
    sweep(shifts,2L,base[2L,],`+`))
  weights<-c(rep((1-p$class_probability)/nrow(U),nrow(U)),
    rep(p$class_probability/nrow(U),nrow(U)))
  truth<-authority$p6_truth_from_finite_mixture(weights,conditional)
  moment_difference<-max(abs(truth$marginal-spec$truth$marginal),
    abs(truth$joint-spec$truth$joint))
  v4_core_assert(moment_difference<=1e-12,'Enumerated CLDM latent-law moments mismatch')
  witness<-list(global_signal=p$global_signal,global_signal_c99=sprintf('%a',p$global_signal),
    local_strength=p$local_strength,local_strength_c99=sprintf('%a',p$local_strength),
    class_probability=p$class_probability,global_loading=p$global_loading,
    local_loading=p$local_loading,local_kernel=tcrossprod(p$local_loading),
    enumerated_latent_states=nrow(conditional),
    enumerated_latent_moment_max_difference=moment_difference,
    minimum_conditional_probability=min(conditional),
    maximum_conditional_probability=max(conditional))
  if(p$local_pair_numerator_share==0) {
    v4_core_assert(spec$J==3L,'Unexpected zero-pair CLDM dimension')
    patterns<-as.matrix(expand.grid(rep(list(c(0L,1L)),spec$J)))
    pattern_mass<-function(probability,mass)apply(patterns,1L,function(pattern)
      sum(mass*apply(probability,1L,function(q)prod(ifelse(pattern==1L,q,1-q)))))
    original_mass<-pattern_mass(conditional,weights)
    global_only_mass<-pattern_mass(base,c(1-p$class_probability,p$class_probability))
    delta<-max(abs(original_mass-global_only_mass))
    v4_core_assert(delta<=1e-15,'Zero-pair CLDM global-only distribution witness failed')
    witness$zero_pair_distribution_equivalence<-list(
      claim='Integrating independent singleton Rademacher factors gives the identical full observed-response distribution conditional on the global class; RNG paths are not asserted identical.',
      patterns=patterns,original_pattern_probability=original_mass,
      global_only_pattern_probability=global_only_mass,
      max_pattern_probability_difference=delta,
      positive_residual_pair_covariance=FALSE,
      conditional_independence_given_global_class_after_local_integration=TRUE)
  }
  witness
}
v4_core_build <- function(paper_root,write=TRUE) {
  v4_core_assert(requireNamespace('digest',quietly=TRUE) &&
    requireNamespace('jsonlite',quietly=TRUE),'digest and jsonlite are required')
  rng_before<-RNGkind();had_seed<-exists('.Random.seed',.GlobalEnv,inherits=FALSE)
  seed_before<-if(had_seed)get('.Random.seed',.GlobalEnv,inherits=FALSE) else NULL
  allocation<-v4_core_read_allocation(paper_root);authority<-v4_core_load_sources(paper_root)
  wrong_lock<-v4_core_input_lock;wrong_lock$sha256[1L]<-paste(rep('0',64L),collapse='')
  bad_hash_error<-tryCatch({v4_core_check_inputs(paper_root,wrong_lock);NULL},error=identity)
  v4_core_assert(inherits(bad_hash_error,'error') &&
    grepl('SHA-256 mismatch',conditionMessage(bad_hash_error),fixed=TRUE),
    'Input checksum negative control failed')
  guards<-c('p6_with_scalar_seed','p6_sample_lmci','p6_sample_hmtc','p6_sample_aqne','p6_sample_cldm')
  guard_errors<-vapply(guards,function(name)inherits(tryCatch(
    {get(name,envir=authority)(NULL);NULL},error=identity),'error'),logical(1))
  v4_core_assert(all(guard_errors),'Local stochastic guard negative control failed')
  cells<-allocation$launch
  for(field in c('cell_ordinal','n','j','replications','primary_bb_draws'))
    cells[[field]]<-as.integer(cells[[field]])
  for(field in c('target_h','truth_h','local_strength'))
    cells[[field]]<-as.double(ifelse(cells[[field]]=='',NA_character_,cells[[field]]))
  cells$primary_regular_gate_eligible<-cells$primary_regular_gate_eligible=='TRUE'
  v4_core_assert(sum(cells$evaluation_domain=='PRIMARY_REGULAR')==22L &&
    sum(cells$evaluation_domain=='STRESS_DIAGNOSTIC')==10L &&
    all(cells$replications==ifelse(cells$evaluation_domain=='PRIMARY_REGULAR',4000L,2000L)) &&
    sum(cells$replications)==108000L,'Core allocation differs from 22x4000 + 10x2000')
  specs<-vector('list',32L);details<-vector('list',32L);rows<-vector('list',32L)
  for(k in seq_len(32L)) {
    cell<-as.list(cells[k,,drop=FALSE]);spec<-v4_core_make_spec(cell,authority)
    condition_id<-paste0('V4-CORE__',cell$cell_id)
    original_H<-as.double(allocation$truth[[23]][k])
    original_residual<-as.double(allocation$truth[[25]][k])
    t<-spec$truth;p<-spec$parameters
    oracle<-v4_core_pair_oracle(t$marginal,t$joint)
    rebuilt<-v4_core_recompute_truth(spec,authority)
    moment_delta<-max(abs(rebuilt$marginal-t$marginal),abs(rebuilt$joint-t$joint))
    v4_core_assert(spec$J==cell$j && spec$target_H==cell$target_h &&
      identical(spec$family_id,cell$family_id) && identical(spec$subfamily_id,cell$subfamily_id) &&
      identical(p$domain_variant,cell$domain_variant),'Constructor design metadata mismatch')
    v4_core_assert(identical(t$status,allocation$truth[[26]][k]) &&
      abs(t$H-original_H)<=1e-12 && abs(t$target_residual-original_residual)<=1e-12,
      paste('Canonical truth-lock mismatch:',cell$cell_id))
    v4_core_assert(abs(t$H-cell$target_h)<=2e-8 &&
      moment_delta<=1e-12 && abs(oracle$H-t$H)<=1e-12 &&
      abs(oracle$A-t$A)<=1e-12 && abs(oracle$B-t$B)<=1e-12,
      paste('Deterministic moment/H validation failed:',cell$cell_id))
    v4_core_assert(all(t$marginal>0 & t$marginal<1) && t$B>64*.Machine$double.eps &&
      oracle$minimum_pair_denominator>0 && oracle$minimum_gap>64*.Machine$double.eps,
      paste('Unexpected population boundary or tie:',cell$cell_id))
    if(cell$family_id=='DGP-CLDM-v1') {
      v4_core_assert(p$local_strength==cell$local_strength &&
        p$minimum_conditional_probability>0 && p$maximum_conditional_probability<1 &&
        p$local_pair_numerator_share>=0 && p$local_pair_numerator_share<1,
        paste('CLDM dependence/interior validation failed:',cell$cell_id))
      local_kernel<-tcrossprod(p$local_loading)
      expected_local_share<-p$local_strength^2*sum(local_kernel[upper.tri(local_kernel)])/
        (cell$target_h*t$B)
      v4_core_assert(abs(p$local_pair_numerator_share-expected_local_share)<=1e-12,
        'CLDM effective local pair contribution mismatch')
      if(expected_local_share==0)v4_core_assert(cell$cell_ordinal==122L &&
        cell$j==3L && cell$domain_variant=='near_pair_denominator',
        'Unexpected zero local pair contribution')
    } else if(cell$family_id %in% c('DGP-HMTC-v1','DGP-AQNE-v1')) {
      v4_core_assert(all(p$conditional_probability>0 & p$conditional_probability<1),
        'Finite-mixture conditional probability boundary')
    }
    if(cell$domain_variant=='near_pair_denominator')v4_core_assert(
      t$minimum_item_margin<1e-5 && t$minimum_pair_denominator<1e-5,
      'Near-pair denominator construction not retained')
    if(cell$domain_variant=='near_scale_denominator')v4_core_assert(
      t$maximum_item_margin<=5e-6*(1+1e-12) && t$normalized_scale_denominator<5e-6,
      'Near-scale denominator construction not retained')
    local_share<-if(cell$family_id=='DGP-CLDM-v1')p$local_pair_numerator_share else 0
    cldm_witness<-if(cell$family_id=='DGP-CLDM-v1')v4_core_cldm_witness(spec,authority) else NULL
    spec$revision_design<-list(schema_version=v4_core_schema,study_id=v4_core_study_id,
      condition_id=condition_id,original_cell_id=cell$cell_id,
      original_cell_ordinal=cell$cell_ordinal,n=cell$n,replications=cell$replications,
      evaluation_domain=cell$evaluation_domain,stress_reason=cell$stress_reason,
      primary_regular_gate_eligible=cell$primary_regular_gate_eligible,
      excluded=FALSE,exclusion_reason='NONE',sample_branch='FRESH_SHARED_RESPONSE_MATRIX',
      original_response_matrix_identity='UNPROVEN',source_hashes=allocation$input[,c('role','path','sha256')])
    hash<-v4_core_spec_hash(spec);specs[[k]]<-spec
    repeated_spec<-v4_core_make_spec(cell,authority)
    repeated_spec$revision_design<-spec$revision_design
    v4_core_assert(identical(v4_core_spec_hash(repeated_spec),hash),
      paste('Repeated deterministic constructor bytes differ:',cell$cell_id))
    rows[[k]]<-data.frame(schema_version=v4_core_schema,study_id=v4_core_study_id,
      module='A',condition_id=condition_id,sample_spec_id=condition_id,sample_spec_hash=hash,
      original_cell_id=cell$cell_id,original_cell_ordinal=cell$cell_ordinal,
      family_id=cell$family_id,subfamily_id=cell$subfamily_id,
      original_stratum_id=cell$original_stratum_id,parent_stratum_id=cell$parent_stratum_id,
      stratum_subtype_id=cell$stratum_subtype_id,evaluation_domain=cell$evaluation_domain,
      domain_variant=cell$domain_variant,stress_reason=cell$stress_reason,
      local_strength=cell$local_strength,primary_regular_gate_eligible=cell$primary_regular_gate_eligible,
      local_pair_numerator_share=local_share,
      positive_effective_residual_pair_covariance=local_share>0,
      conditional_independence_given_primary_latent=local_share==0,
      n=cell$n,J=cell$j,target_H=cell$target_h,target_H_c99=sprintf('%a',cell$target_h),
      replications=cell$replications,B_draws=2000L,truth_H=t$H,truth_H_c99=sprintf('%a',t$H),
      canonical_truth_H=original_H,canonical_truth_H_c99=sprintf('%a',original_H),
      target_residual=t$target_residual,population_A=t$A,population_B=t$B,
      minimum_item_margin=t$minimum_item_margin,maximum_item_margin=t$maximum_item_margin,
      minimum_marginal_gap=t$minimum_marginal_order_gap,
      minimum_pair_denominator=t$minimum_pair_denominator,
      normalized_scale_denominator=t$normalized_scale_denominator,
      truth_status=t$status,profile=p$profile,excluded=FALSE,exclusion_reason='NONE',
      stringsAsFactors=FALSE)
    details[[k]]<-list(condition_id=condition_id,original_cell_id=cell$cell_id,
      target_H=cell$target_h,truth_H=t$H,canonical_truth_H=original_H,
      canonical_H_absolute_difference=abs(t$H-original_H),
      canonical_residual_absolute_difference=abs(t$target_residual-original_residual),
      target_H_absolute_residual=abs(t$H-cell$target_h),
      independent_pair_H_absolute_difference=abs(oracle$H-t$H),
      reconstructed_parameter_moment_max_difference=moment_delta,
      population_marginal=t$marginal,population_A=t$A,population_B=t$B,
      minimum_marginal_gap=t$minimum_marginal_order_gap,
      minimum_pair_denominator=t$minimum_pair_denominator,truth_status=t$status,
      domain_variant=cell$domain_variant,local_strength=cell$local_strength,
      local_pair_numerator_share=local_share,
      positive_effective_residual_pair_covariance=local_share>0,
      conditional_independence_given_primary_latent=local_share==0,
      CLDM_latent_law_witness=cldm_witness,
      original_stress_label_has_zero_effective_local_pair_component=cell$cell_ordinal==122L,
      repeated_constructor_spec_hash_identical=TRUE,
      pass=TRUE)
  }
  design<-do.call(rbind,rows);rownames(design)<-NULL;names(specs)<-design$condition_id
  seed_after<-if(exists('.Random.seed',.GlobalEnv,inherits=FALSE))get('.Random.seed',.GlobalEnv,inherits=FALSE) else NULL
  rng_unchanged<-identical(rng_before,RNGkind()) && identical(seed_before,seed_after) &&
    identical(had_seed,exists('.Random.seed',.GlobalEnv,inherits=FALSE))
  v4_core_assert(rng_unchanged,'Deterministic build changed RNG state')
  validation<-list(schema_version='paperA-v4-core-design-validation-1',step_id='5.1',
    status='PASS',local_R=as.character(getRversion()),study_id=v4_core_study_id,
    branch='FRESH_PAIRED_ORIGINAL_MATRIX_IDENTITY_UNPROVEN',
    scheduled_conditions=32L,regular_conditions=22L,stress_conditions=10L,
    scheduled_replications=108000L,regular_replications=88000L,stress_replications=20000L,
    primary_methods=length(v4_core_primary_methods),diagnostic_methods=length(v4_core_diagnostic_methods),
    endpoint_rows_at_main_B=864000L,excluded_conditions=0L,
    interpretation_notes=list(CLDM_ordinal_122='Original near-pair J3 modification sets item1 local loading to zero; remaining items use distinct residual factors. Eta=.03 is retained but local pair numerator share is zero. Preserve original stress metadata without claiming positive observed pair local dependence.'),
    stochastic_sampler_calls=0L,RNG_state_unchanged=rng_unchanged,
    blocked_stochastic_entrypoint_negative_controls=length(guards),
    checksum_mismatch_negative_control_passed=TRUE,
    repeated_constructor_spec_hashes_identical=TRUE,
    source_hashes=allocation$input[,c('role','path','sha256','actual_sha256')],
    truth_lock_duplicate_headers=allocation$duplicate_schema,
    canonical_truth_tolerance=1e-12,parameter_moment_tolerance=1e-12,
    independent_pair_tolerance=1e-12,target_root_residual_tolerance=2e-8,
    max_canonical_H_absolute_difference=max(vapply(details,`[[`,numeric(1),'canonical_H_absolute_difference')),
    max_target_H_absolute_residual=max(vapply(details,`[[`,numeric(1),'target_H_absolute_residual')),
    max_independent_pair_H_absolute_difference=max(vapply(details,`[[`,numeric(1),'independent_pair_H_absolute_difference')),
    max_parameter_moment_difference=max(vapply(details,`[[`,numeric(1),'reconstructed_parameter_moment_max_difference')),
    checks=list(all_fixed_conditions_retained=TRUE,source_hashes_match=TRUE,
      truth_lock_matches=TRUE,interior_margins_positive_denominators=TRUE,
      distinct_population_margins=TRUE,domain_variants_preserved=TRUE,
      CLDM_local_dependence_preserved=TRUE,no_performance_outcome_inputs=TRUE),
    seed_finalization='DEFERRED_TO_STEP_5.5',conditions=details)
  if(write) {
    E<-file.path(paper_root,'codebase/research/v4/revision-study')
    dir.create(file.path(E,'protocol'),showWarnings=FALSE,recursive=TRUE)
    dir.create(file.path(E,'tests'),showWarnings=FALSE,recursive=TRUE)
    csv_path<-file.path(E,'protocol/core-design.csv');rds_path<-file.path(E,'protocol/core-specs.rds')
    utils::write.csv(design,csv_path,row.names=FALSE,na='')
    saveRDS(specs,rds_path,version=3,compress=FALSE)
    readback<-readRDS(rds_path)
    v4_core_assert(identical(names(readback),design$condition_id) &&
      identical(vapply(readback,v4_core_spec_hash,character(1)),
        setNames(design$sample_spec_hash,design$condition_id)),'Serialized spec roundtrip mismatch')
    validation$serialized_spec_roundtrip<-TRUE
    validation$output_hashes<-list(core_design_csv=v4_core_file_hash(csv_path),
      core_specs_rds=v4_core_file_hash(rds_path),
      core_design_R=v4_core_file_hash(file.path(E,'R/core-design.R')),
      core_comparison_yaml=v4_core_file_hash(file.path(E,'protocol/core-comparison.yaml')))
    jsonlite::write_json(validation,file.path(E,'tests/core-design-validation.json'),
      auto_unbox=TRUE,pretty=TRUE,digits=17,na='null',null='null')
  }
  list(design=design,specs=specs,validation=validation)
}
v4_core_read_specs <- function(path,expected_sha256=NULL) {
  if(!is.null(expected_sha256))v4_core_assert(
    identical(v4_core_file_hash(path),expected_sha256),'Core specs RDS checksum mismatch')
  specs<-readRDS(path)
  v4_core_assert(is.list(specs) && length(specs)==32L && !anyDuplicated(names(specs)) &&
    all(vapply(specs,function(spec)identical(spec$revision_design$schema_version,
      v4_core_schema),logical(1))),'Unsupported core specification list')
  specs
}
if(sys.nframe()==0L) {
  args<-commandArgs(trailingOnly=TRUE)
  if(identical(args,'--build')) {
    result<-v4_core_build(getwd());cat('PASS: 32 conditions / 108000 replications; RNG unchanged\n')
    cat('max canonical H delta:',format(result$validation$max_canonical_H_absolute_difference,digits=17),'\n')
  } else stop('Use --build from the Paper A root; sourcing only defines deterministic helpers')
}
