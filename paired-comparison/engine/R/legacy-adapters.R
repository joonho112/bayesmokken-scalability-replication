# Paper A v4 Step 4.4. Deterministic interval adapters; no draws are generated.
# Source method-interface.R first. These diagnostics deliberately preserve the
# historical regular-order screens and are not standard Wald or NPB BCa.
.v4_legacy_anchor <- local({
  files <- vapply(sys.frames(), function(f) {
    if (is.null(f$ofile)) '' else as.character(f$ofile)[1L]
  }, character(1))
  files <- files[nzchar(files)]
  if (length(files)) dirname(normalizePath(tail(files, 1L), mustWork=TRUE)) else getwd()
})

v4_legacy_source_map <- function(project_root=NULL) {
  if (is.null(project_root)) {
    starts <- unique(c(.v4_legacy_anchor, getwd()))
    project_root <- NULL
    for (start in starts) {
      current <- normalizePath(start, mustWork=TRUE)
      repeat {
        if (file.exists(file.path(current, 'codebase/research/v4/revision-study/protocol/method-contract.yaml'))) {
          project_root <- current
          break
        }
        parent <- dirname(current)
        if (identical(parent, current)) break
        current <- parent
      }
      if (!is.null(project_root)) break
    }
    if (is.null(project_root)) stop('Cannot locate Paper A project root')
  }
  relative <- c(
    theory='codebase/research/v2/theory-validation/R/h_theory_validation_core_v1.R',
    candidate='codebase/research/v2/candidates/core/R/candidate_core_v1.R',
    phase07='codebase/research/v2/evaluation-runs/phase07-training/engine/phase07_engine_core_v1.R',
    public_interval='codebase/research/v4/revision-study/inventory/public-bayesmokken-0.9.0/R/bb-interval.R',
    public_abort='codebase/research/v4/revision-study/inventory/public-bayesmokken-0.9.0/R/validate-data.R'
  )
  hashes <- c(
    theory='630e88ad2716465b2bdeb0529fcd43c5b00a8a1f87b5f1491881a08478b849c8',
    candidate='fe5abe15265e32fe94af572d50483be54f14f30bc4b6758e6e70cfb67d911779',
    phase07='05ff33b43475945336b73341111822db6db3abcb8aa8ecf789606ba4fd20bcf5',
    public_interval='2a23b1a679adf6a9cf75e958c1c13f8eacad32e669ea35a2319f64d524f2a824',
    public_abort='3355ac48b6a1bbb175120282a58dd26696ce3454edf00fd2c3bc007a4bfacaf6'
  )
  list(project_root=normalizePath(project_root, mustWork=TRUE),
       relative_paths=as.list(relative), paths=as.list(stats::setNames(file.path(project_root, relative),names(relative))),
       sha256=as.list(hashes), public_version='0.9.0',
       public_commit='2cfcf40ab77079cd01ae3c9df1dd528ed611473d',
       historical_BB_minimum_defined_draws=100L,
       revision_BB_minimum_defined_draws='max(100,ceil(0.90*B_draws))',
       source_loading='Original theory/core definitions; only p7_if_wald_result and p7_npb_percentile_result extracted from Phase 07')
}

.v4_interval_input <- function(draws, point) {
  if (!is.numeric(draws) || is.matrix(draws) || is.data.frame(draws))
    stop('draws must be one numeric vector')
  if (!is.numeric(point) || length(point)!=1L) stop('point must be one numeric value')
  finite <- is.finite(draws)
  list(draws=draws[finite], point=as.numeric(point), defined=sum(finite),
       total=length(draws), minimum=max(100L, ceiling(0.90*length(draws))))
}

.v4_interval_extra <- function(info) {
  list(confidence_level=0.95, minimum_defined_draws=as.integer(info$minimum),
       finite_draw_fraction=if(info$total) info$defined/info$total else NA_real_,
       quantile_type=8L, quantile_fuzz=4*.Machine$double.eps,
       endpoint_clipping='NONE', per_replication_method_cascade='FORBIDDEN',
       draw_filter_policy='FINITE_ONLY_WITH_EXPLICIT_DEFINED_COUNTS_AND_STATUS',
       package_versions=list(R=as.character(getRversion()), bayesmokken_public='0.9.0'),
       public_source_commit='2cfcf40ab77079cd01ae3c9df1dd528ed611473d',
       public_interval_source_sha256='2a23b1a679adf6a9cf75e958c1c13f8eacad32e669ea35a2319f64d524f2a824')
}

# New IDs use the public 0.9.0 finite-draw rule, not historical SF04 fixed100.
v4_bb_intervals <- function(draws, point, n) {
  if (!is.numeric(n) || length(n)!=1L || !is.finite(n) || n<2L || n!=as.integer(n))
    stop('n must be an integer of at least 2')
  info <- .v4_interval_input(draws, point)
  status <- if (!is.finite(point)) 'UNDEFINED_POINT_ESTIMATE' else
    if (info$defined<info$minimum) 'INSUFFICIENT_DEFINED_BB_DRAWS' else
      if (info$defined<info$total) 'OK_WITH_UNDEFINED_DRAWS' else 'OK'
  endpoint <- c(NA_real_, NA_real_)
  if (status %in% c('OK','OK_WITH_UNDEFINED_DRAWS'))
    endpoint <- stats::quantile(info$draws, c((1-0.95)/2,(1+0.95)/2),
                               names=FALSE, type=8L, na.rm=FALSE,
                               fuzz=4*.Machine$double.eps)
  midpoint <- (endpoint[1L]+endpoint[2L])/2
  halfwidth <- (endpoint[2L]-endpoint[1L])/2
  make <- function(method_id, gamma, original_id) {
    multiplier <- 1+gamma/sqrt(n)
    v4_result(method_id, point, midpoint-multiplier*halfwidth,
              midpoint+multiplier*halfwidth, status,
              info$defined, info$total,
              extra=c(.v4_interval_extra(info), list(n=as.integer(n), gamma=gamma,
                raw_lower=endpoint[1L], raw_upper=endpoint[2L], midpoint=midpoint,
                width_multiplier=multiplier, historical_method_id=original_id,
                historical_SF04_minimum_defined_draws=100L,
                interval_policy='PUBLIC_0.9.0_MAX100_CEIL90_FINITE_TYPE8')))
  }
  list(raw=make('V4-BB-ET-T8-v1',0,'CMP-RAW-BB-EQUAL-TAIL-v1'),
       calibrated=make('V4-BB-CAL-G025-T8-v1',0.25,'P7-FS-WIDTH-RAW-G025-v1'))
}

v4_npb_percentile <- function(draws, point) {
  info <- .v4_interval_input(draws, point)
  status <- if (!is.finite(point)) 'UNDEFINED_POINT_ESTIMATE' else
    if (info$defined<info$minimum) 'INSUFFICIENT_DEFINED_NPB_DRAWS' else
      if (info$defined<info$total) 'OK_WITH_UNDEFINED_DRAWS' else 'OK'
  endpoint <- c(NA_real_,NA_real_)
  if (status %in% c('OK','OK_WITH_UNDEFINED_DRAWS'))
    endpoint <- stats::quantile(info$draws, c((1-0.95)/2,(1+0.95)/2),
                               names=FALSE, type=8L, na.rm=FALSE,
                               fuzz=4*.Machine$double.eps)
  v4_result('V4-NPB-ET-T8-v1', point, endpoint[1L], endpoint[2L], status,
            info$defined, info$total, extra=c(.v4_interval_extra(info),list(
              interval_policy='TYPE8_PERCENTILE_STUDY_SPECIFIC_90_PERCENT_FINITE_DRAWS',
              refusal_attribution='STUDY_OUTPUT_POLICY_NOT_GENERIC_PERCENTILE_FAILURE',
              historical_method_id='CMP-NPB-PERCENTILE-v1')))
}

# Private environments keep original helpers out of the shared common API.
# Whole orchestration files and their options()/DGP functions are not executed.
.v4_legacy_backend <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) return(cached)
    source_map <- v4_legacy_source_map()
    if (!requireNamespace('digest',quietly=TRUE)) stop('digest is required to verify frozen source SHA-256')
    for (key in names(source_map$sha256)) {
      actual <- digest::digest(file=source_map$paths[[key]], algo='sha256')
      if (!identical(actual,source_map$sha256[[key]]))
        stop(paste('Frozen legacy source SHA-256 mismatch:',key))
    }
    env <- new.env(parent=baseenv())
    sys.source(source_map$paths$theory,envir=env)
    sys.source(source_map$paths$candidate,envir=env)
    selected <- c('p7_if_wald_result','p7_npb_percentile_result')
    found <- character()
    for (expr in parse(source_map$paths$phase07)) {
      if (is.call(expr) && identical(expr[[1L]],as.name('<-')) &&
          is.symbol(expr[[2L]]) && as.character(expr[[2L]]) %in% selected) {
        eval(expr,envir=env)
        found <- c(found,as.character(expr[[2L]]))
      }
    }
    if (!setequal(found,selected)) stop('Frozen Phase 07 deterministic interval functions unavailable')
    cached <<- list(env=env,sources=source_map)
    cached
  }
})

.v4_screen_status <- function(original_status, point, bca=FALSE) {
  if (!is.finite(point)) return('UNDEFINED_POINT_ESTIMATE')
  if (original_status %in% c('OK','OK_WITH_UNDEFINED_DRAWS')) return(original_status)
  if (grepl('NONREGULAR_MARGINAL_TIE|NONREGULAR_ITEM_MARGIN_BOUNDARY|DELETE_ACTIVE_CELL_CHANGE', original_status))
    return('SCREEN_REFUSAL')
  if (bca) 'BCA_ERROR' else 'NUMERIC_ERROR'
}

v4_screened_diagnostics <- function(X, bb_draws, point) {
  X <- v4_validate_X(X)
  info <- .v4_interval_input(bb_draws,point)
  direct <- v4_h_state(X)
  load <- v4_capture(.v4_legacy_backend())
  if (is.null(load$value)) {
    make <- function(id,bca) v4_result(id,point,status=if(!is.finite(point))
      'UNDEFINED_POINT_ESTIMATE' else if(bca) 'BCA_ERROR' else 'NUMERIC_ERROR',
      defined_draws=if(bca)info$defined else 0L,total_draws=if(bca)info$total else 0L,
      warnings=load$warnings,error_message=load$error_message,extra=list(
        diagnostic_only=TRUE, original_status='LEGACY_SOURCE_LOAD_ERROR',
        direct_point_estimate=direct$H,denominator_mass=direct$B,n=nrow(X),J=ncol(X)))
    return(list(screened_wald=make('V4-DIAG-SCREENED-IF-WALD-v1',FALSE),
                screened_bca=make('V4-DIAG-SCREENED-BB-BCA-v1',TRUE)))
  }
  backend <- load$value
  env <- backend$env
  shared <- list(diagnostic_only=TRUE, direct_point_estimate=direct$H,
                 denominator_mass=direct$B,n=nrow(X),J=ncol(X),
                 historical_regular_order_screen=TRUE,endpoint_clipping='NONE',
                 source_provenance=backend$sources,
                 package_versions=list(R=as.character(getRversion()),digest=as.character(utils::packageVersion('digest'))))
  if_capture <- v4_capture(env$tv_scale_if_state(X,rep(1/nrow(X),nrow(X)),env$tv_default_config()))
  wald_capture <- if (is.null(if_capture$value)) if_capture else
    v4_capture(env$p7_if_wald_result(if_capture$value,nrow(X),0.95))
  wald <- wald_capture$value
  if (is.null(wald)) {
    screened_wald <- v4_result('V4-DIAG-SCREENED-IF-WALD-v1',point,
      status=if(!is.finite(point))'UNDEFINED_POINT_ESTIMATE' else 'NUMERIC_ERROR',
      warnings=c(if_capture$warnings,wald_capture$warnings),error_message=wald_capture$error_message,
      extra=c(shared,list(original_status='LEGACY_WALD_EXECUTION_ERROR',failure_class='BACKEND_ERROR')))
  } else {
    canonical <- .v4_screen_status(wald$status,point)
    ok <- canonical %in% c('OK','OK_WITH_UNDEFINED_DRAWS')
    screened_wald <- v4_result('V4-DIAG-SCREENED-IF-WALD-v1',point,
      if(ok)wald$lower else NA_real_,if(ok)wald$upper else NA_real_,canonical,
      warnings=unique(c(if_capture$warnings,wald_capture$warnings,if_capture$value$warnings)),
      extra=c(shared,list(original_status=wald$status,original_point_estimate=wald$point_estimate,
        standard_error=wald$standard_error,
        variance_estimate=wald$standard_error^2,
        variance_convention='sample_variance_IF_over_n_n_minus_1_v1',
        failure_class=if(ok)'' else wald$status,original_result=wald)))
  }
  acceleration_capture <- v4_capture(env$tv_jackknife_acceleration(X,env$tv_default_config()))
  bca_capture <- v4_capture({
    if (is.null(acceleration_capture$value)) stop(acceleration_capture$error_message)
    context <- env$v2_new_candidate_context(bb_draws,point,level=0.95,
      point_status=if(is.finite(point))'OK' else 'UNDEFINED_POINT_ESTIMATE',
      minimum_defined_draws=100L,endpoint_clipping=env$v2_endpoint_policy_none())
    env$v2_bca_bb(context,acceleration_result=acceleration_capture$value,z0_tie_convention='strict_less')
  })
  bca <- bca_capture$value
  if (is.null(bca)) {
    screened_bca <- v4_result('V4-DIAG-SCREENED-BB-BCA-v1',point,
      status=if(!is.finite(point))'UNDEFINED_POINT_ESTIMATE' else 'BCA_ERROR',
      defined_draws=info$defined,total_draws=info$total,
      warnings=c(acceleration_capture$warnings,bca_capture$warnings),error_message=bca_capture$error_message,
      extra=c(shared,list(original_status='LEGACY_BCA_EXECUTION_ERROR',failure_class='BACKEND_ERROR')))
  } else {
    canonical <- .v4_screen_status(bca$status,point,TRUE)
    ok <- canonical %in% c('OK','OK_WITH_UNDEFINED_DRAWS')
    screened_bca <- v4_result('V4-DIAG-SCREENED-BB-BCA-v1',point,
      if(ok)bca$lower else NA_real_,if(ok)bca$upper else NA_real_,canonical,
      bca$defined_draws,bca$total_draws,
      warnings=unique(c(acceleration_capture$warnings,bca_capture$warnings,acceleration_capture$value$warnings)),
      extra=c(shared,list(original_status=bca$status,acceleration_status=acceleration_capture$value$status,
        acceleration_result=acceleration_capture$value[intersect(
          c('status','warnings','n','acceleration','convention','delete_values',
            'failure_indices','failure_reasons','jackknife_center','jackknife_spread_sum_squares'),
          names(acceleration_capture$value))],minimum_defined_draws=100L,
        quantile_type=8L,z0_tie_convention='strict_less',failure_class=if(ok)'' else bca$status,
        original_result=bca)))
  }
  list(screened_wald=screened_wald,screened_bca=screened_bca)
}

# Reproducible fixed-fixture verification used to write tests/legacy-parity.json.
# No seed, RNG, DGP, respondent-resampling, or bootstrap-weight calls occur.
v4_legacy_parity_checks <- function(fixtures=v4_fixtures) {
  had_seed <- exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
  seed_before <- if(had_seed)get('.Random.seed',envir=.GlobalEnv,inherits=FALSE) else NULL
  rng_before <- RNGkind()
  options_before <- options()
  backend <- .v4_legacy_backend()
  sources <- backend$sources
  original <- backend$env
  public <- new.env(parent=baseenv())
  public_root <- dirname(sources$paths$public_interval)
  # Original .bm_abort is the sole external function used by this interval
  # helper. Extract its definition without loading the package or generators.
  for (expr in parse(file.path(public_root,'validate-data.R'))) {
    if (is.call(expr) && identical(expr[[1L]],as.name('<-')) &&
        is.symbol(expr[[2L]]) && identical(as.character(expr[[2L]]),'.bm_abort'))
      eval(expr,envir=public)
  }
  sys.source(sources$paths$public_interval,envir=public)
  same_number <- function(a,b,tolerance=0) {
    if (length(a)!=length(b)) return(FALSE)
    if (all(is.na(a))&&all(is.na(b))) return(TRUE)
    isTRUE(all.equal(as.numeric(a),as.numeric(b),tolerance=tolerance,check.attributes=FALSE))
  }
  endpoint_error <- function(a,b) {
    aa <- c(a$lower,a$upper);bb <- c(b$lower,b$upper)
    if (all(is.finite(aa))&&all(is.finite(bb))) max(abs(aa-bb)) else NA_real_
  }
  vector <- fixtures$synthetic_draws
  cases <- list(
    complete=list(draws=vector,point=0.2),
    exactly_90_percent=list(draws=c(vector[1:1800],rep(NA_real_,200)),point=0.2),
    below_90_percent=list(draws=c(vector[1:1799],rep(NA_real_,201)),point=0.2),
    historical_fixed100_only=list(draws=c(vector[1:100],rep(NA_real_,1900)),point=0.2),
    exactly100=list(draws=seq(-2,2,length.out=100),point=-0.5),
    fewer_than100=list(draws=seq(-2,2,length.out=99),point=-0.5),
    undefined_point=list(draws=vector,point=NA_real_),
    mixed_nonfinite=list(draws=c(vector[1:1996],NA_real_,NaN,Inf,-Inf),point=0.2),
    empty=list(draws=numeric(),point=0.2),
    constant_draws=list(draws=rep(1,2000),point=1)
  )
  bb_rows <- list();npb_rows <- list();errors <- numeric();nesting <- logical()
  for (case_name in names(cases)) {
    case <- cases[[case_name]]
    for (n in c(2L,50L,100000L)) {
      got <- v4_bb_intervals(case$draws,case$point,n)
      for (method in c('raw','calibrated')) {
        ref <- public$.bm_interval_from_draws(case$draws,case$point,n,
          interval=if(method=='raw')'equal_tail' else 'calibrated')
        result <- got[[method]]
        err <- endpoint_error(result,ref)
        if(is.finite(err)) errors <- c(errors,err)
        pass <- identical(result$status,ref$status) &&
          same_number(c(result$lower,result$upper),c(ref$lower,ref$upper)) &&
          identical(result$defined_draws,ref$defined_draws) &&
          identical(result$total_draws,ref$total_draws) &&
          identical(result$minimum_defined_draws,ref$minimum_defined_draws)
        bb_rows[[length(bb_rows)+1L]] <- list(fixture=case_name,n=n,method=method,
          pass=pass,status=result$status,public_status=ref$status,
          endpoint_max_abs_error=err,lower=result$lower,upper=result$upper,
          defined_draws=result$defined_draws,total_draws=result$total_draws,
          minimum_defined_draws=result$minimum_defined_draws)
      }
      if (got$raw$interval_defined) nesting <- c(nesting,
        got$calibrated$lower<=got$raw$lower && got$raw$upper<=got$calibrated$upper &&
        same_number(got$calibrated$interval_length,
                    (1+0.25/sqrt(n))*got$raw$interval_length,1e-14))
    }
    npb <- v4_npb_percentile(case$draws,case$point)
    ref <- original$p7_npb_percentile_result(case$draws,case$point,0.95)
    npb_rows[[length(npb_rows)+1L]] <- list(fixture=case_name,
      pass=identical(npb$status,ref$status) && same_number(c(npb$lower,npb$upper),c(ref$lower,ref$upper)) &&
        identical(npb$defined_draws,as.integer(ref$defined_draws)) &&
        identical(npb$total_draws,as.integer(ref$total_draws)),
      status=npb$status,original_status=ref$status,endpoint_max_abs_error=endpoint_error(npb,ref))
  }
  diagnostic_X <- fixtures$X
  patterns2 <- as.matrix(expand.grid(x1=0:1,x2=0:1))
  diagnostic_X$delete_one_tie <- patterns2[rep(1:4,c(1,1,2,1)),,drop=FALSE]
  diagnostic_X$zero_IF_variance <- rbind(matrix(c(0,0),5,2,byrow=TRUE),
    matrix(c(1,1),3,2,byrow=TRUE),matrix(c(1,0),2,2,byrow=TRUE))
  diagnostics <- list()
  for (fixture_name in names(diagnostic_X)) {
    X <- diagnostic_X[[fixture_name]];point <- v4_h_state(X)$H
    got <- v4_screened_diagnostics(X,vector,point)
    if_state <- original$tv_scale_if_state(X,rep(1/nrow(X),nrow(X)))
    ref_wald <- original$p7_if_wald_result(if_state,nrow(X),0.95)
    accel <- original$tv_jackknife_acceleration(X)
    context <- original$v2_new_candidate_context(vector,point,level=0.95,
      point_status=if(is.finite(point))'OK' else 'UNDEFINED_POINT_ESTIMATE',
      minimum_defined_draws=100L,endpoint_clipping=original$v2_endpoint_policy_none())
    ref_bca <- original$v2_bca_bb(context,acceleration_result=accel,z0_tie_convention='strict_less')
    wald <- got$screened_wald;bca <- got$screened_bca
    diagnostics[[fixture_name]] <- list(n=nrow(X),J=ncol(X),point=point,
      denominator_mass=v4_h_state(X)$B,
      wald=list(pass=identical(wald$original_status,ref_wald$status) &&
        same_number(c(wald$lower,wald$upper),c(ref_wald$lower,ref_wald$upper)) &&
        same_number(wald$standard_error,ref_wald$standard_error),
        status=wald$status,original_status=wald$original_status,
        standard_error=wald$standard_error,endpoint_max_abs_error=endpoint_error(wald,ref_wald)),
      bca=list(pass=identical(bca$original_status,ref_bca$status) &&
        same_number(c(bca$lower,bca$upper),c(ref_bca$lower,ref_bca$upper)) &&
        identical(bca$acceleration_status,accel$status),
        status=bca$status,original_status=bca$original_status,
        acceleration_status=bca$acceleration_status,
        failure_reasons=accel$failure_reasons,
        endpoint_max_abs_error=endpoint_error(bca,ref_bca)))
  }
  # Genuine non-screen BCa failures: strict-less z0 extreme and short draw set.
  X <- diagnostic_X$regular;point <- v4_h_state(X)$H
  extra_bca <- lapply(list(extreme_z0=rep(point+1,2000),insufficient=vector[1:99]),function(draws) {
    got <- v4_screened_diagnostics(X,draws,point)$screened_bca
    list(status=got$status,original_status=got$original_status,
         pass=identical(got$status,'BCA_ERROR'))
  })
  sparse <- cases$historical_fixed100_only
  historical <- original$v2_raw_equal_tail_bb(original$v2_new_candidate_context(
    sparse$draws,sparse$point,minimum_defined_draws=100L,
    endpoint_clipping=original$v2_endpoint_policy_none()))
  revision <- v4_bb_intervals(sparse$draws,sparse$point,50L)$raw
  policy_difference <- list(total_draws=2000L,defined_draws=100L,
    original_SF04_BB_minimum=100L,public_revision_BB_minimum=1800L,
    original_status=historical$status,public_revision_status=revision$status,
    pass=identical(historical$status,'OK_WITH_UNDEFINED_DRAWS') &&
      identical(revision$status,'INSUFFICIENT_DEFINED_BB_DRAWS'))
  checks <- c(public_BB_exact_endpoint_status_count_parity=all(vapply(bb_rows,`[[`,logical(1),'pass')),
    NPB_original_exact_endpoint_status_count_parity=all(vapply(npb_rows,`[[`,logical(1),'pass')),
    calibration_nesting_and_width_identity=all(nesting),
    original_screened_Wald_parity=all(vapply(diagnostics,function(x)x$wald$pass,logical(1))),
    original_screened_BB_BCa_parity=all(vapply(diagnostics,function(x)x$bca$pass,logical(1))),
    tied_screen_typed=identical(diagnostics$tied$wald$status,'SCREEN_REFUSAL') &&
      identical(diagnostics$tied$bca$status,'SCREEN_REFUSAL'),
    delete_one_tie_screen_typed=identical(diagnostics$delete_one_tie$bca$status,'SCREEN_REFUSAL'),
    zero_IF_variance_genuine_failure_typed=identical(diagnostics$zero_IF_variance$wald$status,'NUMERIC_ERROR') &&
      identical(diagnostics$zero_IF_variance$wald$original_status,'DEGENERATE_IF_VARIANCE'),
    genuine_BCa_failures_typed=all(vapply(extra_bca,`[[`,logical(1),'pass')),
    historical_public_draw_policy_distinction=policy_difference$pass,
    negative_H_preserved=diagnostics$negative$point<0,
    no_endpoint_clipping=v4_bb_intervals(cases$exactly100$draws,-0.5,2L)$calibrated$upper>1,
    RNGkind_unchanged=identical(rng_before,RNGkind()),
    random_seed_unchanged=identical(had_seed,exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)) &&
      (!had_seed || identical(seed_before,get('.Random.seed',envir=.GlobalEnv,inherits=FALSE))),
    session_options_unchanged=identical(options_before,options()))
  report <- list(schema_version='paperA-v4-legacy-parity-v1',step='4.4',
    status=if(all(checks))'PASS' else 'FAIL',
    evidence='FIXED_BINARY_FIXTURES_AND_DETERMINISTIC_SYNTHETIC_DRAW_VECTORS_ONLY',
    R_version=R.version.string,quantile_type=8L,quantile_fuzz=4*.Machine$double.eps,
    sources=sources,checks=as.list(checks),
    public_BB_comparisons=length(bb_rows),NPB_comparisons=length(npb_rows),
    diagnostic_fixture_count=length(diagnostics),
    maximum_public_BB_endpoint_abs_error=if(length(errors))max(errors) else NA_real_,
    BB_endpoint_parity=bb_rows,NPB_endpoint_parity=npb_rows,
    screened_diagnostic_parity=diagnostics,additional_BCa_failures=extra_bca,
    version_policy_distinction=policy_difference,
    regeneration_command=paste('Rscript -e',shQuote(paste0(
      "source('codebase/research/v4/revision-study/R/method-interface.R'); ",
      "source('codebase/research/v4/revision-study/R/legacy-adapters.R'); ",
      "source('codebase/research/v4/revision-study/tests/fixtures/binary-fixtures.R'); ",
      "jsonlite::write_json(v4_legacy_parity_checks(), 'codebase/research/v4/revision-study/tests/legacy-parity.json', auto_unbox=TRUE, pretty=TRUE, digits=17, na='null')"))))
  if (!all(checks)) stop(paste('Legacy parity failed:',paste(names(checks)[!checks],collapse=', ')))
  report
}
