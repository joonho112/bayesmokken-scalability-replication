# Step 4.5: integrated fixed-input verification. No stochastic work is run.
# Execute from revision-study: Rscript tests/test-comparators.R
source('R/method-interface.R')
source('R/mokken-wald.R')
source('R/npb-bca.R')
source('R/legacy-adapters.R')
source('tests/fixtures/binary-fixtures.R')
stopifnot(requireNamespace('jsonlite',quietly=TRUE), requireNamespace('digest',quietly=TRUE))
seed_exists <- exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
seed_before <- if(seed_exists)get('.Random.seed',envir=.GlobalEnv) else NULL
kind_before <- RNGkind()
options_before <- options()
checks <- list()
check <- function(name,value,detail=NULL) {
  checks[[name]] <<- list(passed=isTRUE(value),detail=detail)
  if(!isTRUE(value))stop(paste('Comparator integration failed:',name))
}
close <- function(a,b,tol=1e-12) {
  identical(is.finite(a),is.finite(b)) &&
    all(abs(a[is.finite(a)]-b[is.finite(b)])<=tol)
}
rows <- list()
for(name in names(v4_fixtures$X)) {
  X <- v4_fixtures$X[[name]]; point <- v4_h_state(X)$H
  fixed <- v4_fixtures$weights(nrow(X))
  direct <- apply(fixed,1L,function(w)v4_h_state(X,w)$H)
  fast <- v4_h_draws(X,fixed)$H
  check(paste0(name,'_weighted_direct_oracle'),close(direct,fast))
  jack <- v4_delete_one_H(X)
  oracle <- vapply(seq_len(nrow(X)),function(i)v4_h_state(X[-i,,drop=FALSE])$H,numeric(1))
  check(paste0(name,'_delete_one_direct_oracle'),close(jack,oracle))
  # Algebra vector exercises endpoints; it is not a simulated bootstrap sample.
  draws <- v4_fixtures$synthetic_draws
  bb <- v4_bb_intervals(draws,point,nrow(X))
  np <- v4_npb_percentile(draws,point)
  bca <- v4_npb_bca(X,draws,point)
  mk <- v4_mokken_intervals(X,point)
  diagnostic <- v4_screened_diagnostics(X,draws,point)
  results <- c(bb,list(npb=np,bca=bca),mk,diagnostic)
  check(paste0(name,'_eight_unique_methods'),
        setequal(vapply(results,`[[`,character(1),'method_id'),v4_method_ids)&&length(results)==8L)
  check(paste0(name,'_shared_point'),all(vapply(results,function(r)close(r$point_estimate,point),logical(1))))
  check(paste0(name,'_schema_and_success_consistency'),all(vapply(results,function(r){
    required <- c('method_id','engine_id','point_estimate','lower','upper','interval_defined',
                  'status','warning_messages','error_message','defined_draws','total_draws',
                  'runtime_seconds','interval_length')
    all(required %in% names(r)) &&
      identical(r$interval_defined,is.finite(r$lower)&&is.finite(r$upper)&&r$lower<=r$upper) &&
      identical(r$interval_defined,r$status %in% c('OK','OK_WITH_WARNINGS','OK_WITH_UNDEFINED_DRAWS'))
  },logical(1))))
  if(is.finite(point)) {
    q <- stats::quantile(draws,c(.025,.975),type=8,names=FALSE,fuzz=v4_quantile_fuzz)
    check(paste0(name,'_type8_independent_endpoint'),close(c(bb$raw$lower,bb$raw$upper),q)&&close(c(np$lower,np$upper),q))
    check(paste0(name,'_calibration_identity_and_nesting'),
      bb$calibrated$lower<=bb$raw$lower && bb$calibrated$upper>=bb$raw$upper &&
      abs(bb$calibrated$interval_length/bb$raw$interval_length-(1+.25/sqrt(nrow(X))))<1e-12)
  } else check(paste0(name,'_undefined_sample_all_methods'),
              all(vapply(results,function(r)!r$interval_defined && r$status=='UNDEFINED_POINT_ESTIMATE',logical(1))))
  rows[[name]] <- lapply(results,function(r)r[c('method_id','point_estimate','lower','upper',
    'status','warning_messages','error_message','defined_draws','total_draws')])
}

# Explicit possible ordinary multinomial count rows, not random resampling.
X <- v4_fixtures$X$tied;n <- nrow(X)
counts <- matrix(1,1,n)
for(i in seq_len(n))for(j in seq_len(n))if(i!=j) {
  z <- rep(1,n);z[i]<-0;z[j]<-2;counts<-rbind(counts,z)
}
counts<-rbind(counts,n*diag(n))
draws<-v4_h_draws(X,counts)$H
bca<-v4_npb_bca(X,draws)
check('tied_no_extra_BCa_90_percent_screen',sum(is.finite(draws))==57L &&
        length(draws)==65L && bca$interval_defined && bca$defined_fraction<.9 &&
        any(bca$extreme_order_statistic_flags),list(status=bca$status,warning=bca$warning_messages))
mk<-v4_mokken_intervals(X)
check('tied_standard_Wald_and_RP_return',mk$wald$interval_defined&&mk$rp$interval_defined)
screen<-v4_screened_diagnostics(X,v4_fixtures$synthetic_draws,0)
check('tied_historical_screens_are_diagnostics',screen$screened_wald$status=='SCREEN_REFUSAL'&&
        screen$screened_bca$status=='SCREEN_REFUSAL')

X<-v4_fixtures$X$constant_item;mk<-v4_mokken_intervals(X)
check('constant_item_functional_defined_API_refusal',is.finite(v4_h_state(X)$H)&&
        mk$wald$status=='PACKAGE_ERROR'&&mk$rp$status=='PACKAGE_ERROR')
X<-v4_fixtures$X$perfect;mk<-v4_mokken_intervals(X)
bca<-v4_npb_bca(X,seq(.8,1.2,length.out=2000))
check('perfect_boundary_preserves_real_failures',mk$wald$interval_defined&&
        mk$rp$status=='RP_TRANSFORM_UNDEFINED'&&bca$status=='BCA_ERROR'&&
        bca$bca_failure_reason=='DEGENERATE_ACCELERATION'&&bca$delete_one_direct_recheck)
partial<-c(seq(-.4,.7,length.out=1799),rep(NA_real_,201))
bb<-v4_bb_intervals(partial,.3,60);np<-v4_npb_percentile(partial,.3)
check('new_90_percent_output_policy_typed',bb$raw$status=='INSUFFICIENT_DEFINED_BB_DRAWS'&&
        np$status=='INSUFFICIENT_DEFINED_NPB_DRAWS'&&
        np$refusal_attribution=='STUDY_OUTPUT_POLICY_NOT_GENERIC_PERCENTILE_FAILURE')
bb<-v4_bb_intervals(seq(.8,1.2,length.out=2000),1,60)
check('endpoints_not_clipped_to_functional_upper_bound',bb$calibrated$upper>1)
negative<-v4_mokken_intervals(v4_fixtures$X$negative)
check('negative_H_preserved',negative$wald$point_estimate==-3&&negative$wald$lower<0)
for(n in c(50L,100L,200L,500L,1000L)) {
  X<-cbind(c(rep(1,n-1L),0),c(rep(0,n-1L),1))
  mk<-v4_mokken_intervals(X)
  check(paste0('large_negative_H_no_added_package_refusal_n',n),
    mk$wald$interval_defined&&mk$rp$interval_defined&&
    abs(mk$wald$backend_H+(n-1L))<=1e-12*max(1,n-1L)&&
    mk$wald$point_parity_rule=='RELATIVE_SCALE_DIAGNOSTIC_NO_ADDED_INTERVAL_REFUSAL')
}

seed_after_exists<-exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
check('no_RNG_state_created_or_changed',identical(seed_exists,seed_after_exists)&&
        (!seed_exists||identical(seed_before,get('.Random.seed',envir=.GlobalEnv))))
check('RNGkind_unchanged',identical(kind_before,RNGkind()))
check('session_options_unchanged',identical(options_before,options()))
individual<-c('tests/mokken-parity.json','tests/npb-bca-parity.json','tests/legacy-parity.json')
check('individual_package_parity_reports_PASS',all(vapply(individual,function(p)
  identical(jsonlite::fromJSON(p,simplifyVector=FALSE)$status,'PASS'),logical(1))))
files<-c('R/method-interface.R','R/mokken-wald.R','R/npb-bca.R','R/legacy-adapters.R',
         'tests/fixtures/binary-fixtures.R',individual,'tests/test-comparators.R')
report<-list(schema_version='paperA-v4-integrated-comparator-validation-1',step='4.5',
  status='PASS',scope='Deterministic fixed input / algebra only; no stochastic inference or coverage validation',
  R_version=as.character(getRversion()),packages=list(mokken=as.character(packageVersion('mokken')),
  boot=as.character(packageVersion('boot'))),check_count=length(checks),checks=checks,
  fixtures=rows,source_sha256=as.list(setNames(vapply(files,function(p)
    digest::digest(file=p,algo='sha256'),character(1)),files)))
jsonlite::write_json(report,'tests/comparator-integration.json',pretty=TRUE,auto_unbox=TRUE,na='null',digits=16)
cat('PASS:',length(checks),'integrated fixed-input checks; RNG unchanged\n')
