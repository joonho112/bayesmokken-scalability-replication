# Paper A v4 common binary interface. Defining this file never draws randomness.
v4_engine_id <- 'paperA-v4-binary-engine-1'
v4_zero_tol <- 64*.Machine$double.eps
v4_near_zero <- sqrt(.Machine$double.eps)
v4_quantile_fuzz <- 4*.Machine$double.eps
v4_method_ids <- c('V4-BB-ET-T8-v1','V4-BB-CAL-G025-T8-v1','V4-NPB-ET-T8-v1','V4-NPB-BCA-BOOT-v1','V4-MOKKEN-WALD-v1','V4-MOKKEN-RP-v1','V4-DIAG-SCREENED-IF-WALD-v1','V4-DIAG-SCREENED-BB-BCA-v1')
v4_validate_X <- function(X) {
 X <- as.matrix(X)
 if(!is.numeric(X)&&!is.logical(X)) stop('X must be a binary numeric matrix')
 if(nrow(X)<2L||ncol(X)<2L||anyNA(X)||any(!X %in% c(0,1))) stop('Require >=2 complete rows and >=2 binary items')
 storage.mode(X) <- 'double'
 X
}
# Direct pairwise oracle; no smooth-order screening. Zero weights are allowed
# for ordinary resamples and delete-one fixtures.
v4_h_state <- function(X,weights=NULL,zero_tol=v4_zero_tol) {
 X <- as.matrix(X);storage.mode(X)<-'double';n<-nrow(X);J<-ncol(X)
 if(n<1L||J<2L||anyNA(X)||any(!X %in% c(0,1))) stop('Invalid binary functional input')
 if(is.null(weights))weights<-rep(1/n,n)
 if(length(weights)!=n||any(!is.finite(weights))||any(weights<0)||sum(weights)<=0)stop('Invalid respondent weights')
 weights<-weights/sum(weights)
 p<-as.numeric(crossprod(weights,X));joint<-crossprod(X,X*weights)
 index<-combn(J,2L);a<-d<-numeric(ncol(index))
 for(k in seq_len(ncol(index))) {
  i<-index[1,k];j<-index[2,k];a[k]<-joint[i,j]-p[i]*p[j];d[k]<-min(p[i],p[j])-p[i]*p[j]
 }
 A<-sum(a);den<-sum(d);H<-if(is.finite(den)&&den>zero_tol)A/den else NA_real_
 list(H=H,A=A,B=den,marginal=p,pair_covariance=a,pair_denominator=d,status=if(is.finite(H))'OK'else'UNDEFINED_POINT_ESTIMATE',near_zero=is.finite(den)&&den>zero_tol&&den<=v4_near_zero,nonconstant=sum(apply(X[weights>0,,drop=FALSE],2L,function(z)length(unique(z))>1L)),minimum_marginal_gap=min(diff(sort(p))))
}
# Kernel from margins and E(total score squared), exact ratio-of-sums identity.
v4_h_from_moments <- function(marginal,expected_score_squared,zero_tol=v4_zero_tol) {
 marginal<-as.matrix(marginal);J<-ncol(marginal)
 s<-rowSums(marginal);pair_product<-(s^2-rowSums(marginal^2))/2
 A<-(as.numeric(expected_score_squared)-s)/2-pair_product
 sorted<-t(apply(marginal,1L,sort))
 minimum_sum<-as.vector(sorted %*% rev(seq.int(0,J-1L)))
 den<-minimum_sum-pair_product
 H<-A/den;H[!is.finite(H)|!is.finite(den)|den<=zero_tol]<-NA_real_
 list(H=H,A=A,B=den,marginal=marginal)
}
v4_h_draws <- function(X,weights,zero_tol=v4_zero_tol) {
 X<-v4_validate_X(X);weights<-as.matrix(weights)
 if(ncol(weights)!=nrow(X)||any(!is.finite(weights))||any(weights<0)||any(rowSums(weights)<=0))stop('Invalid weight matrix')
 weights<-weights/rowSums(weights)
 v4_h_from_moments(weights%*%X,as.vector(weights%*%(rowSums(X)^2)),zero_tol)
}
v4_delete_one_H <- function(X) {
 X<-v4_validate_X(X);n<-nrow(X);p<-colMeans(X)
 m<-(matrix(n*p,n,ncol(X),byrow=TRUE)-X)/(n-1)
 e<-(sum(rowSums(X)^2)-rowSums(X)^2)/(n-1)
 H<-v4_h_from_moments(m,e)$H
 # Re-evaluate nearly constant jackknife coefficients with the direct oracle.
 # This changes arithmetic only; it adds no variance/acceleration rejection rule.
 direct_recheck<-all(is.finite(H)) && diff(range(H))<=128*.Machine$double.eps*max(1,max(abs(H)))
 if(direct_recheck)H<-vapply(seq_len(n),function(i)v4_h_state(X[-i,,drop=FALSE])$H,numeric(1))
 attr(H,'direct_recheck')<-direct_recheck
 H
}
v4_result <- function(method_id,point_estimate,lower=NA_real_,upper=NA_real_,status='OK',defined_draws=0L,total_draws=0L,warnings=character(),error_message='',runtime_seconds=NA_real_,extra=list()) {
 if(!method_id %in% v4_method_ids)stop('Unknown v4 method ID')
 defined<-is.finite(lower)&&is.finite(upper)&&lower<=upper
 successful<-status %in% c('OK','OK_WITH_UNDEFINED_DRAWS','OK_WITH_WARNINGS')
 if(successful&&!defined)status<-'NONFINITE_OR_REVERSED_INTERVAL'
 if(defined&&!successful)stop('Failure status supplied with valid endpoints')
 if(!is.finite(point_estimate)&&defined)stop('Interval supplied without a finite point estimate')
 if(status=='OK'&&length(warnings))status<-'OK_WITH_WARNINGS'
 base<-list(method_id=method_id,engine_id=v4_engine_id,point_estimate=as.numeric(point_estimate),lower=as.numeric(lower),upper=as.numeric(upper),interval_defined=defined,status=status,warning_messages=as.character(warnings),error_message=as.character(error_message),defined_draws=as.integer(defined_draws),total_draws=as.integer(total_draws),runtime_seconds=as.numeric(runtime_seconds),interval_length=if(defined)upper-lower else NA_real_)
 if(length(intersect(names(extra),names(base))))stop('Extra fields would overwrite common schema')
 c(base,extra)
}
v4_capture <- function(expr) {
 warnings<-character();error_message<-''
 value<-withCallingHandlers(tryCatch(expr,error=function(e){error_message<<-conditionMessage(e);NULL}),warning=function(w){warnings<<-c(warnings,conditionMessage(w));invokeRestart('muffleWarning')})
 list(value=value,warnings=warnings,error_message=error_message)
}
