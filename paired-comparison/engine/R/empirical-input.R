# Deterministic preparation of locked empirical inputs; never samples or resamples.
# Run from Paper A root: Rscript codebase/research/v4/revision-study/R/empirical-input.R
study <- 'codebase/research/v4/revision-study'
source(file.path(study,'R/method-interface.R'))
stopifnot(requireNamespace('digest',quietly=TRUE),requireNamespace('jsonlite',quietly=TRUE))
seed_present <- exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
seed_before <- if(seed_present)get('.Random.seed',envir=.GlobalEnv) else NULL
lock <- read.csv('codebase/research/v3/empirical-ppsrs/artifacts/ppsrs-source-lock-v1.csv',stringsAsFactors=FALSE)
stopifnot(all(file.exists(lock$absolute_path)))
observed <- vapply(lock$absolute_path,function(p)digest::digest(file=p,algo='sha256'),character(1))
stopifnot(identical(unname(observed),lock$expected_sha256))
data_path <- lock$absolute_path[lock$artifact=='rds']
long <- readRDS(data_path)[,c('id','item','resp')]
long$id <- as.character(long$id);long$item <- as.character(long$item)
ids <- sort(unique(long$id));items<-paste0('SRS',1:11)
stopifnot(length(ids)==337L,nrow(long)==3707L,!anyDuplicated(long[c('id','item')]))
X <- matrix(NA_real_,length(ids),length(items),dimnames=list(NULL,items))
ri<-match(long$id,ids);ci<-match(long$item,items)
stopifnot(!anyNA(ri),!anyNA(ci))
X[cbind(ri,ci)]<-as.double(long$resp)
X<-v4_validate_X(X)
historical_path<-'codebase/research/v3/empirical-ppsrs/artifacts/ppsrs-bb-scale-h-draws-v1.rds'
stored<-readRDS(historical_path)
stopifnot(nrow(stored)==50000L,identical(stored$draw_id,seq_len(50000)),
          all(stored$seed==2026072611L),all(is.finite(stored$scale_H)))
bb<-as.numeric(stored$scale_H)
matrix_path<-file.path(study,'inventory/empirical-X.rds')
draw_path<-file.path(study,'inventory/empirical-BB-draws.rds')
saveRDS(X,matrix_path,version=3);saveRDS(bb,draw_path,version=3)
receipt<-list(schema_version='paperA-v4-empirical-input-1',status='PASS',
  input_source_lock='codebase/research/v3/empirical-ppsrs/artifacts/ppsrs-source-lock-v1.csv',
  source_hashes=as.list(setNames(observed,lock$artifact)),
  historical_BB_source=list(path=historical_path,sha256=digest::digest(file=historical_path,algo='sha256'),
    seed=2026072611L,RNG_kind=c("L'Ecuyer-CMRG",'Inversion','Rejection'),
    generator='RESPONDENT_EXP1_DRAW_MAJOR_NORMALIZATION',draws=50000L),
  response_matrix=list(path=matrix_path,sha256=digest::digest(file=matrix_path,algo='sha256'),
    n=nrow(X),J=ncol(X),item_ids=items,point_H=v4_h_state(X)$H,
    denominator_mass=v4_h_state(X)$B,row_order='SORTED_ORIGINAL_STRING_ID_IDENTICAL_TO_FROZEN_ANALYSIS',
    respondent_identifiers_in_payload=FALSE),
  BB_vector=list(path=draw_path,sha256=digest::digest(file=draw_path,algo='sha256'),
    draws=length(bb),defined_draws=sum(is.finite(bb)),transformation='EXACT_NUMERIC_scale_H_COLUMN_IN_DRAW_ID_ORDER'),
  scope='Fixed337 complete cases and all11 items; no selection or imputation; no known population truth',
  stochastic_computation=FALSE)
stopifnot(identical(seed_present,exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)),
          !seed_present||identical(seed_before,get('.Random.seed',envir=.GlobalEnv)))
jsonlite::write_json(receipt,file.path(study,'protocol/empirical-input.json'),auto_unbox=TRUE,pretty=TRUE,digits=16)
cat('PASS: fixed337x11 matrix; exact50000 storedBB draws; no RNG\n')
