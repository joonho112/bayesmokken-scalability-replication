#!/usr/bin/env Rscript
# Step 5.5: finite schedule/hash lock only. No sampler, seed setter, or cloud call.
# Execute explicitly with --build after the design/factory/analysis inputs stabilize.
v4_protocol_schema <- 'paperA-v4-internal-protocol-lock-1'
v4_protocol_revision <- 'PAPERA-V4-REVISION-20261006-v1'
v4_protocol_prefix <- 'codebase/research/v4/revision-study'
v4_protocol_assert <- function(value,message) {
  if(!isTRUE(value))stop(message,call.=FALSE)
  invisible(TRUE)
}
v4_protocol_csv <- function(path) utils::read.csv(path,colClasses='character',
  check.names=FALSE,stringsAsFactors=FALSE,na.strings=NULL)
v4_protocol_write_csv <- function(value,path) {
  for(name in names(value))if(is.numeric(value[[name]]))
    value[[name]]<-ifelse(is.na(value[[name]]),'',sprintf('%.17g',value[[name]]))
  v4_runner_atomic(path,function(p)utils::write.table(value,p,sep=',',row.names=FALSE,
    col.names=TRUE,quote=TRUE,na='',qmethod='double'))
}
v4_protocol_seed_snapshot <- function() {
  present<-exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
  list(present=present,value=if(present)get('.Random.seed',envir=.GlobalEnv,inherits=FALSE)else NULL,
    kind=RNGkind())
}
v4_protocol_same_rng <- function(before) {
  after<-v4_protocol_seed_snapshot()
  identical(before,after)
}
v4_protocol_python_code <- function() c(
  'import csv, hashlib, importlib.util, json, sys',
  'from pathlib import Path',
  'sys.dont_write_bytecode = True',
  'root, study = map(Path, sys.argv[1:3])',
  'spec = importlib.util.spec_from_file_location("v4_checker", study / "run/check-manifest.py")',
  'checker = importlib.util.module_from_spec(spec); spec.loader.exec_module(checker)',
  'sha = checker.sha',
  'names = ["A", "B", "C", "D", "E", "pilot-main", "pilot-draw", "pilot-empirical"]',
  'expected_jobs = dict(zip(names,[108000,40000,48000,2000,1,24,12,1]))',
  'expected_rows = dict(zip(names,[864000,320000,384000,28800,20,192,432,20]))',
  'expected_starts = dict(zip(names,[1000000,2000000,3000000,4000000,5000000,10000000,11000000,12000000]))',
  'expected_seeds = dict(zip(names,[324000,120000,144000,6800,1,72,84,1]))',
  'summaries, ranges, hashes = {}, [], set()',
  'payload = list(csv.DictReader((study / "protocol/payload-manifest.csv").open()))',
  'assert len(payload) == len({r["path"] for r in payload}), "duplicate payload path"',
  'payload_map = {r["path"]: r["sha256"] for r in payload}',
  'for row in payload:',
  '    assert sha(root / row["path"]) == row["sha256"], "payload table byte mismatch"',
  '    assert not any(x in row["path"].lower() for x in ["sf03", "credential", "token", "secret"]), "sealed/private payload path"',
  'for name in names:',
  '    path = study / "protocol/manifests" / (name + ".json")',
  '    inspected = checker.check(path, root)',
  '    m = json.loads(path.read_text())',
  '    assert m["schema_version"] == checker.EXTENSION_SCHEMA and m["mode"] == "GCP"',
  '    assert len(m["jobs"]) == expected_jobs[name] and len(m["seeds"]) == expected_seeds[name]',
  '    assert m["seed_start"] == expected_starts[name]',
  '    assert {r["path"]: r["sha256"] for r in m["input_files"]} == payload_map',
  '    assert m["excluded_ranges"] == [{"lower":2000000000,"upper":2147483647}]',
  '    ids = {d["condition_id"] for d in m["conditions"]}',
  '    assert len(ids) == len(m["conditions"]) and {j["condition_id"] for j in m["jobs"]} == ids',
  '    row_count = 0',
  '    for job in m["jobs"]:',
  '        keys = []',
  '        for method in checker.array(m["method_ids"]):',
  '            if method in checker.METHODS[4:6]:',
  '                keys.append((job["job_id"],method,0,0))',
  '            else:',
  '                keys.extend((job["job_id"],method,b,inner) for inner in range(1,job.get("inner_replicates",1)+1) for b in checker.array(m["B_grid"]))',
  '        assert len(keys) == len(set(keys)), "duplicate planned endpoint key"',
  '        row_count += len(keys)',
  '        if name == "D":',
  '            assert job["inner_replicates"] == (3 if job["replicate_id"] <= 50 else 1)',
  '        if name == "pilot-draw": assert job["inner_replicates"] == 3',
  '    assert row_count == expected_rows[name], "planned endpoint row count mismatch"',
  '    lower, upper = min(r["seed"] for r in m["seeds"]), max(r["seed"] for r in m["seeds"])',
  '    assert upper < 2000000000 and not lower <= 2026072611 <= upper',
  '    ranges.append((lower,upper,name))',
  '    h = sha(path); assert h not in hashes; hashes.add(h)',
  '    summaries[name] = {"status":"PASS","manifest_hash":h,"outer_jobs":len(m["jobs"]),"domain_seeds":len(m["seeds"]),"planned_endpoint_rows":row_count,"seed_lower":lower,"seed_upper":upper,"scientific_analysis":not name.startswith("pilot-")}',
  '    del m, inspected',
  'ranges.sort()',
  'assert all(a[1] < b[0] for a,b in zip(ranges,ranges[1:])), "cross-manifest seed overlap"',
  'assert sum(summaries[n]["outer_jobs"] for n in names[:5]) == 198001',
  'register = list(csv.DictReader((study / "protocol/condition-register.csv").open()))',
  'assert len(register)==59 and len({r["condition_id"] for r in register})==59',
  'assert sum(int(r["replications"]) for r in register)==198001',
  'finite = list(csv.DictReader((study / "protocol/finite-draw-design.csv").open()))',
  'assert len(finite)==4 and len({r["source_condition_id"] for r in finite})==4',
  'assert all(int(r["replications"])==500 and int(r["extra_inner_outer_count"])==50 for r in finite)',
  'print(json.dumps({"status":"PASS","inspection":"INDEPENDENT_PYTHON_FULL_FINITE_SEED_MAP_ENDPOINT_KEY_AND_BYTE_HASH_CHECKS_NO_OUTCOMES","manifests":summaries,"scientific_outer_jobs":198001,"pilot_outer_jobs":37,"payload_files":len(payload),"condition_register_rows":59,"cross_manifest_seed_ranges_disjoint":True},separators=(",",":")))'
)

v4_build_protocol <- function(paper_root,study_root) {
  before<-v4_protocol_seed_snapshot()
  paper_root<-normalizePath(paper_root,mustWork=TRUE)
  study_root<-normalizePath(study_root,mustWork=TRUE)
  v4_protocol_assert(identical(study_root,file.path(paper_root,v4_protocol_prefix)),
    'Study root must be the project-relative revision-study tree')
  for(package in c('digest','jsonlite'))v4_protocol_assert(requireNamespace(package,quietly=TRUE),
    paste('Required deterministic dependency unavailable:',package))
  runtime_files<-c('method-interface.R','mokken-wald.R','npb-bca.R','legacy-adapters.R','runner.R','sample-factory.R')
  for(module in runtime_files)source(file.path(study_root,'R',module),local=.GlobalEnv)
  v4_protocol_assert(v4_protocol_same_rng(before),'Sourcing runtime modules changed RNG state')
  protocol<-file.path(study_root,'protocol');manifests_dir<-file.path(protocol,'manifests')
  lock_path<-file.path(protocol,'lock.json')
  targets<-c(file.path(protocol,c('condition-register.csv','finite-draw-design.csv','payload-manifest.csv','lock.json','lock.json.sha256')),
    file.path(study_root,'tests/protocol-lock-validation.json'))
  manifest_names<-c('A','B','C','D','E','pilot-main','pilot-draw','pilot-empirical')
  targets<-c(targets,as.vector(outer(file.path(manifests_dir,paste0(manifest_names,'.json')),c('','.sha256'),paste0)))
  v4_protocol_assert(!any(file.exists(targets)) &&
    (!dir.exists(manifests_dir)||length(list.files(manifests_dir,all.files=TRUE,no..=TRUE))==0L),
    'Refusing to overwrite protocol artifacts or an existing sealed lock')
  writer_lock<-file.path(protocol,'.phase5-protocol-builder-writer-lock')
  v4_protocol_assert(dir.create(writer_lock,showWarnings=FALSE),'Protocol builder already has a writer lock; never steal it automatically')
  on.exit(unlink(writer_lock,recursive=TRUE),add=TRUE)
  writeLines(c(paste0('pid=',Sys.getpid()),paste0('revision=',v4_protocol_revision)),file.path(writer_lock,'owner.txt'))
  inputs_needed<-c('core-design.csv','core-specs.rds','matched-design.csv','matched-specs.rds',
    'sensitivity-design.csv','sensitivity-specs.rds','analysis-plan.yaml','method-contract.yaml','empirical-job.yaml','empirical-input.json')
  v4_protocol_assert(all(file.exists(file.path(protocol,inputs_needed))),
    'All final design, analysis, and empirical input files must exist before lock construction')
  v4_protocol_assert(any(grepl('FROZEN_INTERNAL_REVISION_PLAN_PENDING_PROTOCOL_HASH',
    readLines(file.path(protocol,'analysis-plan.yaml'),warn=FALSE),fixed=TRUE)),
    'Analysis plan must be internally frozen before building the hash lock')
  initial_input_paths<-c(file.path(protocol,inputs_needed),file.path(study_root,'R',runtime_files),
    file.path(study_root,'run/build-protocol.R'),file.path(study_root,'run/run-shard.R'),
    file.path(study_root,'cloud/gcp-stochastic-smoke.R'),file.path(study_root,'cloud/stochastic-smoke-readme.md'))
  initial_input_hashes<-unname(vapply(initial_input_paths,v4_runner_file_hash,character(1)))
  initial_inputs_stable<-function()identical(initial_input_hashes,
    unname(vapply(initial_input_paths,v4_runner_file_hash,character(1))))
  checks<-list();check<-function(name,value) {
    checks[[name]]<<-isTRUE(value);v4_protocol_assert(value,paste('Protocol check failed:',name))
  }
  relative<-function(path) {
    path<-normalizePath(path,mustWork=TRUE)
    v4_protocol_assert(startsWith(path,paste0(paper_root,'/')),'Input escapes project payload root')
    substring(path,nchar(paper_root)+2L)
  }
  field<-function(row,name,default='')if(name %in% names(row) && !is.na(row[[name]]) && nzchar(row[[name]]))row[[name]]else default
  catalogs<-list(A=v4_protocol_csv(file.path(protocol,'core-design.csv')),
    B=v4_protocol_csv(file.path(protocol,'matched-design.csv')),
    C=v4_protocol_csv(file.path(protocol,'sensitivity-design.csv')))
  spec_files<-c(A='core-specs.rds',B='matched-specs.rds',C='sensitivity-specs.rds')
  conventions<-c(A='SHA256_OF_R_SERIALIZE_VERSION3_UNCOMPRESSED_BYTES',
    B='SHA256_OF_CANONICAL_JSON_V1',C='SHA256_OF_CANONICAL_JSON_V1')
  expected_cells<-c(A=32L,B=10L,C=12L)
  expected_outers<-c(A=108000L,B=40000L,C=48000L,D=2000L,E=1L,
    'pilot-main'=24L,'pilot-draw'=12L,'pilot-empirical'=1L)
  expected_rows<-c(A=864000L,B=320000L,C=384000L,D=28800L,E=20L,
    'pilot-main'=192L,'pilot-draw'=432L,'pilot-empirical'=20L)
  expected_seed_counts<-c(A=324000L,B=120000L,C=144000L,D=6800L,E=1L,
    'pilot-main'=72L,'pilot-draw'=84L,'pilot-empirical'=1L)
  descriptor_groups<-list();register_rows<-list()
  for(module in c('A','B','C')) {
    catalog<-catalogs[[module]]
    check(paste0(module,'_exact_condition_count'),nrow(catalog)==expected_cells[[module]])
    check(paste0(module,'_unique_condition_ids'),!anyDuplicated(catalog$condition_id))
    path<-file.path(protocol,spec_files[[module]]);file_hash<-v4_runner_file_hash(path)
    bundle<-readRDS(path);specs<-if(module=='A')bundle else bundle$specs
    check(paste0(module,'_named_spec_registry'),is.list(specs) && !is.null(names(specs)) && !anyDuplicated(names(specs)))
    descriptors<-lapply(seq_len(nrow(catalog)),function(i) {
      row<-as.list(catalog[i,,drop=FALSE]);spec_key<-field(row,'sample_spec_id',row$condition_id)
      v4_protocol_assert(spec_key %in% names(specs),'Design points to an absent fixed specification')
      spec<-specs[[spec_key]];actual_hash<-v4_factory_spec_hash(spec,conventions[[module]])
      v4_protocol_assert(identical(actual_hash,row$sample_spec_hash),'Design/spec content hash mismatch')
      truth<-spec$truth$H
      v4_protocol_assert(is.numeric(truth) && length(truth)==1L && is.finite(truth),'Normative spec truth H is undefined')
      d<-list(condition_id=row$condition_id,module=module,source_condition_id=row$condition_id,
        family_id=row$family_id,evaluation_domain=if(module=='A')row$evaluation_domain else
          if(module=='B')'MATCHED_N_J' else if(field(row,'exact_population_tie')=='TRUE')'EXACT_TIE' else 'POSITIVE_STANDARDIZED_GAP',
        n=as.integer(row$n),J=as.integer(row$J),truth_H=truth,
        target_H=as.numeric(field(row,'target_H',field(row,'target_h'))),replications=as.integer(row$replications),
        B_grid='2000',spec_file=relative(path),spec_key=spec_key,spec_file_sha256=file_hash,
        sample_spec_id=spec_key,sample_spec_hash=actual_hash,spec_hash_convention=conventions[[module]],
        original_cell_id=field(row,'original_cell_id'),original_stratum_id=field(row,'original_stratum_id'),
        original_stress_reason=field(row,'stress_reason'),local_strength=field(row,'local_strength'),
        local_pair_numerator_share=field(row,'local_pair_numerator_share'),
        positive_effective_residual_pair_covariance=field(row,'positive_effective_residual_pair_covariance'),
        target_standardized_gap=field(row,'target_standardized_gap'),
        exact_population_tie=field(row,'exact_population_tie'),profile=field(row,'profile'),
        evidence_label='NEW_REVISION_STAGE_INTERNAL_PRE_OUTCOME_LOCK')
      v4_factory_select_spec(d,paper_root) # fixed bytes/domain validation; no factory sampler
      d
    })
    names(descriptors)<-vapply(descriptors,`[[`,character(1),'condition_id')
    descriptor_groups[[module]]<-descriptors;register_rows<-c(register_rows,descriptors)
    check(paste0(module,'_scheduled_outer_count'),sum(vapply(descriptors,`[[`,integer(1),'replications'))==expected_outers[[module]])
    check(paste0(module,'_B2000_and_no_exclusion'),all(catalog$B_draws=='2000') &&
      (!'excluded' %in% names(catalog)||all(catalog$excluded=='FALSE')))
  }
  check('A_preserved_regular_stress_allocation',sum(catalogs$A$evaluation_domain=='PRIMARY_REGULAR')==22L &&
    sum(catalogs$A$evaluation_domain=='STRESS_DIAGNOSTIC')==10L &&
    all(catalogs$A$replications==ifelse(catalogs$A$evaluation_domain=='PRIMARY_REGULAR','4000','2000')))
  check('B_C_every_cell4000',all(catalogs$B$replications=='4000')&&all(catalogs$C$replications=='4000'))
  source_ids<-c('V4-CORE__DGP-LMCI-v1-SF04__N0060__J03__H1500','V4B-LMCI-N0200-J20-H3000',
    'V4C-LMCI-N0100-J10-H3000-G0000','V4-CORE__DGP-CLDM-v1-SF04__N0120__J03__H3200')
  d_ids<-c('V4D-CORE-LMCI-N0060-J03-H1500','V4D-MATCHED-LMCI-N0200-J20-H3000',
    'V4D-TIE-LMCI-N0100-J10-H3000-G0000','V4D-CORE-CLDM-N0120-J03-H3200')
  all_design_descriptors<-unlist(descriptor_groups,recursive=FALSE,use.names=FALSE)
  lookup<-setNames(all_design_descriptors,vapply(all_design_descriptors,`[[`,character(1),'condition_id'))
  descriptor_groups$D<-lapply(seq_along(source_ids),function(i) {
    v4_protocol_assert(source_ids[i] %in% names(lookup),'Fixed D representative is absent')
    d<-lookup[[source_ids[i]]];d$condition_id<-d_ids[i];d$module<-'D';d$source_condition_id<-source_ids[i]
    d$replications<-500L;d$B_grid<-'2000|10000|50000';d
  })
  names(descriptor_groups$D)<-d_ids
  check('D_combined_CLDM_actual_pair_LD_zero',descriptor_groups$D[[4]]$local_pair_numerator_share=='0' &&
    descriptor_groups$D[[4]]$positive_effective_residual_pair_covariance=='FALSE')
  check('D_exact_tie_preserved',descriptor_groups$D[[3]]$exact_population_tie=='TRUE')
  empirical<-jsonlite::fromJSON(file.path(protocol,'empirical-input.json'),simplifyVector=FALSE)
  check('empirical_input_prevalidated',identical(empirical$status,'PASS')&&empirical$response_matrix$n==337L&&
    empirical$response_matrix$J==11L&&empirical$BB_vector$draws==50000L&&empirical$historical_BB_source$seed==2026072611L)
  reused_source<-list(source_id='SRS-STORED-BB50000',response_matrix=empirical$response_matrix[c('path','sha256')],
    bb_draws=empirical$BB_vector[c('path','sha256')],expected_n=337L,expected_J=11L,total_draws=50000L,
    original_scalar_seed=2026072611L,original_seed_key='HISTORICAL-SRS-BB2026072611',
    original_rng_kind=unlist(empirical$historical_BB_source$RNG_kind,use.names=FALSE),
    source_run_id='HISTORICAL-SRS-MAIN',historical_generation_runtime_seconds=NA_real_,
    original_seed_key_recorded=FALSE,original_source_run_id_recorded=FALSE,
    provenance_label_interpretation='DESCRIPTIVE_LABEL_FROM_LOCKED_ARTIFACT_AND_SEED_NOT_AN_ORIGINAL_RECORDED_JOB_ID',
    original_draw_artifact=empirical$historical_BB_source[c('path','sha256')])
  for(input in c('response_matrix','bb_draws'))check(paste0('empirical_',input,'_stored_bytes_match'),
    identical(v4_runner_file_hash(file.path(paper_root,reused_source[[input]]$path)),reused_source[[input]]$sha256))
  template<-descriptor_groups$D[[1]]
  e<-lapply(template,function(value)if(is.integer(value))NA_integer_ else if(is.numeric(value))NA_real_ else '')
  e$condition_id<-'V4-SRS337-J11';e$module<-'E';e$source_condition_id<-'V4-SRS337-J11'
  e$family_id<-'EMPIRICAL_FIXED_SRS';e$evaluation_domain<-'EMPIRICAL_TRUTH_UNKNOWN'
  e$n<-337L;e$J<-11L;e$replications<-1L;e$B_grid<-'2000|10000|50000'
  e$sample_spec_id<-reused_source$source_id;e$sample_spec_hash<-reused_source$response_matrix$sha256
  e$spec_hash_convention<-'SHA256_OF_LOCKED_STORED_RESPONSE_MATRIX_RDS_BYTES'
  e$evidence_label<-'DESCRIPTIVE_FIXED_NONPROBABILITY_COMPLETE_CASE_SAMPLE'
  descriptor_groups$E<-list(e);names(descriptor_groups$E)<-e$condition_id
  register_rows<-c(register_rows,descriptor_groups$D,descriptor_groups$E)
  register<-do.call(rbind,lapply(register_rows,function(d)as.data.frame(d,stringsAsFactors=FALSE)))
  rownames(register)<-NULL
  check('condition_register59_unique198001_outers',nrow(register)==59L&&!anyDuplicated(register$condition_id)&&
    sum(register$replications)==198001L)
  finite<-register[register$module=='D',,drop=FALSE]
  finite$extra_inner_outer_count<-50L;finite$inner_count_first50<-3L;finite$inner_count_remaining<-1L
  finite$methods<-'FOUR_PRIMARY_RESAMPLING_METHODS';finite$main_coverage_inner_id<-1L
  finite$representative_selection<-'FIXED_BEFORE_NEW_OUTCOMES_NO_FAVORABLE_SUBSET'
  check('input_bytes_stable_during_registry_construction',initial_inputs_stable())
  v4_protocol_write_csv(register,file.path(protocol,'condition-register.csv'))
  v4_protocol_write_csv(finite,file.path(protocol,'finite-draw-design.csv'))
  study_paths<-c(paste0('R/',runtime_files),'run/run-shard.R','run/check-manifest.py','cloud/gcp-stochastic-smoke.R',
    'cloud/stochastic-smoke-readme.md',
    'protocol/method-contract.yaml','protocol/analysis-plan.yaml','protocol/core-comparison.yaml',
    'protocol/core-design.csv','protocol/core-specs.rds','protocol/matched-design.csv','protocol/matched-specs.rds',
    'protocol/sensitivity-design.csv','protocol/sensitivity-specs.rds','protocol/condition-register.csv',
    'protocol/finite-draw-design.csv','protocol/empirical-job.yaml','protocol/empirical-input.json',
    'tests/test-comparators.R','tests/fixtures/binary-fixtures.R','tests/legacy-parity.json',
    'tests/mokken-parity.json','tests/npb-bca-parity.json')
  legacy<-v4_legacy_source_map(paper_root)
  original_dgp<-as.character(v4_factory_sources$path)
  payload_paths<-sort(unique(c(file.path(v4_protocol_prefix,study_paths),original_dgp,
    unlist(legacy$relative_paths,use.names=FALSE),reused_source$response_matrix$path,reused_source$bb_draws$path)),method='radix')
  check('payload_minimal_no_sealed_or_secret_paths',all(!grepl('sf03|credential|token|secret',payload_paths,ignore.case=TRUE))&&
    all(!grepl('(^/|(^|/)\\.\\.(/|$))',payload_paths)))
  check('payload_no_circular_hash_inputs',
    !any(grepl('/protocol/(payload-manifest\\.csv|lock\\.json|manifests/)',payload_paths)))
  payload<-data.frame(path=payload_paths,sha256=vapply(file.path(paper_root,payload_paths),v4_runner_file_hash,character(1)),
    stringsAsFactors=FALSE)
  for(i in seq_len(nrow(v4_factory_sources)))check(paste0('original_DGP_source_hash_',i),
    identical(payload$sha256[match(v4_factory_sources$path[i],payload$path)],v4_factory_sources$sha256[i]))
  for(key in names(legacy$sha256))check(paste0('legacy_public_source_hash_',key),
    identical(payload$sha256[match(legacy$relative_paths[[key]],payload$path)],legacy$sha256[[key]]))
  v4_protocol_write_csv(payload,file.path(protocol,'payload-manifest.csv'))
  payload_table_hash<-v4_runner_file_hash(file.path(protocol,'payload-manifest.csv'))
  provenance_paths<-file.path(v4_protocol_prefix,c('run/build-protocol.R','protocol/analysis-review.md',
    'protocol/matched-design-notes.md','protocol/sensitivity-design-notes.md','tests/core-design-validation.json',
    'tests/matched-design-validation.json','tests/sensitivity-design-validation.json','tests/sample-factory-validation.json'))
  provenance<-data.frame(path=provenance_paths,sha256=vapply(file.path(paper_root,provenance_paths),v4_runner_file_hash,character(1)),
    stringsAsFactors=FALSE)
  stable<-function()initial_inputs_stable() &&
    identical(payload$sha256,unname(vapply(file.path(paper_root,payload$path),v4_runner_file_hash,character(1)))) &&
    identical(provenance$sha256,unname(vapply(file.path(paper_root,provenance$path),v4_runner_file_hash,character(1)))) &&
    identical(payload_table_hash,v4_runner_file_hash(file.path(protocol,'payload-manifest.csv')))
  make_jobs<-function(descriptors,replications=NULL,all_three_inner=FALSE,reuse=FALSE) {
    jobs<-do.call(rbind,lapply(descriptors,function(d) {
      R<-if(is.null(replications))d$replications else replications
      rows<-data.frame(condition_id=rep(d$condition_id,R),replicate_id=seq_len(R),
        inner_replicates=if(all_three_inner)rep(3L,R)else if(d$module=='D')ifelse(seq_len(R)<=50L,3L,1L)else rep(1L,R),
        stringsAsFactors=FALSE)
      if(reuse)rows$source_id<-reused_source$source_id
      rows
    }));rownames(jobs)<-NULL;jobs
  }
  groups<-split(catalogs$A$condition_id,paste(catalogs$A$family_id,catalogs$A$evaluation_domain,sep='|'))
  pilot_ids<-vapply(groups,function(ids)sort(ids,method='radix')[1L],character(1))
  check('pilot_main_eight_fixed_groups',length(pilot_ids)==8L)
  check('pilot_main_includes_required_LMCI_N60_J3_regular',source_ids[1L] %in% pilot_ids)
  pilot_main<-descriptor_groups$A[pilot_ids]
  starts<-c(A=1000000L,B=2000000L,C=3000000L,D=4000000L,E=5000000L,
    'pilot-main'=10000000L,'pilot-draw'=11000000L,'pilot-empirical'=12000000L)
  exclusions<-list(list(lower=2000000000L,upper=2147483647L))
  receipt_manifests<-list();dir.create(manifests_dir,showWarnings=FALSE)
  for(name in manifest_names) {
    cat('Building finite manifest:',name,'\n');flush.console()
    is_pilot<-startsWith(name,'pilot-');module<-if(is_pilot)switch(name,'pilot-main'='A','pilot-draw'='D','pilot-empirical'='E')else name
    descriptors<-if(name=='pilot-main')pilot_main else descriptor_groups[[module]]
    jobs<-make_jobs(descriptors,if(is_pilot)if(module=='E')1L else 3L else NULL,
      all_three_inner=identical(name,'pilot-draw'),reuse=module=='E')
    namespace<-paste0('PAPERA-V4-',if(is_pilot)toupper(gsub('-','-',name,fixed=TRUE))else module,'-20261006')
    B_grid<-if(module %in% c('D','E'))c(2000L,10000L,50000L)else 2000L
    methods<-if(module=='D')v4_method_ids[1:4]else v4_method_ids
    check(paste0(name,'_scheduled_outer_count'),nrow(jobs)==expected_outers[[name]])
    v4_protocol_assert(stable(),'Frozen source bytes changed while the builder was preparing manifests')
    manifest<-v4_new_manifest(jobs,namespace,starts[[name]],v4_protocol_revision,
      phase=if(is_pilot)'pilot'else if(module=='E')'empirical'else 'production',B_grid=B_grid,
      input_files=payload,method_ids=methods,conditions=unname(descriptors),excluded_ranges=exclusions,
      mode='GCP',extension=TRUE,reuse_sources=if(module=='E')list(reused_source)else list())
    check(paste0(name,'_domain_seed_count'),nrow(manifest$seeds)==expected_seed_counts[[name]])
    analytic_count<-sum(manifest$method_ids %in% v4_method_ids[5:6])
    nonanalytic_count<-length(manifest$method_ids)-analytic_count
    planned_rows<-nrow(manifest$jobs)*analytic_count+sum(manifest$jobs$inner_replicates)*length(B_grid)*nonanalytic_count
    check(paste0(name,'_planned_endpoint_count'),planned_rows==expected_rows[[name]])
    check(paste0(name,'_unique_outer_and_domain_keys'),!anyDuplicated(manifest$jobs$job_id)&&
      !anyDuplicated(manifest$seeds$seed_key)&&!anyDuplicated(manifest$seeds$seed))
    path<-file.path(manifests_dir,paste0(name,'.json'))
    manifest<-v4_write_manifest(manifest,path) # immutable writer, loader, canonical index
    exemplar_rows<-unique(c(1L,nrow(manifest$jobs),match(c(1L,50L,51L),manifest$jobs$replicate_id)))
    exemplar_rows<-exemplar_rows[is.finite(exemplar_rows)]
    check(paste0(name,'_planned_endpoint_keys_unique'),all(vapply(exemplar_rows,function(i) {
      keys<-v4_expected_endpoint_keys(manifest,manifest$jobs$job_id[i]);!anyDuplicated(keys)
    },logical(1))))
    check(paste0(name,'_loaded_manifest_index_bound'),identical(v4_job_index(manifest,manifest$jobs$job_id[1L])$job_row,1L))
    receipt_manifests[[name]]<-list(path=relative(path),sha256=attr(manifest,'manifest_hash'),
      schema_version=manifest$schema_version,namespace=namespace,phase=manifest$phase,
      scientific_analysis=!is_pilot,condition_count=length(descriptors),outer_jobs=nrow(manifest$jobs),
      planned_endpoint_rows=planned_rows,domain_seed_count=nrow(manifest$seeds),
      seed_lower=min(manifest$seeds$seed),seed_upper=max(manifest$seeds$seed),
      B_grid=B_grid,method_ids=methods)
    rm(manifest,jobs);invisible(gc())
  }
  ranges<-do.call(rbind,lapply(receipt_manifests,function(m)data.frame(lower=m$seed_lower,upper=m$seed_upper)))
  ranges<-ranges[order(ranges$lower),,drop=FALSE]
  check('all_eight_manifest_seed_ranges_disjoint',all(head(ranges$upper,-1L)<tail(ranges$lower,-1L)))
  check('all_new_seeds_outside_historical_date_namespace',all(ranges$upper<2000000000L)&&
    all(!(ranges$lower<=2026072611L & ranges$upper>=2026072611L)))
  check('scientific_total198001_outer_jobs',sum(vapply(receipt_manifests[1:5],`[[`,integer(1),'outer_jobs'))==198001L)
  check('pilot_total37_excluded_outer_jobs',sum(vapply(receipt_manifests[6:8],`[[`,integer(1),'outer_jobs'))==37L &&
    all(!vapply(receipt_manifests[6:8],`[[`,logical(1),'scientific_analysis')))
  python_path<-file.path(study_root,'tests',paste0('.protocol-independent-check-',Sys.getpid(),'.py'))
  on.exit(if(file.exists(python_path))unlink(python_path),add=TRUE)
  writeLines(v4_protocol_python_code(),python_path,useBytes=TRUE)
  cat('Validating all finite schedules independently in Python\n');flush.console()
  python_output<-system2('python3',c(shQuote(python_path),shQuote(paper_root),shQuote(study_root)),stdout=TRUE,stderr=TRUE)
  check('independent_python_full_map_validation',is.null(attr(python_output,'status')))
  python_report<-jsonlite::fromJSON(paste(python_output,collapse='\n'),simplifyVector=FALSE)
  check('independent_python_PASS',identical(python_report$status,'PASS'))
  unlink(python_path)
  check('source_and_payload_table_hashes_stable',stable())
  check('RNG_state_and_kind_unchanged',v4_protocol_same_rng(before))
  check('factory_no_stochastic_delegations',v4_factory_cache_receipt()$stochastic_sampler_delegations==0L)
  lock<-list(schema_version=v4_protocol_schema,status='FROZEN_INTERNAL_REVISION_PROTOCOL_NO_NEW_OUTCOMES',
    protocol_revision=v4_protocol_revision,client_date='2026-10-06',
    internal_lock_timestamp_UTC=format(Sys.time(),'%Y-%m-%dT%H:%M:%SZ',tz='UTC'),
    external_preregistration=FALSE,existing_SF04_results_seen=TRUE,new_revision_outcomes_seen=FALSE,
    original_confirmatory_gate='IMMUTABLE_NOT_REPLACED_OR_RERUN_FOR_SELECTION',
    stochastic_generation_location='VERIFIED_GCP_ONLY_PHASE6_AND_LATER_NOT_EXECUTED_BY_THIS_BUILDER',
    endpoint_key_contract=c('manifest_hash','job_id','method_id','B_draws','inner_id'),
    scheduled_scientific_outer_jobs=198001L,scheduled_pilot_outer_jobs_excluded_from_analysis=37L,
    primary_methods=v4_method_ids[1:6],historical_diagnostics=v4_method_ids[7:8],
    gamma=0.25,nominal_level=0.95,excluded_seed_ranges=exclusions,
    historical_empirical_BB_seed=2026072611L,
    condition_register=list(path=relative(file.path(protocol,'condition-register.csv')),
      sha256=v4_runner_file_hash(file.path(protocol,'condition-register.csv')),rows=59L),
    finite_draw_design=list(path=relative(file.path(protocol,'finite-draw-design.csv')),
      sha256=v4_runner_file_hash(file.path(protocol,'finite-draw-design.csv')),representatives=4L,
      extra_inner_outer_count_per_cell=50L,extra_inner_count=3L,coverage_inner_id=1L),
    payload_manifest=list(path=relative(file.path(protocol,'payload-manifest.csv')),sha256=payload_table_hash,
      files=nrow(payload),hash_circularity='TABLE_LOCK_AND_RUN_MANIFESTS_EXCLUDED_FROM_RUNTIME_PAYLOAD_TABLE'),
    provenance_files=provenance,manifests=receipt_manifests,
    pilot_main_selection='FIRST_LEXICOGRAPHIC_FIXED_CORE_CONDITION_PER_FAMILY_BY_REGULAR_STRESS_GROUP_THREE_OUTERS',
    finite_draw_representative_source_ids=source_ids,
    source_integrity_at_lock='ALL_INPUT_BYTES_RECHECKED_AFTER_FULL_MAP_VALIDATION',
    RNG_state_unchanged=TRUE,local_stochastic_execution=FALSE,cloud_execution=FALSE)
  v4_protocol_assert(!file.exists(lock_path),'Refusing to overwrite existing sealed lock')
  v4_runner_atomic(lock_path,function(p)writeLines(v4_runner_json(lock),p,useBytes=TRUE))
  lock_hash<-v4_runner_file_hash(lock_path)
  v4_runner_atomic(paste0(lock_path,'.sha256'),function(p)writeLines(lock_hash,p))
  check('sealed_lock_hash_roundtrip',identical(trimws(readLines(paste0(lock_path,'.sha256'),warn=FALSE)),lock_hash))
  report<-list(schema_version='paperA-v4-protocol-lock-validation-1',step_id='5.5',status='PASS',
    scope='DETERMINISTIC_FINITE_MANIFEST_SEED_AND_HASH_LOCK_ONLY_NO_OUTCOMES_OR_SAMPLERS',
    protocol_revision=v4_protocol_revision,lock_sha256=lock_hash,R_version=as.character(getRversion()),
    checks=checks,check_count=length(checks),manifests=receipt_manifests,
    independent_python=python_report,source_provenance=provenance,
    factory_cache_receipt=v4_factory_cache_receipt(),RNG_state_unchanged=TRUE,
    local_stochastic_execution=FALSE,cloud_execution=FALSE,
    regeneration_command='Rscript codebase/research/v4/revision-study/run/build-protocol.R --build',
    overwrite_policy='REFUSE_EXISTING_LOCK_OR_GENERATED_PROTOCOL_ARTIFACTS')
  v4_runner_atomic(file.path(study_root,'tests/protocol-lock-validation.json'),function(p)
    jsonlite::write_json(report,p,auto_unbox=TRUE,pretty=TRUE,digits=17,na='null'))
  cat('PASS:',length(checks),'checks;',198001,'scientific outer jobs;',37,'excluded pilot outer jobs\n')
  invisible(report)
}

if(sys.nframe()==0L) {
  args<-commandArgs(trailingOnly=TRUE)
  if(!identical(args,'--build'))stop('Usage: Rscript run/build-protocol.R --build; no stochastic work is permitted')
  entry<-grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)
  study<-dirname(dirname(normalizePath(sub('^--file=','',entry[1L]),mustWork=TRUE)))
  paper<-study
  for(i in seq_len(4L))paper<-dirname(paper)
  v4_build_protocol(paper,study)
}
