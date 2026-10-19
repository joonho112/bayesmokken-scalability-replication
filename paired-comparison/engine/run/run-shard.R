#!/usr/bin/env Rscript
# GCP production/pilot entry point. No default scientific inputs or RNG locally.
args<-commandArgs(trailingOnly=TRUE)
if(length(args)!=6L)stop('Usage: Rscript run/run-shard.R MANIFEST OUTPUT_DIR SHARD_ID JOB_IDS.txt PAYLOAD_ROOT SAMPLE_FACTORY.R')
file_arg<-grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)
entry<-normalizePath(sub('^--file=','',file_arg[1L]),mustWork=TRUE)
study<-dirname(dirname(entry))
for(module in c('method-interface.R','mokken-wald.R','npb-bca.R','legacy-adapters.R','runner.R'))
  source(file.path(study,'R',module))
manifest<-v4_read_manifest(args[1L])
if(manifest$mode!='GCP')stop('The cloud entry point accepts only GCP manifests')
v4_verify_payload(manifest,args[5L])
root<-normalizePath(args[5L],mustWork=TRUE)
loaded_files<-c(entry,file.path(study,'R',c('method-interface.R','mokken-wald.R','npb-bca.R','legacy-adapters.R','runner.R')))
for(path in loaded_files) {
  absolute<-normalizePath(path,mustWork=TRUE)
  relative<-substring(absolute,nchar(root)+2L)
  if(!startsWith(absolute,paste0(root,'/')) || !relative %in% manifest$input_files$path)
    stop('Executing entry point and modules must belong to the checksummed payload')
}
factory_path<-normalizePath(args[6L],mustWork=TRUE)
root<-normalizePath(args[5L],mustWork=TRUE)
relative<-substring(factory_path,nchar(root)+2L)
if(!startsWith(factory_path,paste0(root,'/')) || !relative %in% manifest$input_files$path)
  stop('Sample factory must be part of the checksummed minimal payload')
# Verify metadata BEFORE sourcing a sample factory that may define DGP code.
runtime<-v4_verify_gcp()
factory<-new.env(parent=globalenv());sys.source(factory_path,envir=factory)
if(!exists('v4_sample_factory',envir=factory,inherits=FALSE) || !is.function(factory$v4_sample_factory))
  stop('Factory must define v4_sample_factory(job, conditions)')
if(exists('v4_factory_bind',envir=factory,inherits=FALSE))factory$v4_factory_bind(root,runtime)
job_ids<-readLines(args[4L],warn=FALSE)
state<-v4_run_shard(manifest,args[2L],args[3L],job_ids,
  function(job,manifest,seeds)v4_replication_worker(job,manifest,seeds,factory$v4_sample_factory,runtime,payload_root=root),
  runtime=runtime,retry_failed=identical(Sys.getenv('V4_RETRY_FAILED'),'1'))
cat(v4_runner_json(state),'\n')
if(length(state$failed))quit(status=2L)
