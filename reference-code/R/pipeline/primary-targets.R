# +---------------------------------------------------------------------------+
# | REFERENCE CODE -- ARCHIVAL. NOTHING IN THIS PACKAGE SOURCES THIS FILE.     |
# |                                                                           |
# | This is the pipeline that produced data-frozen/, preserved as it ran. It   |
# | is here to be READ, not executed: it expects the research tree, a twelve-  |
# | worker fleet, and inputs this package does not ship. The exhibit layer     |
# | rebuilds every number from the frozen snapshot instead.                    |
# |                                                                           |
# | Only this banner was added. Every code line below is byte-identical to     |
# | the archival original; reference-code/README.md records the digests.       |
# +---------------------------------------------------------------------------+

if (requireNamespace("targets", quietly = TRUE)) {
  primary_pipeline_targets <- list(
    targets::tar_target(
      primary_protocol_paths,
      primary_pipeline_paths(".")
    ),
    targets::tar_target(
      primary_artifact_contract,
      validate_primary_artifact_contract(primary_protocol_paths)
    )
  )
  inherited_pipeline <- if (exists(
    "paper_a_pipeline", envir = .GlobalEnv, inherits = FALSE
  )) {
    get("paper_a_pipeline", envir = .GlobalEnv, inherits = FALSE)
  } else {
    list()
  }
  assign(
    "paper_a_pipeline",
    c(inherited_pipeline, primary_pipeline_targets),
    envir = .GlobalEnv
  )
}
