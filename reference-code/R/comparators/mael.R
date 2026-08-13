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

mael_scale_audit <- function(data) {
  if (!requireNamespace("mokken", quietly = TRUE) ||
      !"MLcoefH" %in% getNamespaceExports("mokken")) {
    return(list(
      status = "UNSUPPORTED",
      reason = "PUBLIC_MLCOEFH_UNAVAILABLE"
    ))
  }
  list(
    status = "UNSUPPORTED",
    reason = "BLOCKED_TARGET_CROSSWALK",
    public_function = "mokken::MLcoefH",
    package_version = as.character(utils::packageVersion("mokken")),
    detail = paste(
      "Public implementation is available, but its HW/HB/BW output target",
      "has not been crosswalked to the fixed standard scale H(F) estimand.",
      "Pilot values are therefore reason-coded NA rather than approximated."
    )
  )
}
