Companion records for the v7 manuscript
======================================
Document set: v7 OSM condensation, 2026-10-20

These records accompany the article and its Online Supplement. They retain
the execution, software-maintenance, and provenance detail summarized in
Appendices E, G, and H of the shortened OSM.

execution-history.txt
    Internal method specification; SF03 consolidation attempts and sealed
    status; SF04 restart and infrastructure repairs; scope of validation.

software-history.txt
    Binary interface and tests; defined-draw rules; random generators;
    separate ordinal procedure; version sequence, errors, and regression
    checks; reconstruction instructions and archive status.

application-provenance.txt
    Source and license; complete-case analysis frame; original timestamps;
    fixed-item decisions; scope and sensitivity records.

source-excerpts/
    Exact, unabridged Appendix E, G, and H LaTeX sources saved before the
    condensation. These are documentary records, not inputs to the current
    OSM. The human-readable files above explain the retained detail.

manifest-sha256.json
    Byte counts and SHA-256 digests for this document set. These digests
    identify the supplied files; they are not evidence of external
    preregistration or of the time when the original study records were
    created.

The three readable records are cited by exact path in the OSM. Keep this
folder with the manuscript sources. Both submission source ZIPs contain
the folder; manuscript-scalability-v7-reproducibility-records.zip provides
the same documents separately.

The full numerical data exports and reconstruction scripts retain their
existing paths under data/ and tools/ in the working manuscript directory.
This small document set does not replace the simulation replication
archive. It records no new analysis; software-history.txt adds the release
check of bayesmokken 0.10.0 and the contents of the replication archive.
