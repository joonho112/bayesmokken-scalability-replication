# Deterministic fixtures

`binary-fixtures.R` constructs explicit response matrices from fixed pattern counts and literal rows. It never calls an RNG, a DGP, or resampling. The seven fixtures are regular margins, equal margins with different columns, one additional constant item, zero denominator, only one varying item, a complementary-item negative H=-3 example, and perfectly aligned H=1 items.

The four fixed weight vectors per matrix include equal weights, increasing/decreasing positive weights, and one zero-weight row. They check direct pairwise H against the vectorized moment identity. Direct delete-one calculations check the optimized moment shortcut. Floating-point tolerance is 1e-12 for parity; denominator zero tolerance is separately 64 double eps.

The `synthetic_draws` vector is an evenly spaced deterministic sequence. It checks endpoint and BCa algebra. It is neither an actual bootstrap sample nor evidence of inferential validity at the fixture law. Stochastic smoke tests, DGP samples, bootstrap indices and BB weight draws are reserved for GCP.
