This update fixes the R-devel failures reported by CRAN after r90932.
The internal cut2() helper now uses integer factor codes when grouping
moderators into terciles. In johnson_neyman(), the FDR adjustment now
uses the supplied covariance matrix when one is provided.

## R CMD check results
R CMD check --as-cran passed with 0 errors, 0 warnings and 0 notes on
macOS (arm64) with both R-devel (r91124) and R 4.6.2 Patched.
R CMD check --no-manual also passed on R 4.5.1.

## Reverse dependencies
bruceR 2026.1 and panelr 1.1.0 passed R CMD check --no-manual with both
interactions 1.3.0 and 1.3.1.
