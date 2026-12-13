## Submission

A patch release that fixes how `ck_spi()` and `ck_spei()` handle missing
data, following an outside review of the package as one of fifteen
SPI/SPEI implementations.

* A missing day was counted as zero in the monthly totals, so months with
  gaps were scored as drier than they were. A month's total is now `NA`
  unless every day has a value, and any window containing a missing month
  is `NA`.
* The accumulation window counted rows rather than calendar months, so a
  missing month joined the months either side of it. Windows now run over
  calendar months.

Results on a complete daily record are unchanged. Monthly input, which was
silently treated as one-day months, and duplicated dates now give an
error. Documentation of the SPI gamma estimator and the log-logistic fit is
corrected. Regression tests cover each change.

## R CMD check results

0 errors | 0 warnings | 1 note

Local check on macOS (aarch64-apple-darwin), R 4.5.2, with
`--as-cran --run-donttest` and remote incoming checks. The one NOTE is
"Skipping checking HTML validation: 'tidy' doesn't look like recent enough
HTML Tidy", which comes from the HTML Tidy installed on the check machine,
not from the package.

## Downstream dependencies

None.
