## Update

This is an update from 1.3.0 to 1.7.1. Versions 1.4.0 to 1.7.0 were released on GitHub only. The main changes are:

* Fewer dependencies: 'FactoMineR', 'Rfast', 'moments', 'colorspace', 'suncalc', 'dplyr' and 'tidyr' are no longer imported, and 'rgl' and 'geometry' are now in Suggests and checked for at run time.
* Sunrise, sunset and moon calculations are based on the SunCalc library by Vladimir Agafonkin, who is added to `Authors@R` as a contributor and copyright holder. Its BSD licence is kept in `R/sun_times.R`.
* Records with gaps, irregular sampling or clock changes can be analysed, and date-time formats are detected.
* Days can be split into shorter windows, and the days of new tags classified with a saved model.
* New functions describe the clusters (dives, dawn and dusk, the water column, temperature preference, the moon), check them (stability, a hidden Markov model, the days and tags needed) and compare individuals and groups.
* The results can be exported as a table, an HTML report, a methods paragraph and an R script.
* The app runs long steps in a background process ('callr', in Suggests).

No exported function of 1.3.0 has been removed, and none has lost an argument. All changes are in NEWS.md.

## Check time

The slowest tests, which run whole workflows, are skipped on CRAN with `skip_on_cran()`. They are run on every push to GitHub, on Windows, macOS and Linux.

## Test environments

* Local: Windows 11 x64, R 4.6.1 (`R CMD check --as-cran`)
* GitHub Actions: Windows and macOS (release), Ubuntu (devel, release and oldrel-1)
* win-builder: R-devel (2026-12-24 r91153 ucrt)

## R CMD check results

Local: 0 errors | 0 warnings | 1 note

* checking HTML version of manual: "Skipping checking math rendering: package 'V8' unavailable". This is from the local computer, not the package.

The check also passes without the suggested packages (`_R_CHECK_DEPENDS_ONLY_=true`).

win-builder (R-devel): 0 errors | 0 warnings | 0 notes

## Reverse dependencies

There are currently no reverse dependencies.
