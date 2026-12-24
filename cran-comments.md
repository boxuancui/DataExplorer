## Reason for this update
This version fixes the test errors of version 0.10.0 on the CRAN check page (r-devel and r-patched on Linux). They started with jsonlite 2.1.0, released on 2026-12-22: it warns about formulas that plotly keeps in its charts, and our tests expect no warnings. The formulas are now left out of the charts.

## Test environments
GitHub Actions, on a counterpart of each CRAN check machine, with tests that use `skip_on_cran()` left out:

* Linux: R-devel (debian-clang, debian-gcc, fedora-clang, fedora-gcc; R-hub containers), R-patched, R-release
* macOS, arm64 and x86_64: R-release, R-oldrel
* Windows, German locale: R-devel, R-release, R-oldrel

GitHub Actions, with all tests:

* ubuntu-latest (devel, release, oldrel-1, oldrel-2, oldrel-3, oldrel-4)
* macos-latest (release)
* windows-latest (release)

## R CMD check results

0 errors ✔ | 0 warnings ✔ | 0 notes ✔

## revdepcheck results

We checked 3 reverse dependencies, comparing R CMD check results across CRAN and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 1 package

glioblastomaEHRsData could not be installed on the local check machine, with either the CRAN or the new version of DataExplorer, because its dependency tcltk needs an X11 library that machine does not have. It uses `plot_histogram()`, `plot_bar()` and `plot_boxplot()`. We ran those calls on every variable and every pair of variables in its three datasets (257 calls) with both versions of DataExplorer, and the plot data were identical.
