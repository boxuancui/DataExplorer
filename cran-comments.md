## Notes
No notes.

## Test environments
GitHub Actions:

* macos-latest (release)
* windows-latest (release)
* ubuntu-latest (devel)
* ubuntu-latest (release)
* ubuntu-latest (oldrel-1)
* ubuntu-latest (oldrel-2)
* ubuntu-latest (oldrel-3)
* ubuntu-latest (oldrel-4)

## R CMD check results

0 errors ✔ | 0 warnings ✔ | 0 notes ✔

## revdepcheck results

We checked 3 reverse dependencies, comparing R CMD check results across CRAN and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 1 package

glioblastomaEHRsData could not be installed on the local check machine, with either the CRAN or the new version of DataExplorer, because its dependency tcltk needs an X11 library that machine does not have. It uses `plot_histogram()`, `plot_bar()` and `plot_boxplot()`. We ran those calls on every variable and every pair of variables in its three datasets (257 calls) with both versions of DataExplorer, and the plot data were identical.
