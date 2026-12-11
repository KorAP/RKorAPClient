## RKorAPClient 1.6.0

This feature release follows the launch of DeReKo-KorAP-2026-III on
11 December 2026, which adds named-entity span annotations. It provides
retrieval of span annotations from multiple foundries, frequencies per text,
and interactive plots based on Apache ECharts as an alternative to Highcharts.
It also corrects collocation analysis, query error handling and caching.

The new plotting functions use the optional dependency echarts4r (>= 0.6.0),
including compatibility with its bundled ECharts 6.1. The existing plotting
functions work with highcharter 12.6.0, released on CRAN on 13 December 2026,
with its previous CRAN release 0.9.5, and with its development version. No
minimum version of highcharter is raised.

## Test environments and results

* Local Fedora 45, x86_64, R 4.6.2 (2026-10-29), 14 December 2026, with
  highcharter 12.6.0, echarts4r 0.6.0, shiny 1.16.0 and sf 1.1-4:
  `R CMD check --as-cran` reported 0 errors, 0 warnings and 0 notes.
* WinBuilder on Windows Server 2022, x86_64, 14 December 2026, reported
  `Status: OK` for the submitted source archive with both R-release and R-devel.
* Full source test suite on Fedora, including headless Chrome tests of both
  plotting backends, with highcharter 0.9.5 and 12.6.0: 2,517 assertions passed
  with each, no failures or warnings; five opt-in live-server tests skipped.
* Development highcharter 0.13.1.0 (GitHub commit
  b1ba6bac6d222d5a0f8ffa976dd9454335dc22d6), before these two changes to the
  plots: the test suite passed, and `R CMD check --as-cran` with incoming
  checks disabled reported 0 errors, 0 warnings and 0 notes.
* The currently published RKorAPClient 1.5.1 has OK results on all 13 CRAN
  check flavors as of 14 December 2026.
* All GitHub Actions workflows passed at `4194598`, which has the package code
  of this release. R-CMD-check passed on Windows and macOS (R-release) and
  Ubuntu (R-release, R-devel and R-oldrel-1)
  (<https://github.com/KorAP/RKorAPClient/actions/runs/49318220932>).
  The source-tests, coverage and documentation workflows also passed.
* The GitLab CI pipeline passed.

Tests run offline by default. Live-server, documentation-model and browser
checks require explicit opt-in and are not run during CRAN checks.
