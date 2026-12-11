## RKorAPClient 1.6.0

This feature release follows the launch of DeReKo-KorAP-2026-III on
11 December 2026, which adds named-entity span annotations. It provides
retrieval of span annotations from multiple foundries, frequencies per text,
and interactive plots based on Apache ECharts as an alternative to Highcharts.
It also corrects collocation analysis, query error handling and caching.

The new plotting functions use the optional dependency echarts4r (>= 0.6.0),
including compatibility with its bundled ECharts 6.1. The existing plotting
functions remain compatible with both the CRAN and development versions of
highcharter. No minimum version of highcharter is raised.

## Test environments and results

* Local Fedora 45, x86_64, R 4.6.2 (2026-10-29), 11 December 2026, with
  highcharter 0.9.5, echarts4r 0.6.0, shiny 1.16.0 and sf 1.1-4:
  `R CMD check --as-cran` reported 0 errors, 0 warnings and 0 notes.
* Full source test suite in the same environment, including headless Chrome
  tests of both plotting backends: 2,495 assertions passed, no failures or
  warnings; five opt-in live-server tests skipped. The new DeReKo named-entity
  example was additionally verified on the live server.
* Development highcharter 0.12.6.1 (GitHub commit
  eec8e8a3222c47cf4e0c7892be5832c4c1fab7b3), with the same updated dependencies:
  `R CMD check --as-cran` with incoming checks disabled passed with 0 errors,
  0 warnings and 0 notes. The targeted source and browser chart tests passed
  all 688 assertions.
* The currently published RKorAPClient 1.5.1 has OK results on all 13 CRAN
  check flavors as of 11 December 2026.
* GitHub Actions passed on `dbb628b`, before the final ECharts compatibility
  and documentation adjustments and the version bump: Windows and macOS
  (R-release), Ubuntu (R-release, R-devel and R-oldrel-1), and the
  source-tests, coverage and documentation workflows
  (<https://github.com/KorAP/RKorAPClient/actions/runs/48601923749>).
  The final changes have not yet run through GitHub Actions or the
  win-builder/macOS builder services.

Tests run offline by default. Live-server, documentation-model and browser
checks require explicit opt-in and are not run during CRAN checks.
