# RKorAPClient (development version)

- Added **experimental interactive plots based on Apache ECharts**, an open-source
  alternative for users who are not sure whether the Highcharts license covers their
  use: `ec_freq_by_year_ci()`, `ec_freq_bar_ci()`,
  `ec_dispersion()` and `ec_add_onclick_korap_search()`. They show the same values
  as their `hc_` counterparts, can switch all curves at once and support personal
  themes with `options(rkorap.echarts.theme = )`. A timeline and zoom buttons can be
  added with echarts4r functions. Like the Highcharts plots, they name the package
  in a corner, which `ec_credits(enabled = FALSE)` hides. They require echarts4r
  0.6.0 or later.

- Added the experimental **`textFrequencyQuery()`** to compute frequencies in every
  single text of virtual corpora, including texts without hits, and **`ec_boxplot()`**
  to plot such distributions, with groups, panels, localized tooltips and
  outliers linked to KorAP.
- `collocationAnalysis()` with `leftContextSize = 0` and `rightContextSize = 0`
  takes what the node query focuses on as collocates. With dependency queries such
  as `focus(1: dependency(spacy/d=oa: {1:[tt/p=NN]}, [tt/l=machen]))`, this finds
  collocates in a syntactic relation, whatever their distance and order, with
  exact frequencies. A `reference` query for the population of
  the collocates, e.g. the objects of all verbs, gives association within the
  relation instead of relative to the whole corpus.
- `mergeDuplicateCollocates()` no longer doubles the expected frequency `E`, and
  thus the scores based on it, when merging, e.g., a left and a right
  collocation analysis. Each analysis now adds its own `w * O1` to `E`, instead of
  the sum of all window sizes being multiplied by the sum of all node frequencies.
- Queries that KorAP rejects without an HTTP error status, e.g. a `dependency()`
  without a relation label, now report the server's error and count as failed,
  instead of making `frequencyQuery()` stop with an unrelated error. Such
  responses are no longer cached.
- `fetchAnnotations()` also fetches span annotations, such as named entities
  (`corenlp/ne`) or direct speech (`qm/speech`), and accepts several foundries,
  e.g. `foundry = c("tt", "qm", "corenlp")`. Layers other than lemma, POS and
  morphology get columns named after them, e.g. `ne` and `speech`, with the value
  of the span for each token it covers. The named-entity examples use the
  new DeReKo-KorAP-2026-III release.
- Frequencies and corpus statistics are cached by index revision rather than by
  server address, and `cacheAs` files are used for another address of the same
  index, with a message. A count therefore needs no recomputing when the same
  index is reached via an SSH tunnel, a renamed host or a copy of the index.
- The confidence bands of `hc_freq_by_year_ci()` have the colour of their curve
  again, as before 1.5.0, instead of grey.
- `hc_` plots keep RKorAPClient's colours with highcharter versions that no
  longer set `highcharter.color_palette` (0.12 and later).
- `textMetadata()` puts each part of a text sigle in its own URL path segment
  instead of encoding its slashes as `%2F`, which reverse proxies such as
  Apache reject with 404 by default (as on korap.dnb.de).

# RKorAPClient 1.5.1

- Keep interactive frequency and dispersion charts compatible with both the
  existing highcharter theme functions and the forthcoming preset-based API.
  Clarify the separate highcharter and Highcharts licenses and link their terms
  from the README and interactive chart documentation.
- Report planned and ongoing maintenance from an optional public Kalamar
  endpoint, with `maintenanceInfo()` for inspecting the schedule. Notices are
  short-lived, do not require a login and never prevent corpus queries.
- An expired stored access token no longer breaks the connection:
  `KorAPConnection()` warns and continues without authorization, so queries
  that need no login keep working (#32).
- Frequency and other metadata-only results as well as corpus statistics are
  cached independently of the access token, so renewing it no longer discards
  their cache (#32).
- The local cache of API responses is no longer discarded with every minor
  release. Responses are still refetched when the corpus index changes. The
  cache stays in the `RKorAPClient_1.5` directory. To carry over a 1.4 cache:

  ```r
  root <- R.cache::getCacheRootPath()
  new <- file.path(root, "RKorAPClient_1.5"); dir.create(new, showWarnings = FALSE)
  file.copy(list.files(file.path(root, "RKorAPClient_1.4"), full.names = TRUE), new)
  ```

# RKorAPClient 1.5.0

- Added **experimental metadata-based dispersion analysis** with `dispersionAnalysis()`
  and interactive plots with `hc_dispersion()` to compare distributions across
  sources, countries and years, accounting for corpus-part sizes.

- Added **interactive and static frequency bar charts** with `hc_freq_bar_ci()` and
  `geom_freq_bar_ci()`, including confidence intervals. The ggplot2 time-series
  helper now also supports curved connections between annual observations.

- Running searches can now be **cancelled without entering the error debugger**.
  Retrieval also handles server rate limits and failed page downloads more
  reliably, with warnings for incomplete results and support for resuming them.

- Internal: **Tests now run offline** using synthetic response fixtures and
  local test servers. Live-server checks remain opt-in.

# RKorAPClient 1.4.1

- **follows the DeReKo-KorAP-2026-II release** of the German Reference Corpus, the default corpus of the default KorAP instance, which replaced the `textClass` metadata field by `dmozDomain` and `wikiDomain`. `corpusQuery()` now fetches both by default, so that the topic domain of matches is available again ([#31](https://github.com/KorAP/RKorAPClient/issues/31)).

- **long running searches are no longer aborted after 10 minutes**. The underlying curl library gave up on transfers delivering less than one byte per second for 600 seconds, which is just what a search does while the server is still counting, regardless of the `timeout` of the connection. Only that timeout applies now

- **failed and incomplete searches are reported**: `corpusQuery()` and `frequencyQuery()` now warn when a request failed or when the KorAP server cut a search short (`timeExceeded`), instead of silently reporting 0 or too few hits. Their data frame results carry the new `queryDuration` column, the time in seconds a request took on the client side

- **clearer verbose output**: a series of queries or virtual corpora is logged as an aligned table, one row per item with its hits or tokens, the time it took and whether it came from the cache, followed by a one-line summary. A virtual corpus definition shared by all rows is named once in the header, e.g. `textType = /Zeit.*/ & pubDate in …`, and the rows show only what varies. The estimated remaining time no longer counts the query just finished as pending, which made it about twice too long in the beginning, and ignores cached queries. Numbers beyond 2^31, e.g. the token count of the whole of DeReKo, are no longer printed as `NA`, and no colour codes are written where the output does not go to a terminal or the RStudio console, e.g. to a log file

# RKorAPClient 1.4.0

- **`cacheAs` now consistently covers all query functions** – `frequencyQuery()`, `corpusStats()`, `collocationScoreQuery()` and `textMetadata()`. The cache file records its relevant production context: parameters, KorAP instance, index revision and package version. `cacheAsInfo()` prints that record, `blessCacheAs()` vouches for a file that is sound regardless, and `withCachedResults()` takes the files as they are for one expression, `mode = "offline"` refusing to compute anything that is not in one already

- **the names of a named `vc` vector are now consistently used as labels** by `frequencyQuery()`, `corpusStats()` and `collocationScoreQuery()`, as `collocationAnalysis()` already did.
  Where a vector carries no names, nothing changes: no `label` column appears that was not there before

- **`collocationAnalysis()` now discards collocates that occur less often than expected** by chance. `logDice`, by which it ranks and thresholds, expresses how salient a pair is rather than how surprising, so a frequent word could appear among the top collocates although the node does not attract it at all: for *Grund* in a 5+5 window, *Berlin* reaches a logDice of 3.84, close to *triftiger* at 3.96, while co-occurring 1.74 bits *less* often than expected. The new `minObservedExpectedRatio` parameter defaults to 1 and keeps such pairs out. Raise it to demand a stronger contrast, e.g. 2 for collocates occurring at least twice as often as expected, or set it to 0 for the unfiltered result of earlier versions, e.g. to study repulsion. `collocationScoreQuery()` is unaffected, as there the pairs to score are given explicitly
- **changed `logDice` values**: `logDice()` is now computed as defined by Rychlý (2008), `14 + log2(2 * O / (O1 + O2))`, so that its values are comparable to those of Sketch Engine and other tools. It previously multiplied the node frequency by the window size, `14 + log2(2 * O / (w * O1 + O2))`, which added a count of window positions to a count of word tokens and made the coefficient asymmetric, so that swapping node and collocate changed the score. Because `w * O1` dominated the denominator for a frequent node, rare collocates were penalised: for *triftiger* as a collocate of *Grund* in a 5+5 window, logDice was 0.64, below *Berlin* at 2.03, although *Berlin* co-occurs with *Grund* less often than chance predicts. The values are now 3.96 and 3.84. Scores rise by up to `log2(w)`, that is by up to 3.32 for the default context of 5 left and 5 right, so `collocationAnalysis()` with the default `thresholdScore = "logDice"` and `threshold = 2` is now somewhat more permissive when recursing. Results computed with a total window size of 1, as in the light verb construction example of the Readme, are unaffected. The other association scores are unchanged: they take the window size into account through the expected frequency `E`, which is correct

- **changed `ll()` values**: the contingency table of `ll()` scaled only its row total by the window size, an inconsistency spotted by [Tim Feldmüller](https://github.com/feldmueller), leaving cells that do not add up to one sample. Following Evert (2004), the sample consists of co-occurrence tokens, so the sample size and both marginals scale with the window: an occurrence of either word takes part in `window_size` pairs. The expected co-occurrence frequency is unchanged at `window_size * O1 * O2 / N`, which is why `pmi`, `mi2` and `mi3` are unaffected, but log-likelihood values differ, by 0.1% to well over 100% depending on the frequencies and the window. This also removes the case where `N - window_size * O1` turned negative and the score became `NaN`, since `window_size * (N - O1)` cannot: the warning added earlier in this development version is therefore gone again, having treated a symptom of this

- **improved coverage of the doc-prompting tests**, which now range from a frequency query over time to comparing collocates across virtual corpora, keeping a result in a `cacheAs` file and labelling corpora by name. They prompt current LLMs with the Readme and check the code written from it, so that a gap in the documentation shows up as a failing test. This guards the quality of the Readme and improves vibe coding results. The approach is briefly described in [Kupietz et al. (2026)](https://doi.org/10.37307/j.1868-775X.2026.02.08)

- fixed collocation analysis dropping snippets whose markup did not have one particular shape, which cost about 15% of the hits of a `contains(<base/s=s>, ...)` query: those are cut at the sentence boundary and carry a `<span class="cutted">` inside the match, and a match filling the whole sentence leaves an empty context span. The two context spans are now read one by one and stripped of their markup, whatever it contains ([#14](https://github.com/KorAP/RKorAPClient/issues/14)). This only concerns servers that do not deliver tokenized matches, where collocation analysis falls back to parsing the KWIC markup

- `findExample()` no longer aborts with "replacement has length zero" when a failed request leaves the query without any snippet to take an example from ([#14](https://github.com/KorAP/RKorAPClient/issues/14))

- `snippet2FreqTable()` and `matches2FreqTable()` work with their own default of an empty stopword list again, which used to leave the table without the column the stopwords are joined on

- dropped the `PTXQC` dependency, which was imported for two small string functions (`lcpCount()` and `lcsCount()`, used by `queryStringToLabel()`) but pulled in `rmzqc`, `jsonvalidate` and `V8`, and with them the only dependency requiring a `libv8` installation.

# RKorAPClient 1.3.0

- added `cacheAs` parameter to `collocationAnalysis()` for transparent result caching: if the specified RDS file exists, the cached result is returned immediately; otherwise the analysis runs and the result is saved to the file (`.rds` extension is added automatically if omitted)
- fixed score threshold in recursive CA
- focus is now injected into webUIRequestUrls in collocationAnalysis results, when possible
- added *experimental* support for comparing collocation analyses across multiple vcs (`max_delta_<score>`, `winner<score>`, `loser_score<score>` columns etc.), including explicit winner/loser `webUIRequestUrl` columns for association scores, ranks, and percentile ranks. Missing per-label concordance URLs are now derived by replacing the `cq` parameter of an available row URL with the target label's vc, and unsuffixed consensus `winner_webUIRequestUrl` / `loser_webUIRequestUrl` columns are populated when score-based URL choices agree. The names and semantics of these columns may still change without a deprecation cycle
- collocates that are not attested in every compared vc get their missing scores imputed. Such rows are now marked by the new `imputed`, `n_imputed` and `imputed_<label>` columns, and reported in verbose mode, so that presence/absence artifacts can be told apart from measured contrasts (`filter(!imputed)`). See the new "Interpreting multi-VC comparisons" section in `?collocationAnalysis` for how to read the comparison columns
- `collocationAnalysis()` now warns when repeated node/collocate/label rows are reduced to their first occurrence for the comparison columns, instead of dropping them silently
- added support for passing condition labels when comparing multiple vcs by allowing for named vc lists
- `collocationScoreQuery()` now accepts a vector of collocates and queries every combination of collocate and virtual corpus
- `KorAPConnection()` is now a regular constructor function instead of the S4 class generator, so that its manual page documents how it is actually called. `new("KorAPConnection", ...)` and all existing calls keep working unchanged

# RKorAPClient 1.2.1

- fixed `fetchAnnotations()` morphology so MarMoT and other foundries keep all features from nested spans ([#30](https://github.com/KorAP/RKorAPClient/issues/30))
- reimplemented annotation parsing with `xml2`, retaining multiple lemma/POS values and improving robustness of token alignment
- changed format of annotation_snippet column for compatibility with Python client

# RKorAPClient 1.2.0

- `fetchAnnotations()` method added to `KorAPQuery` class, to fetch annotations for all collected matches
- regional demo updated and extended with interactive highcharter plot
- automatic documentation tests introduced (via copromted Readme.md and different LLMs)
- allow overriding `KorAPConnection(verbose=)` default via env var `KORAP_VERBOSE` or R option `rkorap.verbose` (explicit argument still wins)

# RKorAPClient 1.1.0

- improved documentation, which should be more use case oriented now
- fixed bug with fetching result pages with an offset >= 10,000 (=1e+05 ...) [issue #25](https://github.com/KorAP/RKorAPClient/issues)
- timed out corpus queries are no longer cached (see [issue #7](https://github.com/KorAP/RKorAPClient/issues/7))
- improved stability of `ci` function
- improved error handling
- improved logging
- added ETAs to logging in verboose mode

# RKorAPClient 1.0.0

- Simplified authorization process for accessing restricted data via the new `auth()` function (see `?auth`)
- Switched from `httr` to `httr2`for all API requests
- Minimally required R version is now 4.1.0 (released 2021-05-18)
- Fixed compatibility with upcoming  `ggplot2` 3.6.0 (thanks @teunbrand)
- Fixed issues with tokenized matches in `corpusQuery` results
- Fixed smoothing constant in `mergeDuplicateCollocates` function
- Fixed missing suggested packages in DESCRIPTION (for demos)

# RKorAPClient 0.9.0

- added citation hint, see `citation("RKorAPClient")`
- added `matchStart` and `matchEnd` columns to `corpusQuery` results, that contain the start and end position of the match in the text
- added function `mergeDuplicateCollocates` to merge collocation analysis results for different context positions
- added a column `query` to collocation analysis results
- fixed CRAN check notes on Rd `\link{}` targets missing package
- fixed possible problems in `corpusStats` method
- improved documentation for `span` parameter in collocation analysis functions
- uses new metadata fields API in `textMetadata` method, if available, to retrieve also custom metadata for a text based on its sigle
- uses new metadata fields API in `corpusQuery` method, if available


# RKorAPClient 0.8.1

- fixed R 4.4 compatibility of collocationAnalysis function
- replaced deprecated legend.position (ggplot2)
- fixed rare frequencyQuery incompatibility with outdated KorAP instances (see https://github.com/KorAP/Kustvakt/issues/668)


# RKorAPClient 0.8.0

- added `textMetadata` KorAPConnection method to retrieve all metadata for a text based on its sigle
- added `webUiRequestUrl` column also to corpusStats results, so that also virtual corpus definitions can be linked to / tested directly in the KorAP UI
- added on-click action to open KorAP query also to highcharter scatter plots
- if not `metadataOnly` is set, also tokenized snippets are now retrieved in corpus queries (stored in `collectedMatches$tokens`) 
- uses server side tokenized matches in collocation analysis, if supported by KorAP server
- fixed regional demo (will be updated again soon)

# RKorAPClient 0.7.7

- fixed R 4.3 compatibility (see <https://github.com/KorAP/RKorAPClient/issues/12>)
- added demo that plots plural gender variant frequencies over time
- added runtime OAuth2 browser flow demos with httr and httr2

# RKorAPClient 0.7.6

- fixed error in recursiveCA demo
- added documentation on authorization using the OAuth browser flow
- fixed graceful fail on invalid json responses from API requests (CRAN policy violation)
- updated Roxygen to 7.2.3
- added context parameter to corpusQuery
- updated GitHub workflows
- in collocationAnalysis: given withinSpan parameters are now correctly passed to queries for examples
- replaced our log.info function with log_info to avoid name clashes

# RKorAPClient 0.7.5 (CRAN release)

- resolved CRAN policy violation (writing to user's home filespace)

# RKorAPClient 0.7.4 (unreleased due to CRAN requests)

- resolved CRAN requests:
  - documentation completed and improved for hc_add_onclick_korap_search, hc_freq_by_year_ci, KorAPConnection class
  - proper cache directory used in regional demo
  - fixed and improved path handling in collocation analysis and light verb construction demos
  - fixed documentation for reexported magrittr::`%>%` (pipe function)
- replaced head with dplyr::slice_head when used on data frames or tibbles

# RKorAPClient 0.7.3 (unreleased due to CRAN requests)

- updated Roxygen to 7.2.1 (fixes bug that caused CRAN removal of RKorAPClient)
- updated shiny demo
- added some demos for comparisons by country of publication
- fixed collocation scores for lemmatized node or collocate queries

# RKorAPClient 0.7.2 (CRAN release)

- now fails gracefully with an informative message if the API server is not accessible
- fixed shiny demo
- `hc_add_onclick_korap_search()` now also works with bar, column and pie highcharts
- new parameters added to `collocationAnalysis` function:
  - `maxRecurse` - apply collocation analysis recursively `maxRecurse` times
  - `addExamples` -  If `TRUE`, examples for instances of collocations will be added in a column `example`. This makes a difference in particular if 'node' is given as a lemma query.
  - `thresholdScore` - association score function to use for computing the threshold that is applied for recursive collocation analysis calls
  - `threshold`- minimum value of `thresholdScore` function call to apply collocation analysis recursively

# RKorAPClient 0.7.1 (CRAN release)
- documentation migrated to roxygen2md
- Some examples in the documentation are now wrapped with:
  ```
     ## Not run
     ...
     ## End(Not run)
  ```
  This was necessary to meet the time limits of automatic CRAN checks
  under all circumstances and has otherwise no significance,

## Version change invalidates cache
The change of the minor version from 6 to 7 automatically invalidates your
cached query results. However, since the API has not changed, you can continue
using the old cached results by copying or renaming your cache folder.

On linux, for example, this can look like this:
```
mv ~/.cache/R/R.cache/RKorAPClient_0.6 ~/.cache/R/R.cache/RKorAPClient_0.7
```

or like this:
```
mv ~/.Rcache/RKorAPClient_0.6 ~/.Rcache/RKorAPClient_0.7
```
To find the RKorAPClient cache directory for your environment, you can use:
```
R.cache::getCacheRootPath()
```

# RKorAPClient 0.7.0

## New Features
- experimental new `collocationAnalysis` method (client-sided)
- new parameter `randomizePageOrder` to fetch result pages in randomized order 
- new parameter `ignoreCollocateCase` in `collocationScoreQuery`
- new parameter `withinSpan` (default: `base/s=s`) in `collocationScoreQuery`
- number of hits logged during queries, if `verbose=TRUE`

## Bug Fixes
- fixed umlaut queries on windows
- fixed retrieval of access token when multiple access tokens are stored

# RKorAPClient 0.6.1 (CRAN release)

## Changes
- fixes calculation of logDice coefficient
- updated Readme.md

# RKorAPClient 0.6.0

## Changes
- collocationScoreQuery method added
- hc_add_onclick_korap_search function added
- shiny web application demo added
- support for orphaned plotly package dropped
- improved documentation structure

# RKorAPClient 0.5.9

## Changes
- The local cache is now notified of new corpus index revisions when new connections are established. As a side effect, with v0.5.9 existing caches are invalidated. 

# RKorAPClient 0.5.8

## Changes
- New boolean parameter `smooth` added to `hc_freq_by_year_ci`

## Bug Fixes
- Fixed issues with [dplyr 1.0](https://github.com/tidyverse/dplyr/releases/tag/v1.0.0)

# RKorAPClient 0.5.7

## Changes
- Introduced continuous integration tests via gh-actions, pulled from [highcharter](https://github.com/jbkunst/highcharter) (thanks @pachamaltese)

## Bug Fixes
- Fixed some links in Readme.md
- Removed redundant curl import
- Fixed handling of single query term queries in highcharter-helper that had an empty plot and a warning 
  ```
  Unknown or uninitialised column: 'condition'.
  ```
  as consequences.

# RKorAPClient 0.5.6
- Fix some links in Readme.md
- First release on CRAN

# RKorAPClient 0.5.5
- Use TRUE and FALSE instead of T and F
- Be more specific about authors and rights holder
- Elaborate Description field in DESCRIPTION file
- Add forthcoming LREC paper to Readme.md

# RKorAPClient 0.5.4
- Fix DESCRIPTION file.

# RKorAPClient 0.5.3
- Further minimization of tests to make CRAN happy.
- Make authors and maintainers machine readable.

# RKorAPClient 0.5.2
- Further minimization of tests to make CRAN happy. Safety shouldn't suffer.
- Make license specification github and CRAN compliant.

# RKorAPClient 0.5.1
- Fixed many typos.
- Removed redundant and too long running tests.

# RKorAPClient 0.5.0

- Initial release on CRAN.
- Merge highcharter branch providing the new helper function `hc_freq_by_year_ci`.
- Fix reporting cached results in verbose mode.
- Add demo for comparing frequencies in spoken vs. written virtual corpora. See `demo("writtenVsSpoken")`
- Don't invalidate cache on patch level increments.
