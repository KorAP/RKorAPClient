# KorAP web service client package for R <a href="https://korap.ids-mannheim.de/"><img src="man/figures/logo.png" align="right" alt="R-KorAP-Logo" height="128"/></a>

[![CRAN_Status_Badge](http://www.r-pkg.org/badges/version/RKorAPClient?color=brightgreen)](https://cran.r-project.org/package=RKorAPClient)
[![CRAN downloads](http://cranlogs.r-pkg.org/badges/RKorAPClient?color=brightgreen)](http://www.r-pkg.org/pkg/RKorAPClient)
[![Project Status: Active – The project has reached a stable, usable state and is being actively developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![Lifecycle:stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://www.tidyverse.org/lifecycle/#stable)
[![R build status](https://github.com/KorAP/RKorAPClient/workflows/R-CMD-check/badge.svg)](https://github.com/KorAP/RKorAPClient/actions)
[![Codecov test coverage](https://codecov.io/gh/KorAP/RKorAPClient/branch/master/graph/badge.svg)](https://codecov.io/gh/KorAP/RKorAPClient?branch=master)
[![Last commit](https://img.shields.io/github/last-commit/KorAP/RKorAPClient.svg)](https://github.com/KorAP/RKorAPClient/issues)
[![GitHub closed issues](https://img.shields.io/github/issues-raw/KorAP/RKorAPClient.svg)](https://github.com/KorAP/RKorAPClient/issues)
[![GitHub issues](https://img.shields.io/github/issues-closed-raw/KorAP/RKorAPClient.svg)](https://github.com/KorAP/RKorAPClient/issues)
[![Github Stars](https://img.shields.io/github/stars/KorAP/RKorAPClient.svg?style=social&label=Github)](https://github.com/KorAP/RKorAPClient)

## Description

R client package to access the [web service API](https://github.com/KorAP/Kustvakt/wiki) of the [KorAP Corpus Analysis Platform](https://korap.ids-mannheim.de/) developed at [IDS Mannheim](http://www.ids-mannheim.de/)

## Examples

### Hello world

```R
library(RKorAPClient)
KorAPConnection(verbose=TRUE) |> corpusQuery("Hello world") |> fetchAll()
```

### Interactive time-series plots using [highcharter](http://jkunst.com/highcharter/)

For an **interactive frequency plot over time with confidence intervals**, pass the result of `frequencyQuery()` directly to `hc_freq_by_year_ci()`. This helper is provided by RKorAPClient and returns an interactive HTML widget, with tooltips and clickable data points that open the corresponding KorAP search results. No additional plotting package needs to be loaded. By default, it shows frequencies per million tokens; the example below uses `as.alternatives = TRUE` to show percentages instead.

See the [Highcharts license notes](#highcharter-and-highcharts) below. If you are not sure
whether they cover your use, see [Interactive plots without Highcharts](#interactive-plots-without-highcharts).

```r
library(RKorAPClient)
query = c("macht []{0,3} Sinn", "ergibt []{0,3} Sinn")
years = c(1980:2010)
as.alternatives = TRUE
vc = "textType = /Zeit.*/ & creationDate in"
KorAPConnection(verbose = TRUE) |>
  frequencyQuery(query, paste(vc, years), as.alternatives = as.alternatives) |>
  hc_freq_by_year_ci(as.alternatives)
```

[![Proportion of "ergibt … Sinn"  versus "macht … Sinn" between 1980 and 2010 in newspapers and magazines](man/figures/Readme-Example-2.png)<!-- -->](https://korap.github.io/RKorAPClient/man/figures/Readme-Example-2.html)

The gap `[]{0,3}` keeps the example simple, but it finds only these word forms and only
the verb before *Sinn*, so it misses, for example, *dass es Sinn macht* or *hat Sinn gemacht*.
Dependency annotations give more precise results: `dependency(spacy/d=oa: Sinn, [tt/l=machen])`
finds *Sinn* as the direct object of any form of *machen*, in any word order. Run
`demo("echarts-example")` for such a comparison up to 2025, plotted with the
[ECharts counterpart](#interactive-plots-without-highcharts) of `hc_freq_by_year_ci()`.

### Verbose output without changing code

You can turn on verbose logging globally without changing calls by setting an environment variable (or an R option):

```r
# Environment variable (recommended for sessions / ~/.Renviron)
Sys.setenv(KORAP_VERBOSE = "true")
KorAPConnection()  # uses verbose = TRUE

# Alternatively, R option
options(rkorap.verbose = TRUE)
KorAPConnection()
```
Explicit `verbose` arguments still take precedence over these settings.

### Stopping a running search

Use RStudio's Stop button or your R interface's interrupt key (Escape or Ctrl+C)
to stop the running script and return to the console.

### Maintenance notices

When the selected KorAP instance provides a public maintenance schedule,
the client announces planned and ongoing maintenance before server requests,
including with `verbose = FALSE`. Each window is announced once per R session
and again when it begins. The schedule is refreshed at most every five minutes.
Use `maintenanceInfo(kco)` to inspect the schedule; `state = "unknown"` means
that the client cannot establish whether maintenance is planned.

These notices are R messages, not errors. To disable automatic checks and
messages, set `options(rkorap.maintenance.notices = FALSE)`. Explicit
`maintenanceInfo()` calls still work. Older instances without the endpoint
remain usable.

### Local caching of API responses

To speed up repeated analyses and to avoid unnecessary load on the KorAP servers, API responses are cached locally by default, in the cache directory that is standard for your operating system (see [R.cache](https://cran.r-project.org/package=R.cache)). Cached responses are invalidated automatically when the corpus index revision changes. Frequencies and corpus statistics are stored by index revision rather than by server address, so that they are found again when the same index is reached via another address, e.g. an SSH tunnel. Each response is stored as soon as it arrives: if a long series of queries breaks off, run it again, and the queries already answered come from the cache.

```r
kco <- KorAPConnection(cache = FALSE)  # do not cache anything in this connection
clearCache()                           # discard all locally cached responses
```

This cache is a transparent speed-up that you can throw away at any time. To keep a finished result in a file of your own instead, see the `cacheAs` parameter described further below.

Please note that, in the case of DeReKo, authorized queries behave differently inside and outside the IDS, because of the special license situation. Cached results do not record from where a request was issued, so if you get unexpected results after changing networks, use `clearCache()` or `cache = FALSE`.

### Choosing metadata fields for a time series

The client sends the virtual-corpus definition (`vc`) to the selected KorAP instance. Available metadata fields, their meaning and their coverage depend on that corpus; the client cannot decide which field answers your research question.

- `pubDate` refers to publication, whereas `creationDate` refers to text creation. They are not generally interchangeable. For a question about publication years, use `pubDate`; for creation years, use `creationDate`, after checking how the corpus defines and populates the field.
- A publication date may describe the edition represented in the corpus, rather than the first publication of the work. A creation date is not automatically a documented date of first publication either.
- The two fields may give the same results in one corpus or subset. Do not assume that this carries over to another corpus, particularly when moving between DeLiKo and DeReKo.

Check the corpus documentation for the intended meaning, missing values and date precision. `textMetadata()` (see below) shows stored values for individual texts; it does not supply field definitions or a complete inventory of possible values. A syntactically valid query and plausible counts do not establish that the right metadata field was chosen. The need for accessible field descriptions is also discussed in [Kalamar issue #40](https://github.com/KorAP/Kalamar/issues/40).

The time-series examples use `creationDate`; their year axis therefore follows that field, not necessarily publication year.

### Frequencies over time and newspaper sections using ggplot2

```r
library(RKorAPClient)
library(ggplot2)
kco <- KorAPConnection(verbose = TRUE)

expand_grid(
  ressort = c(
    Wirtschaft = "idsColumn = /Wirtschaft.*/",
    `Nicht-Wirtschaft` = "idsColumn != /Wirtschaft.*/"
  ),
  year = 2002:2018
) |>
  mutate(
    frequencyQuery(kco, "[tt/l=Heuschrecke]",
      paste(ressort, "& creationDate in", year)),
    ressort = names(ressort)
  ) |>
  ipm() |>
  ggplot(aes(year, ipm, fill = ressort, colour = ressort)) +
  theme_minimal() +
  geom_freq_by_year_ci() +
  labs(x = "Jahr", y = "Relative Häufigkeit (IPM)",
       fill = "Ressort", colour = "Ressort")
```
![](man/figures/Readme-Example-1.png)<!-- -->

`frequencyQuery` returns a data frame with raw frequencies (in `totalResults`), relative frequencies (in `f`), and confidence intervals. The relative frequencies and confidence limits are proportions, not values per million. Use `ipm()` when a plotting workflow needs values per million, as in the ggplot2 example above. When using `hc_freq_by_year_ci()`, pass the `frequencyQuery()` result directly: that helper performs the conversion itself (or converts to percentages with `as.alternatives = TRUE`). Calling `ipm()` first would scale the confidence limits twice.

For curved connections between annual observations, use
`geom_freq_by_year_ci(smooth = TRUE)`. The measured years
remain visible as points; the curve and confidence-band boundaries are
interpolated for display only. Missing years leave gaps. This is not a trend
analysis, and the band does not provide confidence intervals for unobserved
dates. Interpolation follows the plot scales, including logarithmic axes.

### Interactive frequency comparisons with confidence intervals

For an **interactive bar chart comparing frequencies between corpora or queries**,
pass the unconverted `frequencyQuery()` result to `hc_freq_bar_ci()`. Like
`hc_freq_by_year_ci()`, this helper converts frequencies and confidence limits
to instances per million tokens automatically. Do not call `ipm()` or `percent()`
first. No additional plotting package needs to be loaded, and plotting stored
results makes no further requests to KorAP. Click a bar to open its concordances.

```r
library(RKorAPClient)
kco <- KorAPConnection("https://korap.dnb.de")
frequencyQuery(kco, "Berlin",
  vc = c(Buchpreis = "award=buchpreis", DeLiKo = "")) |>
  hc_freq_bar_ci()
```

Named virtual corpora supply the category labels. A single query is compared
across corpora; multiple queries in one corpus are compared across queries:

```r
frequencyQuery(kco, c("Iowa", "Berlin"), vc = "award=buchpreis") |>
  hc_freq_bar_ci(horizontal = FALSE)
```

With multiple queries and multiple corpora, the chart groups queries within
each corpus. Set `expand = TRUE` in `frequencyQuery()` to request every
query/corpus combination, including when the two vectors have equal lengths.
Missing combinations and undefined frequencies remain gaps, while a zero-hit
query in a non-empty corpus retains its confidence interval. Supplied
confidence limits are preserved, including a custom `conf.level`.

For percentages of mutually exclusive, exhaustive alternatives, set
`as.alternatives = TRUE` in `frequencyQuery()`. The Highcharts helpers inherit
this recorded mode and reject a conflicting plotting argument. They retain
the original denominators when only some result rows are displayed. For older
tables without the recorded mode, specify it in the plotting call as well.
Use `hc_freq_bar_ci(log = TRUE)` for a logarithmic axis: zero frequencies and
intervals touching zero cannot be represented and are explicitly omitted.
Use `highcharter` functions to customize the returned widget.
Run `demo("writtenVsSpoken_highcharts")` for the spoken/written comparison.

### Interactive plots without Highcharts

The Highcharts library behind the `hc_` functions is licensed separately by Highsoft and
is not free of charge for every use (see [the license notes](#highcharter-and-highcharts)).
Whether an application is covered is not always easy to tell. The experimental `ec_` functions provide an alternative.

The `ec_` functions show the same values, confidence intervals, tooltips and KorAP links
with the open-source
[Apache ECharts](https://echarts.apache.org/) library, which is, like the
[echarts4r](https://cran.r-project.org/package=echarts4r) package (version 0.6.0 or later) they need, under the
Apache License 2.0. They take the same arguments as their `hc_` counterparts, so you can
switch by replacing `hc_` with `ec_` and back. Only options passed on through `...` and
further styling with highcharter or echarts4r functions are specific to each library.

| Highcharts | ECharts |
|---|---|
| `hc_freq_by_year_ci()` | `ec_freq_by_year_ci()` |
| `hc_freq_bar_ci()` | `ec_freq_bar_ci()` |
| `hc_dispersion()` | `ec_dispersion()` |
| `hc_add_onclick_korap_search()` | `ec_add_onclick_korap_search()` |
| `highcharter::hc_credits(enabled = FALSE)` | `ec_credits(enabled = FALSE)` |

```r
options(rkorap.echarts.theme = list(color = c("#003366", "#CC6600")))
KorAPConnection() |>
  frequencyQuery(c(star = "[orth='Nutzer*innen']", colon = "[orth='Nutzer:innen']"), vc = paste("pubDate in", 2015:2024)) |>
  ec_freq_by_year_ci()
```

Click a legend entry to switch a curve and its interval, or All and None to
switch all of them. `rkorap.echarts.theme` takes the name of an echarts4r theme, a
JSON file from the [theme builder](https://echarts.apache.org/en/theme-builder.html)
or a list, and applies to all `ec_` plots. In the theme builder, design your theme,
then click Download and choose JSON. Export saves a project for the builder itself,
which RKorAPClient cannot use.

To add a timeline below the plot, which selects and moves the period shown and
previews the first curve, a slider right of the plot, which does the same for the
range of values, and buttons to zoom, to restore the plot and to show the values
as a table:

```r
ec_freq_by_year_ci(df) |>
  echarts4r::e_datazoom(type = "slider") |>
  echarts4r::e_datazoom(y_index = 0, type = "slider") |>
  echarts4r::e_toolbox_feature(c("restore", "dataView"))
```

See `?ec_freq_by_year_ci` for details.

#### Setting a theme permanently

R reads options from the file `.Rprofile` in your home directory at every start
(`.Renviron` only takes environment variables). Open it with
`usethis::edit_r_profile()` and add, for example:

```r
# ECharts theme designed in the theme builder, for all ec_ plots
options(rkorap.echarts.theme = "~/my-echarts-theme.json")

# or the IDS theme for ggplot2, the hc_ and the ec_ plots at once
if (requireNamespace("idsThemeR", quietly = TRUE)) idsThemeR::ids_theme_set()
```

See [idsThemeR](https://korap.ids-mannheim.de/gerrit/plugins/gitiles/IDS-Mannheim/idsThemeR)
for how to install it.

`ec_boxplot()` has no Highcharts counterpart. It plots distributions, such as the
frequencies in single texts from `textFrequencyQuery()`:

```r
KorAPConnection("https://korap.dnb.de") |>
  textFrequencyQuery("Himmel",
    vc = c(Nominees = "award = buchpreis & pubDate in 2020",
           Others = "award != buchpreis & pubDate in 2020 & textSigle = /.*05/")) |>
  ec_boxplot(f * 1e6, label, pointLabel = title, ylabel = "IPM")
```

Run `demo("echarts-example")` for an example. The other Highcharts demos have
counterparts with names ending in `echarts`, see `demo(package = "RKorAPClient")`.

Use `showCI = FALSE` to omit confidence intervals from frequency plots and
their tooltips. The option is available in `hc_freq_bar_ci()`,
`hc_freq_by_year_ci()`, `geom_freq_bar_ci()` and `geom_freq_by_year_ci()`;
its default is `TRUE`. Observed frequencies are retained, and confidence-limit
columns are not required when intervals are disabled.

### Frequency bar charts for print using ggplot2

For a static figure suitable for print, use `geom_freq_bar_ci()`, the bar-chart
counterpart of `geom_freq_by_year_ci()`. It combines columns and aligned error
bars in a normal ggplot. **Convert the frequencies and confidence limits with
`ipm()` once before plotting**; this ggplot layer does not perform the automatic
conversion used by `hc_freq_bar_ci()`.

```r
library(RKorAPClient)
library(ggplot2)

p <- KorAPConnection("https://korap.dnb.de") |>
  frequencyQuery("Berlin",
    vc = c(Buchpreis = "award=buchpreis", DeLiKo = "")) |>
  ipm() |>
  ggplot(aes(x = label, y = ipm)) +
  geom_freq_bar_ci() +
  labs(x = NULL, y = "Instances per million tokens") +
  theme_bw()

p
ggsave("berlin.pdf", plot = p, width = 6, height = 4)
```

Map `fill` and `group` to the query variable for grouped comparisons. Bars and
intervals use the same dodge width. Explicit groups retain their positions
when colours or fills are overridden for monochrome printing. Use
`coord_flip()` for horizontal bars, or map `aes(x = ipm, y = label)` with
`geom_freq_bar_ci(orientation = "y")`. Ordinary ggplot themes, scales, facets
and exports work as usual. For alternatives, use `as.alternatives = TRUE` in
`frequencyQuery()` and `percent()` instead of `ipm()` before plotting.
The layer preserves supplied confidence limits and does not query KorAP.
Add `idsThemeR::theme_ids()` and `idsThemeR::scale_fill_ids()` for IDS styling;
mapped colours can use `idsThemeR::scale_colour_ids()`.

### Use other corpora than DeReKo as basis

Set the first (`KorAPUrl`) argument of the `KorAPConnection` function to the URL of the KorAP instance, providing the desired corpus, e.g. to 

* `https://korap.ids-mannheim.de/instance/wiki/` for the current German Wikipedia corpus provided by the IDS
* `https://korap.ids-mannheim.de/instance/english/` for an English Wikipedia corpus provided by the IDS
* `https://korap.dnb.de/` for the DeLiKo@DNB-XL German fiction corpus
* `https://korap.racai.ro/` for the Contemporary Corpus of the Romanian Language (CoRoLa)

```r
library(RKorAPClient)
KorAPConnection(KorAPUrl = "https://korap.ids-mannheim.de/instance/wiki/", verbose = TRUE) |>
  corpusQuery("Berlin") |>
  fetchAll()
```
  
### How big is my (virtual) corpus?

`corpusStats` reports the size of the whole corpus or of a virtual corpus:

```r
library(RKorAPClient)
kco <- KorAPConnection(verbose = TRUE)
corpusStats(kco, vc = "pubDate since 2020")
```

```
<KorAPCorpusStats>
The virtual corpus described by "pubDate since 2020" contains 3,942,948,561 tokens
in 253,752,552 sentences in 13,857,981 documents.
```

Passing a *named* vector of virtual corpora returns one row per corpus, labelled by the names you chose for them in a `label` column. `frequencyQuery` and `collocationScoreQuery` label their results the same way:

```r
corpusStats(kco, vc = c(before = "pubDate until 2009", since = "pubDate since 2010"), as.df = TRUE)
```

With `as.df = TRUE` you get a one row data frame with `tokens`, `sentences`, `paragraphs` and `documents` columns instead, which makes it easy to compare several virtual corpora.

### Regular expressions in queries and virtual corpora

The query language (Poliqarp+) and the definitions of virtual corpora mark regular expressions differently, and double quotes mean opposite things in them:

|                    | query (Poliqarp+)                    | virtual corpus (`vc`)                  |
|--------------------|--------------------------------------|----------------------------------------|
| regular expression | `"…"`, e.g. `[tt/l="(Frau\|Mann)"]`  | `/…/`, e.g. `textType = /.*Krimi.*/`   |
| literal string     | `'…'`                                | `"…"`                                  |

```r
KorAPConnection("https://korap.dnb.de") |>
  frequencyQuery('[tt/l="(Frau|Mann)"]', vc = "textType = /.*Krimi.*/")
```

In a query, `/` separates foundry and layer, as in `tt/l`, and is no regex delimiter. In a `vc`, `textType = "Krimi.*"` is no error, but looks for the literal string and finds nothing. Both follow the [regular expression syntax of Lucene 5](https://lucene.apache.org/core/5_0_0/core/org/apache/lucene/util/automaton/RegExp.html), not the Perl-style one of most programming languages. A regular expression has to match the whole value, hence the `.*` around *Krimi*. Inline flags, like `(?i)` for ignoring case, are not supported, so spell out case variants, e.g. `[Kk]rimi`. Nor are shorthand classes: `\d` stands for just the letter *d*, so write `[0-9]` instead.

### Slow queries: use a random sample of texts

Complex queries can take minutes on a large corpus, especially on DeLiKo@DNB (`https://korap.dnb.de`), or exceed the time limit of the server, in which case RKorAPClient warns that the results are incomplete. As long as KorAP does not offer sampling by itself, you can work around this, if relative frequencies are what you are after, by restricting the virtual corpus to a pseudo-random sample of texts, selected by the last digit of their text sigle (e.g. `A00/JUN/39609`):

| `vc`                    | sample of texts |
|-------------------------|-----------------|
| `textSigle = /.*5/`     | about 10 %      |
| `textSigle = /.*[0-4]/` | about 50 %      |

```r
KorAPConnection("https://korap.dnb.de", verbose = TRUE) |>
  frequencyQuery("[orth=mit] [orth=einer]", vc = "textSigle = /.*5/")
```

The relative frequency `f` remains an estimate for the whole (virtual) corpus, with a correspondingly wider confidence interval, whereas `totalResults` counts only the hits in the sample. Combine the sample with other conditions using `&`, e.g. `vc = "textType = /.*Krimi.*/ & textSigle = /.*5/"`. Each digit selects a different sample, and always the same one, so results stay reproducible.

How much time a sample saves depends on whether the server has recently read the index of the query terms, for whatever query. If not, it saves hardly any, because most of the time goes into reading the index from disk: in DeLiKo@DNB, the query above took 35 seconds on the 10 % sample, about as long as a comparable query on the whole corpus. If so, it saves about as much as it leaves out: the same query took 0.9 seconds on another 10 % sample and 6.6 seconds on the whole corpus. A sample therefore pays off in series of queries on the same terms, such as a `frequencyQuery` over many years or a `collocationAnalysis`. Repeating a query on the same `vc` takes no time anyway, as its result comes from the [local cache](#local-caching-of-api-responses). Queries that are fast anyway do not get faster, because selecting the sample takes some time itself.

### Metadata of a text

`textMetadata` retrieves all metadata KorAP holds for a text, given its sigle as found in the `textSigle` column of query results:

```r
KorAPConnection() |> textMetadata("WPD17/L79/98721")
```

|textSigle       |author                 |title    |pubDate    |textType     |
|:---------------|:----------------------|:--------|:----------|:------------|
|WPD17/L79/98721 |GeorgDerReisende, u.a. |Leverone |2017-07-01 |Enzyklopädie |

The result has one column per metadata field the corpus provides – 26 in this example, so the table above shows only a selection.

### Dispersion across metadata

[![Lifecycle: experimental](man/figures/lifecycle-experimental.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

**Are Nutzer*innen and Nutzer:innen similarly dispersed across press sources,
publication countries and years, allowing for the size of each group?**

```r
kco <- KorAPConnection()
queries <- c("Nutzer*innen" = "[orth='Nutzer*innen']",
             "Nutzer:innen" = "[orth='Nutzer:innen']")
hits <- corpusQuery(kco, queries,
  vc = "pubDate since 2023 & pubDate until 2025 & textType=/Zeit.*/ & pubPlaceKey=/.+/",
  fields = c("corpusTitle", "pubPlaceKey", "pubDate")) |>
  fetchSamplePages(maxHits = Inf, seed = 7)
d <- dispersionAnalysis(hits, by = c("source", "pubPlaceKey", "year"))
print(d)
hc_dispersion(d, partition = "source", top = 12)
```

The library obtains group sizes and includes groups without hits. The table
compares the spellings side by side; the chart compares hit shares with corpus
token shares. Smaller DP/DPnorm and larger D/D2/S indicate more even
distributions, but measures can disagree. Compare spellings within the same
partition; dispersion across years is not a trend test.

`maxHits = Inf` fetches all hits. For a smaller exploratory dataset, use
`maxHits = 2000`: this samples pages, not independent hits, and can strongly
bias dispersion estimates.

See `?dispersionAnalysis` for grouping and sampling options,
`?defaultDispersionFunctions` for measure definitions, interpretation and
references, and `demo("dispersion")` for the complete example. Custom measures
can be supplied through `scoreFunctions`. The measures follow
[Gries (2020)](https://doi.org/10.1007/978-3-030-46216-1_5); see also
[his companion resources](https://www.stgries.info/research/dispersion/links.html).

### Association scores for collocation candidates you already have

While `collocationAnalysis` searches for collocates, `collocationScoreQuery` computes association scores for pairs you already have in mind. It accepts a vector of collocates and queries every combination of collocate and virtual corpus:

```r
KorAPConnection() |>
  collocationScoreQuery("Grund", c("triftiger", "guter", "Berlin"))
```

|node  |collocate |        O|         E| logDice|   pmi|       ll|
|:-----|:---------|--------:|---------:|-------:|-----:|--------:|
|Grund |triftiger |  2390.50|      6.31|    3.96|  8.57| 23808.61|
|Grund |guter     | 12902.50|   2713.24|    6.06|  2.25| 19868.49|
|Grund |Berlin    |  7865.50|  26212.26|    3.84| -1.74| 17766.78|

`O` is the observed and `E` the expected co-occurrence frequency. *Triftiger* is by far the most strongly attracted of the three (highest `pmi`), while *Berlin* co-occurs with *Grund* less often than chance would predict, which is what a negative `pmi` expresses. `logDice`, in contrast, does not compare against an expected frequency but relates the co-occurrence frequency to how often the two words occur at all, which is why the frequent *guter Grund* leads there – and why *Berlin*, although it co-occurs with *Grund* less often than expected, still scores nearly as high as *triftiger*. `collocationAnalysis` therefore discards collocates occurring less often than expected by default, which its `minObservedExpectedRatio` parameter controls. `collocationScoreQuery` does not filter, since here the pairs to score are asked for explicitly – which is why *Berlin* is shown above.

### Identify *in … setzen* light verb constructions using `collocationAnalysis`

```r
library(RKorAPClient)
library(knitr)
KorAPConnection(verbose = TRUE) |> auth() |>
  collocationAnalysis(
    "focus(in [tt/p=NN] {[tt/l=setzen]})",
    leftContextSize = 1,
    rightContextSize = 0,
    exactFrequencies = FALSE,
    searchHitsSampleLimit = 1000,
    topCollocatesLimit = 20
  ) |>
  mutate(LVC = sprintf("[in %s setzen](%s)", collocate, webUIRequestUrl)) |>
  select(LVC, logDice, pmi, ll) |>
  head(10) |>
  kable(format="pipe", digits=2)
```

The focus, here, with the `[tt/l=setzen]` in braces, makes sure that the left context size parameter 1 is understood relative to the lemma `setzen`. 
The `[tt/p=NN]` in the focus query makes sure that only nouns (at this position) are considered as collocates.
To perform a simple collocation analysis for a word form, rather than a lemma and without restriction to light verb constructions, simply use, for instance, `KorAPConnection(verbose = TRUE) |> auth() |> collocationAnalysis("setzte")`.
For a lemma, either put the lemma layer into the query itself, `collocationAnalysis("[tt/l=setzen]")`, or let `lemmatizeNodeQuery = TRUE` build that query from the word form: `collocationAnalysis("setzen", lemmatizeNodeQuery = TRUE)`.


|LVC                                                                                                                                                                  | logDice|   pmi|        ll|
|:--------------------------------------------------------------------------------------------------------------------------------------------------------------------|-------:|-----:|---------:|
|[in Szene setzen](https://korap.ids-mannheim.de/?q=Szene%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp)                              |    9.66| 10.86| 465467.52|
|[in Gang setzen](https://korap.ids-mannheim.de/?q=Gang%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp)                                |    9.21| 10.57| 256146.92|
|[in Verbindung setzen](https://korap.ids-mannheim.de/?q=Verbindung%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp)                    |    8.46|  9.62| 189682.19|
|[in Kenntnis setzen](https://korap.ids-mannheim.de/?q=Kenntnis%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp)                        |    8.28|  9.81| 101112.02|
|[in Bewegung setzen](https://korap.ids-mannheim.de/?q=Bewegung%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp)                        |    8.11|  9.24| 149397.91|
|[in Brand setzen](https://korap.ids-mannheim.de/?q=Brand%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp)                              |    8.10|  9.33| 122427.05|
|[in Anführungszeichen setzen](https://korap.ids-mannheim.de/?q=Anf%c3%bchrungszeichen%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp) |    7.50| 11.96|  33959.99|
|[in Kraft setzen](https://korap.ids-mannheim.de/?q=Kraft%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp)                              |    6.88|  7.88|  77796.85|
|[in Marsch setzen](https://korap.ids-mannheim.de/?q=Marsch%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp)                            |    6.87|  9.27|  22041.63|
|[in Klammern setzen](https://korap.ids-mannheim.de/?q=Klammern%20focus%28in%20%5btt%2fp%3dNN%5d%20%7b%5btt%2fl%3dsetzen%5d%7d%29&ql=poliqarp)                        |    6.55| 10.08|  15643.27|

Collocation analyses can take a while, and comparing them across virtual corpora, as shown below, multiplies that. With the `cacheAs` parameter you can have the result stored in an RDS file of your choice, so that repeated calls – when re-knitting a document, for example – return the cached result immediately instead of querying the server again:

```r
KorAPConnection(verbose = TRUE) |> auth() |>
  collocationAnalysis("Ameisenplage", cacheAs = "ameisenplage-ca.rds")
```

`frequencyQuery`, `corpusStats`, `collocationScoreQuery` and `textMetadata` take the parameter as well, where it is less about time: the file keeps the numbers a text was written about, which KorAP would answer differently once the corpus has grown, and it lets the script run again without a server at all. A file is only reused for the call that produced it – a changed parameter, a different KorAP instance, or a version of RKorAPClient whose scores differ has it recomputed and overwritten, with a warning saying why. Another address of the same index, such as an SSH tunnel or a renamed host, is recognized by the index revision: the file is used, with a message naming both addresses.

Consider keeping such a file under version control next to the document that uses it, so that the analysis travels with the text. `cacheAsInfo()` reads back what produced it: parameters, KorAP instance, index revision and package version.

When a file is refused although you know it to be sound – one written by a development version that already had the current scores, say – `blessCacheAs("klima.rds")` vouches for it once and for good. And when there is no time to recompute anything at all, `withCachedResults({ ... })` takes the files as they are for the code inside it, with `mode = "offline"` refusing to query the server even for a file that is missing:

```r
withCachedResults(mode = "offline", {
  ca <- kco |> collocationAnalysis("Klima", cacheAs = "klima-ca.rds")
})
```

### Collocates in syntactic relations

With `leftContextSize = 0` and `rightContextSize = 0`, the collocates are not looked for next to the matches but are what the node query focuses on. Combined with dependency queries, this finds collocates in a syntactic relation, whatever their distance and order. For example, the verbs that take *Sinn* as their object, according to the spaCy annotation:

```r
KorAPConnection(verbose = TRUE) |> auth() |>
  collocationAnalysis(
    "focus(1: dependency(spacy/d=oa: Sinn, {1:[]}))",
    leftContextSize = 0,
    rightContextSize = 0,
    topCollocatesLimit = 20
  )
```

In the same way, `focus(1: dependency(spacy/d=oa: {1:[tt/p=NN]}, [tt/l=machen]))` finds the typical objects of *machen*. By default, the scores compare a relation with the corpus as a whole, so that words that are frequent objects of any verb score high with every verb. With `reference = "focus(1: dependency(spacy/d=oa: {1:[tt/p=NN]}, []))"`, they compare the objects of *machen* with the noun objects of all verbs instead, as word sketches do.

The results depend on the parser, and dependency queries take considerably longer than positional ones. Relation labels are decisions of the parser, too: requiring a label that already stands for what you want to find out, such as `cvc` (collocational verb construction) for light verb constructions, presupposes the result and misses the instances that the parser labels otherwise.

### Comparing collocates across virtual corpora (experimental)

If you pass a *named* vector of virtual corpora as `vc`, `collocationAnalysis` compares the collocates of the node between them and adds a set of comparison columns, labelled with the names you provided:

```r
library(RKorAPClient)
library(dplyr)

ca <- KorAPConnection(verbose = TRUE) |> auth() |>
  collocationAnalysis(
    "Klima",
    vc = c(Nullerjahre = "creationDate since 2000 & creationDate until 2009",
           Zehnerjahre = "creationDate since 2010 & creationDate until 2019"),
    leftContextSize = 1,
    rightContextSize = 1,
    exactFrequencies = FALSE,
    searchHitsSampleLimit = 2000,
    topCollocatesLimit = 20
  )

ca |>
  filter(label == "Zehnerjahre", !imputed) |>
  arrange(desc(delta_logDice)) |>
  select(collocate, logDice_Nullerjahre, logDice_Zehnerjahre, delta_logDice, winner_logDice)
```

Besides the usual association scores, the result then contains, for each score:

* `<score>_<label>` – the score of the collocate in the respective virtual corpus,
* `delta_<score>` and `max_delta_<score>` – the difference between the compared corpora,
* `winner_<score>` / `loser_<score>` – the label in which the collocate is most / least characteristic, each with a corresponding `_value` and `_webUIRequestUrl` column that links directly to the concordances in the KorAP web interface,
* `imputed`, `n_imputed` and `imputed_<label>` – markers for collocates that were attested in one of the compared corpora only.

Two properties are worth knowing when working with these columns:

* The result holds **one row per collocate and virtual corpus**, with the comparison columns repeated identically on each of them. Filter on `label`, as above, to get one row per collocate.
* Collocates that pass the `minOccur` and `topCollocatesLimit` thresholds in one virtual corpus but not in the other have no observed score for the latter. Such cells are imputed from a floor value, so their `delta_*` measures the distance to that floor rather than an attested difference. `filter(!imputed)` restricts the comparison to collocates attested everywhere, and `queryMissingScores = TRUE` retrieves the missing scores from the server instead.

Since the labels become part of the column names, plain syntactic names work best – a label starting with a digit, for instance, ends up prefixed with `X`. The names and semantics of the comparison columns are still experimental and may change without a deprecation cycle; `?collocationAnalysis` documents them in full, including how to read them.

### <a name="authorization"></a> Authorizing RKorAPClient applications to access restricted KWICs from copyrighted texts

In order to perform collocation analysis and other textual queries on corpus parts for which KWIC access requires a login, you need to authorize your application with an access token.

What a token buys is KWIC access, not the query itself. Frequencies are counted over the whole corpus either way, so `frequencyQuery()`, `corpusStats()` and `collocationScoreQuery()` need no authorization even on DeReKo – the very first example above queries it unauthorized. What an unauthorized application does not receive are the KWIC snippets of copyrighted texts, which is why `corpusQuery()` with `metadataOnly = FALSE` and `collocationAnalysis()`, which reads those snippets, do need one there.

Even that is a matter of the individual text's license rather than of the corpus: DeReKo's freely licensed parts, the Wikipedia corpora among them, hand out their snippets to anyone. Some instances are liberally licensed throughout and need no authorization at all – the German and English Wikipedia talk pages at <https://korap.ids-mannheim.de/instance/wiki> and <https://korap.ids-mannheim.de/instance/english>, both under a Creative Commons license, return KWIC snippets to a plain `KorAPConnection()`.

In the case of DeReKo, authorization can be done in three different ways.

#### 1. The latest and laziest way (available since RKorAPClient 1.0.0)

Authorize your RKorAPClient application via the usual OAuth browser flow *using the default application id* and the `auth` method:

```R
kco <- KorAPConnection() |> auth()
```

#### 2. The old way: Authorize your RKorAPClient application manually
(Required for headless operation, e.g. in batch scripts)

1. Log in into the [KorAP DeReKo instance](https://korap.ids-mannheim.de/)
1. Open the [KorAP OAuth settings](https://korap.ids-mannheim.de/settings/oauth#page-top)
1. If you have not yet registered a client application, or not the desired one, register one (it is sufficient to fill in the marked fields).
1. Click the intended client application name.
1. If you do not have any access tokens yet, click on the "Issue new token" button.
1. Copy one of your access tokens to you clipboard by clicking on the copy symbol ⎘ behind it.
1. In R/RStudio, paste the token into your KorAPConnection initialization, overwriting `<access token>` in the following example:

   ```R
   kco <- KorAPConnection(accessToken="<access token>")
   ```

The whole process is shown in this video:

https://user-images.githubusercontent.com/11092081/142769056-b389649b-eac4-435f-ac6d-1715474a5605.mp4

#### 3. The new way (available since RKorAPClient 1.0.0)

Authorize your RKorAPClient application via the usual OAuth browser flow, using *your own application id* and the `auth` method:

1. Follow steps 1-4 of the old way shown above.
2. Click on the copy symbol ⎘ behind the ID of your client application.
3. Paste your clipboard content overwriting `<application ID>` in the following example code:
   ```R
   kco <- KorAPConnection() |> auth(app_id = "<application ID>")
   ```

#### Storing and testing your authorized access

(Not recommended for the default application id, as it is not secure.)

You can also persist the access token for subsequent sessions with the `persistAccessToken` function:

```R
persistAccessToken(kco)
```

Afterwards a simple `kco <- KorAPConnection()` will retrieve the stored token. 
Piping the result through the `auth()` function `kco <- KorAPConnection() |> auth()` works and does nothing, in this case.

To use the access token for simple corpus queries, i.e. to make `corpusQuery` return KWIC snippets, the `metadataOnly` parameter must be set to `FALSE`, for example:

```R
corpusQuery(kco, "Ameisenplage", metadataOnly = FALSE) |> fetchAll()
```

should return KWIC snippets, if you have authorized your application successfully.

## Querying and fetching annotations

You can use complex annotation queries in all client functions just as in the KorAP web interface (see [KorAP Query Help](https://korap.ids-mannheim.de/doc/ql)). To fetch the annotations for all matches in a `KorAPQuery` object, use the `fetchAnnotations()` method:

```R
library(RKorAPClient)
kco <- KorAPConnection(verbose = TRUE) |> auth()
q <- corpusQuery(kco, "[marmot/p=ADJA] [tt/l=Ameisenplage & marmot/m=case:acc]", metadataOnly = FALSE) |>
  fetchAll() |>
  fetchAnnotations(foundry = "marmot")

View(cbind(q@collectedMatches[c("textSigle", "snippet")], 
           pos = q@collectedMatches$pos, 
           morph = q@collectedMatches$morph))
```

The annotations are stored in `q@collectedMatches$pos`, `q@collectedMatches$morph`, and `q@collectedMatches$lemma` (for foundries that contain lemma annotations, like `tt`, but not `marmot`).

Span annotations, such as named entities or direct speech, can be queried and fetched as well. Each further layer gets a column named after it, with the value of the span for each token it covers. Foundries that only annotate spans, like `qm`, should be combined with a token foundry.

In [DeReKo-KorAP-2026-III](https://korap.ids-mannheim.de/doc/corpus/releases) and DeLiKo@DNB, the Poliqarp query `<corenlp/ne=PER>` matches complete person-name spans, including names made up of several tokens. The following example uses a small sample of freely accessible Wikipedia texts in DeReKo and fetches the annotations for the first ten matches:

```R
dereko <- KorAPConnection()
sampleVC <- "corpusSigle = WPD17 & textSigle = /.*98721/ & availability = /CC.*/"
q <- corpusQuery(dereko, "<corenlp/ne=PER>", vc = sampleVC, metadataOnly = FALSE) |>
  fetchNext(maxFetch = 10) |>
  fetchAnnotations(foundry = c("tt", "corenlp"))

q |>
  slot("collectedMatches") |>
  dplyr::transmute(match = dplyr::row_number(), token = atokens$match, ne = ne$match) |>
  tidyr::unnest(c(token, ne))
```

The resulting tibble has one row per token and a `match` number identifying the original hit. Each token of the person name is labelled `PER`. To compare the frequencies of person and location names in the sample, use `frequencyQuery()`:

```R
frequencyQuery(dereko, c(Persons = "<corenlp/ne=PER>",
                         Locations = "<corenlp/ne=LOC>"), vc = sampleVC) |>
  ipm()
```

These frequencies count matching spans per million corpus tokens, with confidence intervals. No authorization is needed for frequency counts. For instances that require authorization to retrieve snippets, authorize the connection before fetching annotations.

Similarly, in [DeLiKo@DNB](https://korap.dnb.de), you can search for direct speech and retrieve annotations from several foundries:

```R
dnb <- KorAPConnection("https://korap.dnb.de")
sampleVC <- "pubDate in 2020 & textSigle = /.*05/"
q <- corpusQuery(dnb, "<qm/speech=direct>", vc = sampleVC, metadataOnly = FALSE) |>
  fetchNext(maxFetch = 10) |>
  fetchAnnotations(foundry = c("tt", "qm", "corenlp"))
q |>
  slot("collectedMatches") |>
  dplyr::transmute(match = dplyr::row_number(), token = atokens$match, speech = speech$match) |>
  tidyr::unnest(c(token, speech))
```

Small workflows you may find useful:

```r
# 1) Add TT (POS/lemma), then add MarMoT (morph) without overwriting
q <- corpusQuery(kco, "Ameisenplage", metadataOnly = FALSE) |>
  fetchAll() |>
  fetchAnnotations(foundry = "tt") |>
  fetchAnnotations(foundry = "marmot")  # keeps TT POS/lemma, adds morph

# 2) Force re-fetch to repair damaged annotations
q <- fetchAnnotations(q, foundry = "tt", overwrite = TRUE)
```

**Tip**: If you don't know any of the provided query languages or the tag sets, you can use KorAP's *query by example* (or rather *query by match*) feature by searching for a concrete example of the construction you are interested in, and then constructing your complex annotation query by just clicking on the entries in the tokens annotations of the query results, as demonstrated in this [video](https://corpora.ids-mannheim.de/slides/2024-04-24-Current-Challenges/autant-que-je-sache.mp4) (see also Diewald/Barbu Mititelu/Kupietz 2019).

## Demos

More elaborate R scripts demonstrating the use of the package can be found in the [demo](demo) folder.

## Installation

### Install R and RStudio

1. Install latest R version for your OS, following the instructions from [CRAN](https://cran.r-project.org/bin/)
2. Download and install latest RStudio Desktop from [RStudio downloads](https://www.rstudio.com/products/rstudio/download/#download)


### Install the RKorAPClient package

#### Linux only: Install system dependencies

```bash
# Debian, Ubuntu, ...
sudo apt -f install # install possibly missing RStudio dependencies
sudo apt install r-base-dev r-cran-rcpp r-cran-cpp11 libcurl4-openssl-dev libxml2-dev libsecret-1-dev libfontconfig1-dev libssl-dev

# Fedora, CentOS, RHEL, Rocky Linux, AlmaLinux, ...
sudo dnf install R-devel libcurl-devel openssl-devel libxml2-devel libsecret-devel fontconfig-devel

# Arch Linux
pacman -S base-devel gcc-fortran libsodium curl
```

#### In RStudio

Start RStudio and click on *Install Packages…* in the *Tools* menu. Enter *RKorAPClient* in the *Packages* input field and click on the *Install* button (keeping *Install Dependencies* checked).

[![Installation of RKorAPClient package in RStudio](https://korap.github.io/RKorAPClient/man/figures/RKorAPClient-RStudio-install.png)<!-- -->](https://korap.github.io/RKorAPClient/man/figures/RKorAPClient-RStudio-install.mp4)

If the installation fails for some reason, you might need to update your installed R packages first (Tools -> Check for Package Updates, Select All, Install Updates).


#### Or from the command line

Start R, then install RKorAPClient from CRAN (or development version from GitHub or KorAP's gerrit server).

##### CRAN version:

```r
install.packages("RKorAPClient")
```

##### Development version:

```r
remotes::install_github("KorAP/RKorAPClient")
```

## Full installation videos

## Mac

https://user-images.githubusercontent.com/11092081/142773435-ea7ef92a-7ea4-4c6d-a252-950e486352f2.mp4

## Ubuntu

https://user-images.githubusercontent.com/11092081/142772382-1354b8db-551f-48de-a416-4fd59267662d.mp4

## Development and License
### RKorAPClient

**Authors**: [Marc Kupietz](https://www.ids-mannheim.de/digspra/personal/kupietz/), [Nils Diewald](https://www.ids-mannheim.de/digspra/personal/diewald/)

**Contributors**: [Tim Feldmüller](https://github.com/feldmueller)

Copyright (c) 2026, [Leibniz Institute for the German Language](http://www.ids-mannheim.de/), Mannheim, Germany

This package is developed as part of the [KorAP](http://korap.ids-mannheim.de/)
Corpus Analysis Platform at the Leibniz Institute for German Language
([IDS](http://www.ids-mannheim.de/)).

It is published under the
[BSD-2 License](LICENSE.md).

### Further Affected Licenses and Terms of Services

#### Bundled Assets

The KorAP logo was designed by Norbert Cußler-Volz and
is released under the terms of the Creative Commons
License BY-NC-ND 4.0.

#### highcharter and Highcharts

RKorAPClient's interactive plotting helpers use the
[highcharter package](https://cran.r-project.org/package=highcharter). Its R wrapper
is distributed under the [MIT license](https://cran.r-project.org/web/licenses/MIT)
([copyright notice](https://github.com/jbkunst/highcharter/blob/main/LICENSE)).
The charts use the bundled Highcharts JavaScript library, including when viewed
locally, which is subject to separate Highsoft licensing terms.

Please review Highsoft's terms for
[personal and educational use](https://shop.highcharts.com/license-eula) and
[commercial use](https://shop.highcharts.com/license) to determine which terms
cover your use. RKorAPClient's license does not grant a license for Highcharts.
If you are not sure, use the `ec_` functions instead.

#### echarts4r and Apache ECharts

The `ec_` functions use the [echarts4r package](https://cran.r-project.org/package=echarts4r)
and the Apache ECharts JavaScript library bundled with it. Both are distributed under the
[Apache License 2.0](https://www.apache.org/licenses/LICENSE-2.0), which also permits
commercial use.

### Accessed API Services

By using RKorAPClient you agree to the respective terms of use of the accessed KorAP API services which will be printed upon opening a connection (`KorAPConnection(...`).

## Contributions

Contributions are very welcome!

Your contributions should ideally be committed via our [Gerrit server](https://korap.ids-mannheim.de/gerrit/)
to facilitate reviewing (see [Gerrit Code Review - A Quick Introduction](https://korap.ids-mannheim.de/gerrit/Documentation/intro-quick.html)
if you are not familiar with Gerrit). However, we are also happy to accept comments and pull requests
via GitHub.

Please note that unless you explicitly state otherwise any
contribution intentionally submitted for inclusion into this software shall –
as this software itself – be under the [BSD-2 License](LICENSE.md).

Part of the test suite prompts current LLMs with this Readme and checks that the code they write from it uses the package correctly, so that a gap in the documentation shows up as a failing test – see Kupietz et al. (2026) on the approach. These tests run only when `RKORAP_LLM_MODELS` explicitly selects models (or `default`) and the corresponding API keys are available. See [the test-suite guide](tests/README.md) for details.

## References

- Diewald, Nils/Barbu Mititelu, Verginica/Kupietz, Marc (2019): The KorAP user interface. Accessing CoRoLa via KorAP. In: On design, creation and use of the Reference Corpus of Contemporary Romanian and its analysis tools. CoRoLa, KorAP, DRuKoLA and EuReCo. Edited by Ruxandra Cosma/Marc Kupietz, 64(3). <https://nbn-resolving.org/urn:nbn:de:bsz:mh39-93866>.

* Kupietz, Marc / Diewald, Nils / Margaretha, Eliza (2020): [RKorAPClient: An R Package for Accessing the German Reference Corpus DeReKo via KorAP](https://aclanthology.org/2020.lrec-1.867/). In: Proceedings of the 12th Language Resources and Evaluation Conference (LREC 2020). Marseille: European Language Resources Association (ELRA), pp. 7015–7021.

* Kupietz, Marc/Diewald, Nils/Margaretha, Eliza (2022): Building paths to corpus data: A multi-level least effort and maximum return approach. In: Fišer, Darja/Witt, Andreas (eds.): CLARIN. The Infrastructure for Language Resources. Berlin: deGruyter, pp. 163–189. <https://doi.org/10.1515/9783110767377-007>.

* Kupietz, Marc / Feldmüller, Tim / Konieczny, Lars / Lang, Christian (2026): [LLMs als Chance für die Linguistik](https://nbn-resolving.org/urn:nbn:de:bsz:mh39-138499). In: *Deutsche Sprache* 2026(2), 197–204. <https://doi.org/10.37307/j.1868-775X.2026.02.08>.
