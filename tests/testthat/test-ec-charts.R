ecSpec <- function(e) e$jsHooks$render[[1]]$data

ecYearData <- function(queries = c("one", "two"), years = 2001:2004) {
  d <- expand.grid(year = years, query = queries, stringsAsFactors = FALSE)
  d$vc <- paste("pubDate in", d$year)
  d$totalResults <- seq_len(nrow(d)) * 10
  d$total <- 1e6
  d$webUIRequestUrl <- paste0("https://example.invalid/?row=", seq_len(nrow(d)))
  suppressWarnings(ci(d))
}

ecBarData <- function(queries = c("Berlin", "Paris"), corpora = c("A", "B")) {
  d <- expand.grid(query = queries, vc = corpora, stringsAsFactors = FALSE)
  d$totalResults <- c(1, 40, 30, 400)[seq_len(nrow(d))]
  d$total <- c(1e7, 1e6, 1e6, 1e6)[seq_len(nrow(d))]
  d$webUIRequestUrl <- paste0("https://example.invalid/?row=", seq_len(nrow(d)))
  suppressWarnings(ci(d))
}

ecDispersionData <- function(labels = c("star", "colon"), parts = c("a", "b", "c")) {
  tibble::tibble(query = labels, variant = labels, partition = "source", estimated = FALSE,
    sampling = rep(list(list(inclusionProbability = 1)), length(labels)),
    distribution = rep(list(data.frame(part = parts, vc = parts, tokens = c(500, 300, 200),
      frequency = c(5, 3, 2), observed = c(5, 3, 2),
      webUIRequestUrl = paste0("https://example.invalid/?part=", 1:3))), length(labels)))
}

test_that("ECharts plots show the values, intervals, links and texts of the Highcharts plots", {
  skip_if_not_installed("echarts4r", minimum_version = "0.6.0")
  compare <- function(ec, hc, fields) {
    series <- Filter(function(s) is.null(s$linkedTo), hc$x$hc_opts$series)
    expect_equal(vapply(ec[seq_along(series)], `[[`, "", "name"), vapply(series, `[[`, "", "name"))
    for (i in seq_along(series)) for (field in fields) {
      expect_equal(lapply(ec[[i]]$data, function(p) p$korap[[field]]),
        lapply(series[[i]]$data, `[[`, field), info = paste(i, field))
    }
    for (i in seq_along(series)) expect_equal(lapply(ec[[i]]$data, `[[`, "webUIRequestUrl"),
      lapply(series[[i]]$data, `[[`, "webUIRequestUrl"))
  }
  frequency <- c("y", "count", "total", "confLow", "confHigh", "korapTooltipName", "korapTooltipUnit")
  for (alternatives in c(TRUE, FALSE)) {
    d <- ecYearData(); d$as.alternatives <- alternatives
    compare(ecSpec(ec_freq_by_year_ci(d))$option$series, hc_freq_by_year_ci(d), setdiff(frequency, "y"))
    expect_equal(lapply(ecSpec(ec_freq_by_year_ci(d))$option$series[[1]]$data, function(p) p$korap$y),
      lapply(hc_freq_by_year_ci(d)$x$hc_opts$series[[1]]$data, `[[`, "y"))
    b <- ecBarData(); b$as.alternatives <- alternatives
    compare(ecSpec(ec_freq_bar_ci(b))$option$series, hc_freq_bar_ci(b), frequency)
    expect_equal(ecSpec(ec_freq_bar_ci(b))$option$series[[3]]$data[[2]][[2]],
      b$conf.low[3] * if (alternatives) 100 else 1e6)
  }
  compare(ecSpec(ec_dispersion(ecDispersionData(), top = 1))$option$series, hc_dispersion(ecDispersionData(), top = 1),
    c("y", "frequency", "tokens", "perMillion"))
})

test_that("ECharts plots apply the same checks and honour showCI and the logarithmic axis", {
  skip_if_not_installed("echarts4r", minimum_version = "0.6.0")
  d <- ecBarData()
  expect_error(ec_freq_bar_ci(ipm(d)), "do not call ipm")
  expect_error(ec_freq_bar_ci(d, data = 1), "managed by ec_freq_bar_ci")
  expect_error(ec_freq_by_year_ci(ecYearData(), stack = "x"), "managed by ec_freq_by_year_ci")
  expect_error(ec_freq_by_year_ci(transform(ecYearData(), year = year + .5)), "whole calendar years")
  expect_error(ec_dispersion(ecDispersionData(), top = 0), "top must be")
  bare <- d[setdiff(names(d), c("conf.low", "conf.high"))]
  expect_length(ecSpec(ec_freq_bar_ci(bare, showCI = FALSE))$option$series, 2)
  expect_length(ecSpec(ec_freq_bar_ci(d))$option$series, 4)
  expect_length(ecSpec(ec_freq_by_year_ci(ecYearData()))$option$series, 6)
  expect_length(ecSpec(ec_freq_by_year_ci(ecYearData(), showCI = FALSE))$option$series, 2)
  base <- ecSpec(ec_freq_bar_ci(d, log = TRUE))$option$xAxis$startValue
  expect_true(base < min(d$conf.low[d$conf.low > 0]) * 1e6)
  expect_identical(ecSpec(ec_freq_bar_ci(d, horizontal = FALSE))$option$xAxis$type, "category")
  expect_identical(ecSpec(ec_freq_bar_ci(d, barGap = "50%"))$option$series[[1]]$barGap, "50%")
})

ecBoxData <- function(query = "q") {
  d <- expand.grid(i = 1:9, query = query, label = c("A", "B"), stringsAsFactors = FALSE)
  d$f <- ifelse(d$i == 9, 100, d$i) * ifelse(d$label == "A", 1, 2)
  d$title <- paste("Title", d$i)
  d$webUIRequestUrl <- paste0("https://example.invalid/?row=", seq_len(nrow(d)))
  d
}

test_that("box plots show quartiles, whiskers and linked outliers", {
  skip_if_not_installed("echarts4r", minimum_version = "0.6.0")
  d <- ecBoxData(c("one", "two"))
  spec <- ecSpec(ec_boxplot(d, f, label, pointLabel = title, facet = query))
  expect_length(spec$option$series, 2)
  expect_length(spec$option$grid, 2)
  data <- spec$option$series[[1]]$data
  expect_length(data, 4) # two boxes, an outlier each
  expect_equal(unlist(data[[2]]$value), c(1, boxplot.stats(d$f[d$label == "B" & d$query == "one"])$stats, 0))
  expect_equal(unlist(data[[4]]$value), c(1, rep(200, 5), 1))
  expect_identical(data[[4]]$name, "Title 9")
  expect_identical(data[[4]]$webUIRequestUrl, d$webUIRequestUrl[d$f == 200 & d$query == "one"])
  expect_equal(vapply(spec$option$title[-(1:2)], `[[`, "", "text"), c("one", "two"))

  grouped <- ecSpec(ec_boxplot(d, f, query, group = label, outliers = FALSE))
  expect_equal(vapply(grouped$option$series, `[[`, "", "name"), c("A", "B"))
  expect_equal(grouped$locale$hidden, 4)
  expect_length(grouped$option$series[[1]]$data, 2)
  # expressions and factor levels
  d$label <- factor(d$label, c("B", "A"))
  expect_equal(ecSpec(ec_boxplot(d, f * 1e6, label, horizontal = TRUE))$option$yAxis[[1]]$data, list("B", "A"))
  expect_equal(ecSpec(ec_boxplot(d, f * 1e6))$option$series[[1]]$data[[1]]$korap$stats[[1]], 1e6)
  expect_length(ecSpec(ec_boxplot(d[1, ], f))$option$series[[1]]$data, 1)

  d$f[1] <- NA
  expect_warning(ec_boxplot(d, f, label), "1 missing")
  expect_error(suppressWarnings(ec_boxplot(transform(d, f = NA_real_), f)), "other than NA")
  expect_error(ec_boxplot(d, title), "numeric")
  expect_error(ec_boxplot(ecBoxData(), f, "query"), "category must be a column name without quotes: query")
  expect_error(ec_boxplot(ecBoxData(), f, unit = NA), "single strings")
  unitOf <- function(...) ecSpec(ec_boxplot(ecBoxData(), f, ylabel = "IPM", ...))$option$series[[1]]$data[[1]]$korap$korapTooltipUnit
  expect_identical(c(unitOf(), unitOf(unit = "")), c("IPM", ""))
  expect_error(ec_boxplot(transform(ecBoxData(), f = Inf), f), "finite")
  expect_error(ec_boxplot(transform(ecBoxData(), label = NA), f, label), "must not be missing")
  expect_error(ec_boxplot(ecBoxData(), f, outliers = NA), "TRUE or FALSE")
})

test_that("query expressions and metadata are passed as data and not as chart options", {
  skip_if_not_installed("echarts4r", minimum_version = "0.6.0")
  for (e in list(ec_freq_by_year_ci(ecYearData("window.HACKED=1")), ec_freq_bar_ci(ecBarData("window.HACKED=1")),
      ec_dispersion(ecDispersionData("window.HACKED=1")),
      ec_boxplot(ecBoxData("window.HACKED=1"), f, query, facet = query, pointLabel = query))) {
    expect_length(e$x$opts, 0)
    expect_match(as.character(htmlwidgets:::toJSON(e$jsHooks)), "window.HACKED=1", fixed = TRUE)
  }
})

test_that("personal ECharts themes can be a name, a list or a JSON file", {
  skip_if_not_installed("echarts4r", minimum_version = "0.6.0")
  d <- ecBarData()
  expect_identical(ec_freq_bar_ci(d)$x$theme, "")
  rlang::local_options(rkorap.echarts.theme = "dark")
  expect_identical(ec_freq_bar_ci(d)$x$theme, "dark")
  options(rkorap.echarts.theme = list(color = "#003366", backgroundColor = "#FBF7EE"))
  theme <- ec_freq_bar_ci(d)$x$customTheme
  expect_identical(jsonlite::fromJSON(theme, simplifyVector = FALSE)$color, list("#003366"))
  file <- withr::local_tempfile(fileext = ".json", lines = theme)
  options(rkorap.echarts.theme = file)
  expect_identical(jsonlite::fromJSON(ec_freq_bar_ci(d)$x$customTheme)$backgroundColor, "#FBF7EE")
  project <- withr::local_tempfile(fileext = ".json", lines = '{"version": 1, "themeName": "a", "theme": {"seriesCnt": 4}}')
  options(rkorap.echarts.theme = project)
  expect_error(ec_freq_bar_ci(d), "theme builder project")
  options(rkorap.echarts.theme = 1)
  expect_error(ec_freq_bar_ci(d), "rkorap.echarts.theme must be")
})

test_that("rendered ECharts plots are safe, localized, clickable and switchable", {
  skip_if_not(identical(Sys.getenv("RKORAP_BROWSER_TESTS"), "true"),
    "Set RKORAP_BROWSER_TESTS=true to run headless browser regressions")
  skip_if_not_installed("echarts4r", minimum_version = "0.6.0")
  skip_if_not_installed("chromote")
  skip_if(is.null(chromote::find_chrome()), "Chrome or Chromium is required")
  directory <- withr::local_tempdir()
  browser <- chromote::Chromote$new()
  on.exit(browser$close(), add = TRUE)
  session <- browser$new_session(width = 900, height = 600)
  evaluate <- function(expression) {
    result <- session$Runtime$evaluate(expression, returnByValue = TRUE, awaitPromise = TRUE)
    expect_null(result$exceptionDetails, info = paste(expression,
      result$exceptionDetails$exception$description))
    result$result$value
  }
  render <- function(...) {
    file <- tempfile("chart-", tmpdir = directory, fileext = ".html")
    htmltools::save_html(htmltools::tagList(...), file, libdir = "lib")
    session$Page$navigate(paste0("file://", utils::URLencode(normalizePath(file))))
    expect_true(evaluate("new Promise((resolve, reject) => {
      const deadline = Date.now() + 10000;
      (function check() {
        const all = window.echarts ? [...document.querySelectorAll('.echarts4r')] : [];
        const charts = all.map(el => echarts.getInstanceByDom(el));
        if (charts.length && charts.every(c => c && c.getOption() && c.getOption().series.length)) {
          window.charts = charts; window.c = charts[0]; window.opened = [];
          window.open = (url, target) => { window.opened.push([url, target]); return { focus() {} }; };
          setTimeout(() => resolve(true), 1200);
        } else if (Date.now() > deadline) reject(new Error('Chart did not render'));
        else setTimeout(check, 25);
      })();
    })"))
  }
  move <- function(at) {
    session$Input$dispatchMouseEvent(type = "mouseMoved", x = at[[1]], y = at[[2]])
    Sys.sleep(.4)
  }
  click <- function(at) {
    move(at)
    for (type in c("mousePressed", "mouseReleased"))
      session$Input$dispatchMouseEvent(type = type, x = at[[1]], y = at[[2]], button = "left", clickCount = 1)
    Sys.sleep(.6)
  }
  # Position in the page, not only in the chart.
  pixel <- function(series, value, chart = 0) evaluate(sprintf("(() => { const c = charts[%d];
    const p = c.convertToPixel({seriesIndex: %d}, %s), b = c.getDom().getBoundingClientRect();
    return [p[0] + b.left, p[1] + b.top]; })()", chart, series, value))
  tooltip <- function() evaluate("[...document.querySelectorAll('.echarts4r > div')].map(d => d.innerText).join('|')")
  options <- function(x) evaluate(sprintf("JSON.stringify(%s)", x))
  selected <- function() unlist(jsonlite::fromJSON(options("c.getOption().legend[0].selected")))
  axisTexts <- function() unlist(evaluate("[...document.querySelectorAll('.echarts4r svg text')].map(t => t.textContent)"))
  countZoomEvents <- function() evaluate("window.zoomEvents = 0; c.on('datazoom', () => zoomEvents++); 1")
  zoomYears <- function() unlist(evaluate("(() => { let result; c.getModel().eachComponent('dataZoom', z => {
    z.eachTargetAxis((dim, index) => { if (dim === 'x' && index === 0) result = z.getValueRange('x', 0)
      .map(v => { const d = new Date(v); return [d.getFullYear(), d.getMonth(), d.getDate()].join('-'); }); });
    }); return result; })()"))

  rlang::local_options(rkorap.chart.language = "de")
  evil <- c("window.HACKED=1", "<img src=x onerror=\"window.XSS=1\">")
  years <- ecYearData(evil)
  years[years$year == 2003, c("f", "conf.low", "conf.high")] <- NA
  render(ec_freq_by_year_ci(years, smooth = TRUE))
  at <- pixel(0, "['2002-01-01', c.getOption().series[0].data[1].value[1]]")
  move(at)
  shown <- tooltip()
  expect_match(shown, "2002", fixed = TRUE)
  expect_match(shown, "Relative Häufigkeit", fixed = TRUE)
  expect_match(shown, "<img src=x", fixed = TRUE)
  expect_equal(evaluate("document.querySelectorAll('.echarts4r img').length"), 0)
  click(at)
  expect_identical(options("opened"), '[["https://example.invalid/?row=2","korap"]]')
  expect_identical(evaluate("String(window.HACKED) + String(window.XSS)"), "undefinedundefined")
  # Sharp when zoomed: vector graphics only, on the page and as a saved image.
  expect_equal(evaluate("document.querySelectorAll('.echarts4r canvas').length"), 0)
  expect_match(evaluate("[...document.querySelectorAll('.echarts4r svg text')].map(t => t.textContent).join('|')"), "2002", fixed = TRUE)
  saved <- evaluate("decodeURIComponent(c.getDataURL({type: 'svg'}))")
  expect_match(saved, "&lt;img src=x", fixed = TRUE)
  expect_false(grepl("<img|<image", saved))
  # The gap breaks curve and band; the years are not added up by the stacked band.
  expect_identical(evaluate("c.getOption().series[0].data[2].value[1]"), "-")
  expect_identical(evaluate("c.getOption().series[2].data[2].value[1]"), "-")
  expect_true(evaluate("c.getModel().getComponent('xAxis').axis.scale.getExtent()[1] < new Date('2005-01-01').getTime()"))
  expect_identical(evaluate("c.getVisual({seriesIndex: 1}, 'color')"), "#FF7F0E")
  expect_identical(evaluate("c.getVisual({seriesIndex: 5}, 'color')"), "#FF7F0E")

  # The legend is below the axis labels and within the chart.
  room <- "(() => { const m = c.getModel(), g = c.getViewOfComponentModel(m.getComponent('legend')).group;
    const r = g.getBoundingRect().clone(); r.applyTransform(g.getComputedTransform());
    const plot = m.getComponent('grid').coordinateSystem.getRect();
    return [r.y - plot.y - plot.height, c.getHeight() - r.y - r.height]; })()"
  expect_true(all(unlist(evaluate(room)) > c(18, 0)))

  # Real clicks on the buttons next to the legend.
  button <- function(text) evaluate(sprintf("(() => {
    let found; c.getZr().storage.traverse(function (el) {
      if (el.style && el.style.text === '%s') { const r = el.getBoundingRect().clone(); r.applyTransform(el.transform || [1,0,0,1,0,0]); found = r; } });
    const b = c.getDom().getBoundingClientRect();
    return [b.left + found.x + found.width / 2, b.top + found.y + found.height / 2]; })()", text))
  click(button("Keine"))
  expect_identical(unname(selected()), c(FALSE, FALSE))
  click(button("Keine"))
  expect_identical(unname(selected()), c(FALSE, FALSE))
  click(button("Alle"))
  expect_identical(unname(selected()), c(TRUE, TRUE))
  evaluate(sprintf("c.dispatchAction({type: 'legendUnSelect', name: '%s'}); 1", evil[1]))
  Sys.sleep(.6)
  click(button("Keine"))
  expect_identical(unname(selected()), c(FALSE, FALSE))

  # A timeline for the values has its own room right of the plot, and a zoomed
  # value axis leaves its ends unlabelled where they fall between steps.
  render(ec_freq_by_year_ci(years) |> echarts4r::e_datazoom(y_index = 0, type = "slider"))
  expect_true(evaluate("(() => { const m = c.getModel(), r = c.getViewOfComponentModel(m.getComponent('dataZoom')).group;
    const b = r.getBoundingRect().clone(); b.applyTransform(r.getComputedTransform());
    const plot = m.getComponent('grid').coordinateSystem.getRect();
    return b.x > plot.x + plot.width; })()"))
  evaluate("c.dispatchAction({type: 'dataZoom', dataZoomIndex: 0, start: 13, end: 87}); 1")
  Sys.sleep(.6)
  ends <- evaluate("(() => { const s = c.getModel().getComponent('yAxis', 0).axis.scale, e = s.getExtent();
    const f = c.getOption().yAxis[0].axisLabel.formatter;
    const interval = typeof s.getInterval === 'function' ? s.getInterval() : s.getConfig().interval;
    return [e[0] / interval % 1 !== 0, e[1] / interval % 1 !== 0, f(e[0]), f(e[1])]; })()")
  expect_identical(ends, list(TRUE, TRUE, "", ""))

  # The credits have a line of their own below the legend, and can be hidden.
  credits <- "[...document.querySelectorAll('.echarts4r svg text')].map(t => t.textContent)"
  render(ec_freq_by_year_ci(years))
  expect_true("KorAP R Client Package" %in% unlist(evaluate(credits)))
  expect_true(evaluate("(() => { const box = i => { const g = c.getViewOfComponentModel(c.getModel().getComponent(...i)).group,
    r = g.getBoundingRect().clone(); r.applyTransform(g.getComputedTransform()); return r; };
    const credit = box(['title', c.getOption().title.length - 1]), legend = box(['legend']);
    return credit.y >= legend.y + legend.height - 3; })()"))
  render(ec_freq_by_year_ci(years) |> ec_credits(enabled = FALSE))
  expect_false("KorAP R Client Package" %in% unlist(evaluate(credits)))

  # The image saved with the toolbox button has no All and None buttons; the page keeps them.
  render(ec_freq_by_year_ci(years))
  evaluate("HTMLAnchorElement.prototype.dispatchEvent = function () { window.saved = this.href; return true; }; 1")
  click(evaluate("(() => { const g = c.getViewOfComponentModel(c.getModel().getComponent('toolbox')).group,
    r = g.getBoundingRect().clone(), b = c.getDom().getBoundingClientRect(); r.applyTransform(g.getComputedTransform());
    return [b.left + r.x + r.width / 2, b.top + r.y + r.height / 2]; })()"))
  saved <- utils::URLdecode(evaluate("window.saved"))
  expect_true(grepl("KorAP R Client Package", saved, fixed = TRUE))
  expect_false(grepl(">Keine<", saved, fixed = TRUE))
  expect_true("Keine" %in% unlist(evaluate(credits)))

  # Years are labelled at regular steps, without an extra label at the end of the axis.
  render(ec_freq_by_year_ci(ecYearData(years = 1980:2025)))
  expect_true("2020" %in% axisTexts())
  expect_false("2025" %in% axisTexts())
  expect_true("Jahr" %in% axisTexts())
  # Both endpoints are regular ticks on a one-year interval.
  render(ec_freq_by_year_ci(ecYearData(years = 2023:2024)))
  expect_true(all(c("2023", "2024") %in% axisTexts()))
  # Explicit axis options still win.
  render(ec_freq_by_year_ci(ecYearData(years = 2023:2024)) |>
    echarts4r::e_x_axis(name = "Publication year", axisLabel = list(showMaxLabel = FALSE)))
  expect_true("Publication year" %in% axisTexts())
  expect_false("2024" %in% axisTexts())

  # A timeline has its own room below the axis labels and above the legend.
  render(ec_freq_by_year_ci(years) |> echarts4r::e_datazoom(start = 25, end = 75) |>
    echarts4r::e_toolbox_feature())
  timeline <- "(() => { const m = c.getModel(), r = c.getViewOfComponentModel(m.getComponent('dataZoom')).group;
    const b = r.getBoundingRect().clone(); b.applyTransform(r.getComputedTransform());
    const l = c.getViewOfComponentModel(m.getComponent('legend')).group;
    const t = l.getBoundingRect().clone(); t.applyTransform(l.getComputedTransform());
    const plot = m.getComponent('grid').coordinateSystem.getRect();
    return [b.y - plot.y - plot.height, t.y - b.y - b.height]; })()"
  expect_true(all(unlist(evaluate(timeline)) > c(18, -3)), info = paste(evaluate(timeline), collapse = " "))
  evaluate("c.dispatchAction({type: 'dataZoom', start: 0, end: 10}); c.dispatchAction({type: 'restore'}); 1")
  Sys.sleep(.6)
  expect_identical(options("c.getOption().dataZoom.map(z => [z.start, z.end])"), "[[25,75]]")
  # A period that ends within a year moves to whole years.
  evaluate("c.dispatchAction({type: 'dataZoom', dataZoomIndex: 0, start: 10, end: 60}); 1")
  Sys.sleep(.8)
  expect_identical(unlist(evaluate("(z => [z.startValue, z.endValue].map(v => { const d = new Date(v);
    return [d.getFullYear(), d.getMonth(), d.getDate()].join('-'); }))(c.getOption().dataZoom[0])")),
    c("2001-0-1", "2003-0-1"))
  evaluate("c.dispatchAction({type: 'restore'}); 1")
  Sys.sleep(.6)
  # Zooming keeps the intervals, which are stacked.
  expect_identical(unlist(evaluate("[c.getOption().dataZoom[0].filterMode, c.getOption().toolbox[0].feature.dataZoom.filterMode]")),
    c("none", "none"))
  expect_identical(evaluate("c.getOption().toolbox[0].feature.saveAsImage.name"),
    "KorAP-window-HACKED-1-img-src-x-onerror-window-XSS-1")
  # Buttons that work only, and one that shows the years with their intervals as text.
  expect_false(evaluate("'brush' in c.getOption().toolbox[0].feature"))
  shown <- strsplit(evaluate("c.getOption().toolbox[0].feature.dataView.optionToContent().value"), "\n")[[1]]
  expect_length(shown, nrow(years) + 1L)
  expect_match(shown[1], "^Jahr\tKurve\tRelative Häufigkeit")
  expect_identical(lengths(strsplit(shown[1:2], "\t")), c(7L, 7L))
  expect_true(evaluate("c.getOption().toolbox[0].feature.dataView.readOnly"))

  # A narrow selection at the right edge expands inwards, once, to a whole year.
  countZoomEvents()
  evaluate("c.dispatchAction({type: 'dataZoom', dataZoomIndex: 0, start: 90, end: 95}); 1")
  Sys.sleep(.9)
  expect_identical(zoomYears(), c("2003-0-1", "2004-0-1"))
  expect_true(all(c("2003", "2004") %in% axisTexts()))
  expect_equal(evaluate("zoomEvents"), 2)

  # A value-only zoom must not snap the initial fractional time window.
  render(ec_freq_by_year_ci(ecYearData()) |> echarts4r::e_datazoom(start = 25, end = 75) |>
    echarts4r::e_datazoom(y_index = 0))
  evaluate("c.dispatchAction({type: 'dataZoom', dataZoomIndex: 1, start: 20, end: 80}); 1")
  Sys.sleep(.8)
  expect_identical(options("c.getOption().dataZoom.map(z => [z.start, z.end])"), "[[25,75],[20,80]]")

  # A whole-year range may be impossible. Leave the zoom alone instead of
  # repeatedly dispatching actions that ECharts has to clamp.
  render(ec_freq_by_year_ci(ecYearData(years = 2023)) |> echarts4r::e_datazoom(toolbox = FALSE))
  countZoomEvents()
  evaluate("c.dispatchAction({type: 'dataZoom', dataZoomIndex: 0, start: 10, end: 30}); 1")
  Sys.sleep(1.1)
  expect_equal(evaluate("zoomEvents"), 1)
  expect_identical(options("c.getOption().dataZoom.map(z => [z.start, z.end])"), "[[10,30]]")
  render(ec_freq_by_year_ci(ecYearData()) |>
    echarts4r::e_datazoom(start = 20, end = 30, maxSpan = 10, toolbox = FALSE))
  countZoomEvents()
  evaluate("c.dispatchAction({type: 'dataZoom', dataZoomIndex: 0, start: 40, end: 50}); 1")
  Sys.sleep(1.1)
  expect_equal(evaluate("zoomEvents"), 1)
  expect_identical(options("c.getOption().dataZoom.map(z => [z.start, z.end])"), "[[40,50]]")

  # The toolbox alone has internal zoom components even without a visible slider.
  render(ec_freq_by_year_ci(ecYearData()) |> echarts4r::e_toolbox_feature("dataZoom"))
  evaluate("(() => { let x; c.getModel().eachComponent('dataZoom', z => {
    z.eachTargetAxis((dim, index) => { if (dim === 'x' && index === 0) x = z.componentIndex; }); });
    c.dispatchAction({type:'dataZoom', dataZoomIndex:x, start:10, end:60}); return 1; })()")
  Sys.sleep(.8)
  expect_identical(zoomYears(), c("2001-0-1", "2003-0-1"))

  # Each whisker keeps to its own bar, in both orientations and with a hidden group.
  rlang::local_options(rkorap.chart.language = "en")
  for (horizontal in c(TRUE, FALSE)) for (hidden in c(FALSE, TRUE)) {
    render(ec_freq_bar_ci(ecBarData(), horizontal = horizontal))
    if (hidden) { evaluate("c.dispatchAction({type: 'legendUnSelect', name: 'Berlin'}); 1"); Sys.sleep(1.2) }
    offsets <- evaluate(sprintf("(() => {
      const bar = [], whisker = [], across = %s ? 'y' : 'x', size = %s ? 'height' : 'width';
      c.getModel().eachSeries(function (s) {
        const data = s.getData(); if (!data.count() || c.isDisposed()) return;
        data.eachItemGraphicEl(function (el) {
          const r = el.getBoundingRect().clone();
          (s.subType === 'bar' ? bar : whisker).push(r[across] + r[size] / 2);
        });
      });
      return [bar, whisker]; })()", tolower(horizontal), tolower(horizontal)))
    expect_length(offsets[[1]], if (hidden) 2 else 4)
    expect_equal(sort(unlist(offsets[[1]])), sort(unlist(offsets[[2]])), tolerance = 1e-2)
  }
  # Values below 1 on a logarithmic axis start at the axis, too.
  render(ec_freq_bar_ci(ecBarData(), log = TRUE))
  # Axis labels and title, legend and caption follow each other.
  expect_true(all(unlist(evaluate(room)) > c(40, 18)))
  expect_true("0.001" %in% axisTexts())
  starts <- unlist(evaluate("(() => { const x = []; c.getModel().getSeriesByIndex(0).getData().eachItemGraphicEl(el => {
    const r = el.getBoundingRect(); x.push(Math.round(Math.min(r.x, r.x + r.width))); }); return x; })()"))
  expect_length(unique(starts), 1)

  # Explicit limits on an unzoomed linear value axis are not zoom artefacts.
  render(ec_boxplot(data.frame(f = seq(-10, 10, length.out = 20)), f) |>
    echarts4r::e_y_axis(min = -6.5, max = 8.5))
  expect_true(all(c("-6.5", "8.5") %in% axisTexts()))

  # Boxes of the same category are next to each other, in both orientations and with a hidden group.
  for (horizontal in c(TRUE, FALSE)) for (hidden in c(FALSE, TRUE)) {
    render(ec_boxplot(ecBoxData(c("one", "two")), f, query, group = label, horizontal = horizontal, outliers = FALSE))
    if (hidden) { evaluate("c.dispatchAction({type: 'legendUnSelect', name: 'A'}); 1"); Sys.sleep(1.2) }
    centres <- unlist(evaluate(sprintf("(() => { const x = []; c.getModel().eachSeries(function (s) {
      s.getData().eachItemGraphicEl(function (el) { const r = el.getBoundingRect(); x.push(%s); }); });
      return x; })()", if (horizontal) "r.y + r.height / 2" else "r.x + r.width / 2")))
    expect_length(unique(round(centres)), if (hidden) 2 else 4)
    middles <- unlist(evaluate(sprintf("[0, 1].map(i => c.convertToPixel({%sAxisIndex: 0}, i))", if (horizontal) "y" else "x")))
    expect_equal(if (hidden) sort(centres) else c(mean(sort(centres)[1:2]), mean(sort(centres)[3:4])), sort(middles), tolerance = 1e-2)
  }
  # Panels with axes of their own, localized and escaped tooltips, linked outliers
  rlang::local_options(rkorap.chart.language = "de")
  boxes <- ecBoxData(evil)
  boxes$f[boxes$query == evil[2]] <- boxes$f[boxes$query == evil[2]] * 100
  boxes$title <- evil[2]
  render(ec_boxplot(boxes, f, label, facet = query, pointLabel = title, ylabel = "IPM"))
  expect_true(evaluate("c.getModel().getComponent('yAxis', 1).axis.scale.getExtent()[1] > 50 * c.getModel().getComponent('yAxis', 0).axis.scale.getExtent()[1]"))
  move(pixel(1, "[0, 450]"))
  shown <- tooltip()
  shown <- gsub("\\s+", " ", shown)
  expect_match(shown, "A · 9 Werte IPM Maximum 10.000 89 % der Werte bis 800 75 % der Werte bis 700 Median 500 25 % der Werte bis 300 Minimum 100", fixed = TRUE)
  at <- pixel(1, "[1, 20000]")
  move(at)
  expect_match(tooltip(), "<img src=x", fixed = TRUE)
  expect_match(gsub("\\s+", " ", tooltip()), "B Relative Häufigkeit 20.000 IPM Klicken: Treffer in KorAP ansehen", fixed = TRUE)
  expect_equal(evaluate("document.querySelectorAll('.echarts4r img').length"), 0)
  click(at)
  expect_identical(options("opened"), '[["https://example.invalid/?row=36","korap"]]')
  expect_match(evaluate("c.getOption().title[1].text"), "Interquartilsabstand", fixed = TRUE)
  expect_identical(evaluate("String(window.HACKED) + String(window.XSS)"), "undefinedundefined")

  # Facets reserve room for a vertical slider, including after a resize.
  render(ec_boxplot(ecBoxData(c("one", "two")), f, label, facet = query) |>
    echarts4r::e_datazoom(y_index = 1))
  sliderClear <- "(() => { const m = c.getModel(), r = c.getViewOfComponentModel(m.getComponent('dataZoom')).group;
    const b = r.getBoundingRect().clone(); b.applyTransform(r.getComputedTransform());
    let right = 0; m.eachComponent('grid', g => { const p = g.coordinateSystem.getRect(); right = Math.max(right, p.x + p.width); });
    return b.x > right; })()"
  expect_true(evaluate(sliderClear))
  evaluate("c.resize({width: 650}); 1")
  Sys.sleep(.6)
  expect_true(evaluate(sliderClear))

  # Texts with hits and sizes, outliers on both sides, small values
  rlang::local_options(rkorap.chart.language = "en")
  texts <- data.frame(f = c(-30, 1:300 / 10, 70) / 1e3, textSigle = "A", totalResults = 4, total = 1915)
  render(ec_boxplot(texts, f))
  move(pixel(0, "[0, 0.015]"))
  expect_match(gsub("\\s+", " ", tooltip()), paste("302 texts Maximum 0.0700 99.7% of texts up to 0.0300 75% of texts up to 0.0226",
    "Median 0.0151 25% of texts up to 0.0075 0.3% of texts below 0.0001 Minimum -0.0300"), fixed = TRUE)
  move(pixel(0, "[0, 0.07]"))
  expect_match(gsub("\\s+", " ", tooltip()), "Value 0.07 Hits 4 in 1,915 tokens", fixed = TRUE)

  # Localized dispersion chart, several charts on a page, themes and echarts4r customization.
  rlang::local_options(rkorap.chart.language = "de")
  custom <- ec_freq_bar_ci(ecBarData()) |> echarts4r::e_theme("dark") |>
    echarts4r::e_title("Eigener Titel") |> echarts4r::e_legend(bottom = 0) |>
    echarts4r::e_y_axis(name = "Eigene Achse")
  render(ec_dispersion(ecDispersionData(), top = 1), custom)
  expect_length(evaluate("charts.map(c => c.getOption().series.length)"), 2)
  expect_identical(evaluate("c.getOption().title[0].text"), "Verteilung nach Quelle")
  expect_match(evaluate("c.getOption().title[1].text"), "Teilkorpora einzeln dargestellt", fixed = TRUE)
  expect_identical(evaluate("c.getOption().series[0].name"), "Korpustokens")
  expect_identical(evaluate("c.getOption().yAxis[0].data[1]"), "Übrige 2 Teilkorpora")
  expect_identical(evaluate("c.getVisual({seriesIndex: 2}, 'color')"), "#E69F00")
  move(pixel(1, "[10, 0]"))
  expect_match(tooltip(), "Anteil an der Gesamthäufigkeit", fixed = TRUE)
  expect_identical(evaluate("charts[1].getOption().title[0].text"), "Eigener Titel")
  expect_identical(evaluate("charts[1].getOption().yAxis[0].name"), "Eigene Achse")
  expect_length(evaluate("charts[1].getOption().yAxis[0].data"), 2)
  expect_identical(evaluate("charts[1].getOption().legend[0].selector[1].title"), "Keine")
  expect_false(identical(evaluate("charts[1].getVisual({seriesIndex: 0}, 'color')"), "#1F77B4"))
})
