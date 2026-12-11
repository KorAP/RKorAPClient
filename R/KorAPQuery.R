#' KorAPQuery class (internal)
#'
#' Internal class for query state management. Users work with `corpusQuery()`, `fetchAll()`, and `fetchNext()` instead.
#'
#' @keywords internal
#' @include KorAPConnection.R
#' @include logging.R
#' @import httr2
#'
#' @include RKorAPClient-package.R

#' @export
KorAPQuery <- setClass("KorAPQuery", slots = c(
  "korapConnection",
  "request",
  "vc",
  "totalResults",
  "nextStartIndex",
  "fields",
  "requestUrl",
  "webUIRequestUrl",
  "apiResponse",
  "collectedMatches",
  "hasMoreMatches"
))

#' Initialize KorAPQuery object
#' @keywords internal
#' @param .Object …
#' @param korapConnection KorAPConnection object
#' @param request query part of the request URL
#' @param vc definition of a virtual corpus
#' @param totalResults number of hits the query has yielded
#' @param nextStartIndex at what index to start the next fetch of query results
#' @param fields what data / metadata fields should be collected
#' @param requestUrl complete URL of the API request
#' @param webUIRequestUrl URL of a web frontend request corresponding to the API request
#' @param apiResponse data-frame representation of the JSON response of the API request
#' @param hasMoreMatches logical that signals if more query results can be fetched
#' @param collectedMatches matches already fetched from the KorAP-API-server
#'
#' @importFrom tibble tibble
#' @export
setMethod(
  "initialize", "KorAPQuery",
  function(.Object, korapConnection = NULL, request = NULL, vc = "", totalResults = 0, nextStartIndex = 0, fields = c(
             "corpusSigle", "corpusTitle", "textSigle", "pubDate", "pubPlace",
             "availability", "textClass", "dmozDomain", "wikiDomain",
             "snippet", "tokens"
           ),
           requestUrl = "", webUIRequestUrl = "", apiResponse = NULL, hasMoreMatches = FALSE, collectedMatches = NULL) {
    .Object <- callNextMethod()
    .Object@korapConnection <- korapConnection
    .Object@request <- request
    .Object@vc <- vc
    .Object@totalResults <- totalResults
    .Object@nextStartIndex <- nextStartIndex
    .Object@fields <- fields
    .Object@requestUrl <- requestUrl
    .Object@webUIRequestUrl <- webUIRequestUrl
    .Object@apiResponse <- apiResponse
    .Object@hasMoreMatches <- hasMoreMatches
    .Object@collectedMatches <- collectedMatches
    .Object
  }
)

setGeneric("corpusQuery", function(kco, ...) standardGeneric("corpusQuery"))
setGeneric("fetchAll", function(kqo, ...) standardGeneric("fetchAll"))
setGeneric("fetchNext", function(kqo, ...) standardGeneric("fetchNext"))
setGeneric("fetchRest", function(kqo, ...) standardGeneric("fetchRest"))
setGeneric(
  "fetchAnnotations",
  function(kqo,
           foundry = "tt",
           overwrite = FALSE,
           verbose = kqo@korapConnection@verbose) standardGeneric("fetchAnnotations")
)
setGeneric("frequencyQuery", function(kco, ...) standardGeneric("frequencyQuery"))

maxResultsPerPage <- 50

## quiets concerns of R CMD check re: the .'s that appear in pipelines
utils::globalVariables(c("."))

#' Search corpus for query terms
#'
#' **`corpusQuery`** performs a corpus query via a connection to a KorAP-API-server
#'
#' @family corpus search functions
#' @aliases corpusQuery
#'
#' @importFrom urltools url_encode
#' @importFrom purrr pmap
#' @importFrom dplyr bind_rows group_by
#'
#' @param kco [KorAPConnection()] object (obtained e.g. from `KorAPConnection()`)
#' @param query string that contains the corpus query. The query language depends on the `ql` parameter. Either `query` must be provided or `KorAPUrl`.
#' @param vc string describing the virtual corpus in which the query should be performed. An empty string (default) means the whole corpus, as far as it is license-wise accessible.
#' @param KorAPUrl instead of providing the query and vc string parameters, you can also simply copy a KorAP query URL from your browser and use it here (and in `KorAPConnection`) to provide all necessary information for the query.
#' @param metadataOnly logical that determines whether queries should return only metadata without any snippets. This can also be useful to prevent access rewrites. Note that the default value is TRUE.
#'    If you want your corpus queries to return not only metadata, but also KWICs, you need to authorize
#'    your RKorAPClient application as explained in the
#'   [authorization section](https://github.com/KorAP/RKorAPClient#authorization)
#'   of the RKorAPClient Readme on GitHub and set the `metadataOnly` parameter to
#'   `FALSE`.
#' @param ql string to choose the query language (see [section on Query Parameters](https://github.com/KorAP/Kustvakt/wiki/Service:-Search-GET#user-content-parameters) in the Kustvakt-Wiki for possible values).
#' @param fields character vector specifying which metadata fields to retrieve for each match.
#' Available fields depend on the corpus. For DeReKo (German Reference Corpus), possible fields include:
#' \describe{
#'   \item{**Text identification**:}{`textSigle`, `docSigle`, `corpusSigle` - hierarchical text identifiers}
#'   \item{**Publication info**:}{`author`, `editor`, `title`, `docTitle`, `corpusTitle` - authorship and titles}
#'   \item{**Temporal data**:}{`pubDate`, `creationDate` - when text was published/created}
#'   \item{**Publication details**:}{`pubPlace`, `publisher`, `reference` - where/how published}
#'   \item{**Text classification**:}{`textClass`, `dmozDomain`, `wikiDomain`, `textType`, `textTypeArt`, `idsColumn` - topic domain, genre, text type and column}
#'   \item{**Administrative and technical info**:}{`corpusEditor`, `availability`, `language`, `foundries` - access rights and annotations}
#'   \item{**Content data**:}{`snippet`, `tokens`, `tokenSource`, `externalLink` - actual text content, tokenization, and link to source text}
#'   \item{**System data**:}{`indexCreationDate`, `indexLastModified` - corpus indexing info}
#' }
#' Current DeReKo releases use `dmozDomain` and `wikiDomain` for topic domains;
#' `textClass` is retained in the default request for older corpus releases.
#' Use `c("textSigle", "pubDate", "author")` to retrieve multiple fields.
#' Default fields provide basic text identification and publication metadata. The actual text content fields (`snippet` and `tokens`) are activated by default if `metadataOnly` is set to `FALSE`.
#' @param accessRewriteFatal abort if query or given vc had to be rewritten due to insufficient rights (not yet implemented).
#' @param verbose print some info
#' @param as.df return result as data frame instead of as S4 object?
#' @param expand logical that decides if `query` and `vc` parameters are expanded to all of their combinations. Defaults to `TRUE`, iff `query` and `vc` have different lengths
#' @param context string that specifies the size of the left and the right context returned in `snippet`
#'        (provided that `metadataOnly` is set to `false` and that the necessary access rights are met).
#'        The format of the context size specification (e.g. `3-token,3-token`) is described in the [Service: Search GET documentation of the Kustvakt Wiki](https://github.com/KorAP/Kustvakt/wiki/Service:-Search-GET).
#'        If the parameter is not set, the default context size specification of the KorAP server instance will be used.
#'        Note that you cannot overrule the maximum context size set in the KorAP server instance,
#'        as this is typically legally motivated.
#' @section Slow queries:
#' Complex queries can take minutes on large corpora, especially on DeLiKo@DNB
#' (`https://korap.dnb.de`), or exceed the time limit of the server, which leaves
#' the results incomplete. As long as KorAP does not offer sampling by itself,
#' a workaround is to restrict `vc` to a pseudo-random sample of texts, selected
#' by the last digit of their sigle: `"textSigle = /.*5/"` selects about a tenth,
#' `"textSigle = /.*[0-4]/"` about half of the texts. Combine the sample with
#' other conditions using `&`, e.g. `"textType = /.*Krimi.*/ & textSigle = /.*5/"`.
#' Relative frequencies, and association scores that do not depend on the corpus
#' size, such as logDice, remain estimates for the whole (virtual) corpus,
#' whereas absolute frequencies, and with them log-likelihood scores, shrink with
#' the sample. A sample saves about as much time as it leaves out if the server
#' has recently read the index of the query terms, e.g. for the same query on
#' another virtual corpus, but hardly any time otherwise, when most of the time
#' goes into reading the index from disk. It thus pays off in series of queries
#' on the same terms, such as a [frequencyQuery()] over many years or a
#' [collocationAnalysis()]. Repeating a query on the same `vc` takes no time
#' anyway, as its result comes from the local cache (see the `cache` parameter
#' of [KorAPConnection()]). Queries that are fast anyway do not get faster,
#' because selecting the sample takes some time itself.
#' @return Depending on the `as.df` parameter, a tibble or a [KorAPQuery()] object that, among other information, contains the total number of results in `@totalResults`. Multiple queries return a summary table. With `as.df = FALSE`, it also retains query states for [fetchAll()], [fetchNext()], [fetchSamplePages()] and [dispersionAnalysis()]. Names of the query vector label the comparison columns. With `as.df = TRUE`, only the summary is retained.
#' A corresponding URL to be used within a web browser is contained in `@webUIRequestUrl`
#' Please make sure to check `$collection$rewrites` to see if any unforeseen access rewrites of the query's virtual corpus had to be performed.
#'
#' @examples
#' \dontrun{
#'
#' # Fetch basic metadata for "Ameisenplage"
#' KorAPConnection() |>
#'   corpusQuery("Ameisenplage") |>
#'   fetchAll()
#'
#' # Fetch specific metadata fields for bibliographic analysis
#' query <- KorAPConnection() |>
#'   corpusQuery("Ameisenplage",
#'               fields = c("textSigle", "author", "title", "pubDate", "pubPlace", "textType"))
#' results <- fetchAll(query)
#' results@collectedMatches
#' }
#'
#' \dontrun{
#'
#' # Use the copy of a KorAP-web-frontend URL for an API query of "Ameise" in a virtual corpus
#' # and show the number of query hits (but don't fetch them).
#'
#' KorAPConnection(verbose = TRUE) |>
#'   corpusQuery(
#'     KorAPUrl =
#'       "https://korap.ids-mannheim.de/?q=Ameise&cq=pubDate+since+2017&ql=poliqarp"
#'   )
#' }
#'
#' \dontrun{
#'
#' # Plot the time/frequency curve of "Ameisenplage"
#' KorAPConnection(verbose = TRUE) |>
#'   {
#'     . ->> kco
#'   } |>
#'   corpusQuery("Ameisenplage") |>
#'   fetchAll() |>
#'   slot("collectedMatches") |>
#'   mutate(year = lubridate::year(pubDate)) |>
#'   dplyr::select(year) |>
#'   group_by(year) |>
#'   summarise(Count = dplyr::n()) |>
#'   mutate(Freq = mapply(function(f, y) {
#'     f / corpusStats(kco, paste("pubDate in", y))@tokens
#'   }, Count, year)) |>
#'   dplyr::select(-Count) |>
#'   complete(year = min(year):max(year), fill = list(Freq = 0)) |>
#'   plot(type = "l")
#' }
#' @seealso [KorAPConnection()], [fetchNext()], [fetchRest()], [fetchAll()], [corpusStats()]
#'   See [RKorAPClient-package] for publications with examples.
#'
#' @export
setMethod(
  "corpusQuery", "KorAPConnection",
  function(kco,
           query = if (missing(KorAPUrl)) {
             stop("At least one of the parameters query and KorAPUrl must be specified.", call. = FALSE)
           } else {
             httr2::url_parse(KorAPUrl)$query$q
           },
           vc = if (missing(KorAPUrl)) "" else httr2::url_parse(KorAPUrl)$query$cq,
           KorAPUrl,
           metadataOnly = TRUE,
           ql = if (missing(KorAPUrl)) "poliqarp" else httr2::url_parse(KorAPUrl)$query$ql,
           fields = c(
             "corpusSigle",
             "corpusTitle",
             "textSigle",
             "pubDate",
             "pubPlace",
             "availability",
             "textClass",
             "dmozDomain",
             "wikiDomain",
             "snippet",
             "tokens"
           ),
           accessRewriteFatal = TRUE,
           verbose = kco@verbose,
           expand = length(vc) != length(query),
           as.df = FALSE,
           context = NULL) {
    if (length(query) > 1 || length(vc) > 1) {
      # expand_grid() and tibble() drop the names of vc, so the labels the
      # caller gave their virtual corpora are carried along as a column
      vcLabel <- vcLabels(vc)
      grid <- if (expand) expand_grid(query = query, vc = vc) else tibble(query = query, vc = vc)
      if (!is.null(vcLabel)) {
        grid$label <- if (expand) rep(vcLabel, times = length(query)) else vcLabel
      }

      # the whole grid is known up front, so the progress rows can be aligned
      total_queries <- nrow(grid)
      queryObjects <- vector("list", total_queries)
      queryLabels <- names(query)
      if (is.null(queryLabels)) queryLabels <- rep("", length(query))
      missingLabels <- is.na(queryLabels) | !nzchar(queryLabels)
      queryLabels[missingLabels] <- unname(query[missingLabels])
      queryLabels <- if (expand) rep(queryLabels, each = length(vc)) else rep(queryLabels, length.out = total_queries)
      vcDisplay <- factor_common_prefix(
        if ("label" %in% names(grid)) grid$label else ifelse(grid$vc == "", "(all)", grid$vc)
      )
      layout <- progress_layout(total_queries, grid$query, vcDisplay$labels)
      current_query <- 0
      start_time <- Sys.time()
      durations <- numeric(0)
      statuses <- character(0)
      log_info(
        verbose && total_queries > 1, "Searching ", total_queries, " queries",
        if (nzchar(vcDisplay$prefix)) paste0(" in ", vcDisplay$prefix), "\n"
      )

      results <- purrr::pmap(grid, function(query, vc, label = NULL, ...) {
        current_query <<- current_query + 1

        # Execute the single query directly (avoiding recursive call)
        contentFields <- c("snippet", "tokens")
        query_fields <- fields
        if (metadataOnly) {
          query_fields <- query_fields[!query_fields %in% contentFields]
        }
        if (!"textSigle" %in% query_fields) {
          query_fields <- c(query_fields, "textSigle")
        }
        request <-
          paste0(
            "?q=",
            url_encode(enc2utf8(query)),
            ifelse(!metadataOnly && !is.null(context) && context != "", paste0("&context=", url_encode(enc2utf8(context))), ""),
            ifelse(vc != "", paste0("&cq=", url_encode(enc2utf8(vc))), ""),
            ifelse(!metadataOnly, "&show-tokens=true", ""),
            "&ql=", ql
          )
        webUIRequestUrl <- paste0(kco@KorAPUrl, request)
        requestUrl <- paste0(
          kco@apiUrl,
          "search",
          request,
          "&fields=",
          paste(query_fields, collapse = ","),
          if (metadataOnly) "&access-rewrite-disabled=true" else ""
        )

        progress_row_start(verbose, layout, current_query, query, vcDisplay$labels[current_query])
        queryStart <- Sys.time()
        res <- apiCall(kco, paste0(requestUrl, "&count=0"), verbose = verbose)
        queryDuration <- as.numeric(difftime(Sys.time(), queryStart, units = "secs"))
        if (is.null(res)) {
          status <- "failed"
          totalResults <- 0
        } else {
          totalResults <- as.integer(res$meta$totalResults)
          status <- if (!is.null(res$meta$timeExceeded)) {
            "incomplete"
          } else if (!is.null(res$meta$cached)) {
            "cached"
          } else {
            "ok"
          }
        }
        durations <<- c(durations, queryDuration)
        statuses <<- c(statuses, status)
        progress_row_end(
          verbose,
          if (status == "failed") "failed" else paste(format_count(totalResults), "hits"),
          queryDuration,
          status,
          format_remaining(durations, statuses == "cached", total_queries)
        )
        if (status == "failed") {
          warnIncompleteResults("The request for query \u201c", query, "\u201d failed; the reported results are unreliable.")
        } else if (status == "incomplete") {
          warnIncompleteResults(
            "The query \u201c", query, "\u201d was cut short by the KorAP server ",
            "(timeExceeded); the reported results are incomplete.",
            call. = FALSE
          )
        }

        result <- data.frame(
          query = query,
          totalResults = totalResults,
          vc = vc,
          queryDuration = queryDuration,
          webUIRequestUrl = webUIRequestUrl,
          stringsAsFactors = FALSE
        )
        if (!as.df) {
          queryObjects[[current_query]] <<- KorAPQuery(
            korapConnection = kco, request = request, vc = vc,
            totalResults = totalResults, fields = query_fields,
            requestUrl = requestUrl, webUIRequestUrl = webUIRequestUrl,
            apiResponse = res, hasMoreMatches = totalResults > 0)
        }
        if (!is.null(label)) {
          result <- tibble::add_column(result, label = label, .after = "vc")
        }

        return(result)
      })

      progress_summary(verbose && total_queries > 1, "queries", statuses, as.numeric(difftime(Sys.time(), start_time, units = "secs")))
      combined <- results %>% bind_rows()
      if (!as.df) {
        attr(combined, "korapQueries") <- queryObjects
        attr(combined, "korapQueryLabels") <- queryLabels
      }
      combined
    } else {
      contentFields <- c("snippet", "tokens")
      if (metadataOnly) {
        fields <- fields[!fields %in% contentFields]
      }
      if (!"textSigle" %in% fields) {
        fields <- c(fields, "textSigle")
      }
      request <-
        paste0(
          "?q=",
          url_encode(enc2utf8(query)),
          ifelse(!metadataOnly && !is.null(context) && context != "", paste0("&context=", url_encode(enc2utf8(context))), ""),
          ifelse(vc != "", paste0("&cq=", url_encode(enc2utf8(vc))), ""),
          ifelse(!metadataOnly, "&show-tokens=true", ""),
          "&ql=", ql
        )
      webUIRequestUrl <- paste0(kco@KorAPUrl, request)
      requestUrl <- paste0(
        kco@apiUrl,
        "search",
        request,
        "&fields=",
        paste(fields, collapse = ","),
        if (metadataOnly) "&access-rewrite-disabled=true" else ""
      )
      log_info(verbose, "Searching \"", query, "\"", if (vc != "") paste0(" in \"", vc, "\""), ": ")
      queryStart <- Sys.time()
      res <- apiCall(kco, paste0(requestUrl, "&count=0"), verbose = verbose)
      queryDuration <- as.numeric(difftime(Sys.time(), queryStart, units = "secs"))
      if (is.null(res)) {
        log_info(verbose, ansi("failed", "red"), " after ", format_duration_short(queryDuration, precise = TRUE), "\n")
        warnIncompleteResults("The request for query \u201c", query, "\u201d failed; the reported results are unreliable.")
        totalResults <- 0
      } else {
        totalResults <- as.integer(res$meta$totalResults)
        log_info(
          verbose, format_count(totalResults), " hits, ", format_duration_short(queryDuration, precise = TRUE),
          if (!is.null(res$meta$cached)) paste0(" ", ansi("cached", "dim")),
          if (!is.null(res$meta$timeExceeded)) paste0(" ", ansi("incomplete", "yellow")),
          "\n"
        )
        if (!is.null(res$meta$timeExceeded)) {
          warnIncompleteResults(
            "The query \u201c", query, "\u201d was cut short by the KorAP server ",
            "(timeExceeded); the reported results are incomplete.",
            call. = FALSE
          )
        }
      }
      if (as.df) {
        data.frame(
          query = query,
          totalResults = totalResults,
          vc = vc,
          queryDuration = queryDuration,
          webUIRequestUrl = webUIRequestUrl,
          stringsAsFactors = FALSE
        )
      } else {
        KorAPQuery(
          korapConnection = kco,
          nextStartIndex = 0,
          fields = fields,
          requestUrl = requestUrl,
          request = request,
          totalResults = totalResults,
          vc = vc,
          apiResponse = res,
          webUIRequestUrl = webUIRequestUrl,
          hasMoreMatches = (totalResults > 0),
        )
      }
    }
  }
)

#' @importFrom purrr map
repair_data_structure <- function(x) {
  if (is.list(x)) {
    as.character(purrr::map(x, ~ if (length(.x) > 1) {
      paste(.x, collapse = " ")
    } else {
      .x
    }))
  } else {
    ifelse(is.na(x), "", x)
  }
}

# Keep ordinary scalar metadata convenient, without flattening genuine arrays.
simplifyPreservedMetadata <- function(matches, fields) {
  for (field in intersect(setdiff(fields, c("snippet", "tokens")), names(matches))) {
    column <- matches[[field]]
    if (is.list(column) && length(column) && all(lengths(column) <= 1L)) {
      matches[[field]] <- unlist(lapply(column, function(value) {
        if (length(value)) value else NA
      }), use.names = FALSE)
    }
  }
  matches
}

#' Fetch the next bunch of results of a KorAP query.
#'
#' **`fetchNext`** fetches the next bunch of results of a KorAP query.
#'
#' @family corpus search functions
#'
#' @param kqo object obtained from [corpusQuery()]
#' @param offset start offset for query results to fetch
#' @param maxFetch maximum number of query results to fetch
#' @param verbose print progress information if true
#' @param randomizePageOrder fetch result pages in pseudo random order if true. Use [set.seed()] to set seed for reproducible results.
#' @param preserveMetadataValues Preserve list-valued metadata from the fields
#'   API instead of joining multiple values with spaces. Useful when an analysis
#'   needs to distinguish multivalued categories. Defaults to the mode recorded
#'   by a previous fetch, or `FALSE` for an unfetched query. To change modes,
#'   restart retrieval with [fetchAll()].
#' @param ... Further fetch arguments applied to each query in a multi-query result.
#' @return The `kqo` input object with updated slots `collectedMatches`, `apiResponse`, `nextStartIndex`, `hasMoreMatches`
#'   With `preserveMetadataValues = TRUE`, metadata columns with at most one
#'   value per match are atomic vectors (missing values become `NA`). Truly
#'   multivalued columns remain lists; a later page may introduce multiple values
#'   and promote a previously scalar column to a list.
#'
#' @examples
#' \dontrun{
#'
#' q <- KorAPConnection() |>
#'   corpusQuery("Ameisenplage") |>
#'   fetchNext()
#' q@collectedMatches
#' }
#'
#' @aliases fetchNext
#' @importFrom dplyr rowwise mutate bind_rows select summarise n select
#' @importFrom tibble enframe add_column
#' @importFrom stringr word
#' @importFrom tidyr unnest unchop pivot_wider
#' @importFrom purrr map
#' @export
setMethod("fetchNext", "KorAPQuery", function(kqo,
                                              offset = kqo@nextStartIndex,
                                              maxFetch = maxResultsPerPage,
                                              verbose = kqo@korapConnection@verbose,
                                              randomizePageOrder = FALSE,
                                              preserveMetadataValues = NULL) {
  if (!is.null(attr(kqo, "korapSampling"))) {
    stop("A page sample is not a sequential prefix. Use fetchSamplePages() to draw again or fetchAll() to retrieve all hits.", call. = FALSE)
  }
  if (is.null(preserveMetadataValues)) {
    preserveMetadataValues <- identical(attr(kqo, "korapMetadataValues"), "preserved")
  }
  if (!is.logical(preserveMetadataValues) || length(preserveMetadataValues) != 1L ||
      is.na(preserveMetadataValues)) {
    stop("preserveMetadataValues must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(kqo@collectedMatches) && nrow(kqo@collectedMatches) > 0 &&
      preserveMetadataValues != identical(attr(kqo, "korapMetadataValues"), "preserved")) {
    stop("Cannot change preserveMetadataValues while appending results. Restart with fetchAll() and set preserveMetadataValues explicitly.", call. = FALSE)
  }
  # https://stackoverflow.com/questions/8096313/no-visible-binding-for-global-variable-note-in-r-cmd-check
  results <- key <- name <- tmp_positions <- 0

  if (kqo@totalResults == 0 || offset >= kqo@totalResults) {
    return(kqo)
  }
  use_korap_api <- Sys.getenv("USE_KORAP_API", unset = NA)
  # Calculate the initial page number (not used directly - keeping for reference)
  collectedMatches <- kqo@collectedMatches

  # Track start time for ETA calculation
  start_time <- Sys.time()

  # For randomized page order, generate a list of randomized page indices
  if (randomizePageOrder) {
    # Calculate how many pages we need to fetch based on maxFetch
    total_pages_to_fetch <- if (!is.na(maxFetch)) {
      # Either limited by maxFetch or total results, whichever is smaller
      min(ceiling(maxFetch / maxResultsPerPage), ceiling(kqo@totalResults / maxResultsPerPage))
    } else {
      # All pages
      ceiling(kqo@totalResults / maxResultsPerPage)
    }

    # Generate randomized page indices (0-based for API)
    pages <- sample.int(ceiling(kqo@totalResults / maxResultsPerPage), total_pages_to_fetch) - 1
    page_index <- 1 # Index to track which page in the randomized list we're on
  }

  if (is.null(collectedMatches)) {
    collectedMatches <- data.frame()
  }

  # Initialize the page counter properly based on nextStartIndex and any previously fetched results
  # We add 1 to make it 1-based for display purposes since users expect page numbers to start from 1
  # For first call, this will be 1, for subsequent calls, it will reflect our actual position
  current_page_number <- ceiling(offset / maxResultsPerPage) + 1

  # For sequential fetches, keep track of which global page we're on
  # This is important for correctly showing page numbers in subsequent fetchNext calls
  page_count_start <- current_page_number

  # set when a page could not be fetched, so that the result is not
  # mistaken for a complete one
  failed_offset <- NULL
  last_res <- NULL

  repeat {
    # Determine which page to fetch next
    if (randomizePageOrder) {
      # In randomized mode, get the page from our randomized list using the page_index
      # Make sure we don't exceed the array bounds
      if (page_index > length(pages)) {
        break # No more pages to fetch in randomized mode
      }
      current_offset_page <- pages[page_index]
      # For display purposes in randomized mode, show which page out of the total we're fetching
      display_page_number <- page_index
    } else {
      # In sequential mode, use the current_page_number to calculate the offset
      current_offset_page <- (current_page_number - 1)
      display_page_number <- current_page_number
    }

    # Calculate the actual offset in tokens
    currentOffset <- current_offset_page * maxResultsPerPage

    # Build the query with the appropriate count and offset using httr2
    count_param <- min(if (!is.na(maxFetch)) maxFetch - results else maxResultsPerPage, maxResultsPerPage)

    # Parse existing URL to preserve all query parameters
    parsed_url <- httr2::url_parse(kqo@requestUrl)
    existing_query <- parsed_url$query

    # Add/update count and offset parameters
    existing_query$count <- count_param
    existing_query$offset <- currentOffset

    # Rebuild the URL with all parameters
    query <- httr2::url_modify(kqo@requestUrl, query = existing_query)
    res <- apiCall(kqo@korapConnection, query, verbose = verbose)
    if (is.null(res)) {
      failed_offset <- currentOffset
      break
    }
    last_res <- res
    if (length(res$matches) == 0) {
      break
    }

    if ("fields" %in% colnames(res$matches) && (is.na(use_korap_api) || as.numeric(use_korap_api) >= 1.0)) {
      log_info(verbose, "Using fields API: ")
      currentMatches <- res$matches$fields %>%
        purrr::map(~ if (preserveMetadataValues) {
          mutate(.x, value = lapply(value, function(v) unlist(v, use.names = FALSE)))
        } else mutate(.x, value = repair_data_structure(value))) %>%
        tibble::enframe() %>%
        tidyr::unnest(cols = value) %>%
        tidyr::pivot_wider(names_from = key, id_cols = name, names_repair = "unique") %>%
        dplyr::select(-name)
      if ("snippet" %in% colnames(res$matches)) {
        currentMatches$snippet <- res$matches$snippet
      }
      if ("tokens" %in% colnames(res$matches)) {
        currentMatches$tokens <- res$matches$tokens
      }
    } else {
      currentMatches <- res$matches
    }

    for (field in kqo@fields) {
      if (!field %in% colnames(currentMatches)) {
        currentMatches[, field] <- NA
      }
    }
    currentMatches <- currentMatches %>%
      select(kqo@fields) %>%
      mutate(
        matchID = res$matches$matchID,
        tmp_positions = gsub(".*-p(\\d+)-(\\d+).*", "\\1 \\2", res$matches$matchID),
        matchStart = as.integer(stringr::word(tmp_positions, 1)),
        matchEnd = as.integer(stringr::word(tmp_positions, 2)) - 1
      ) %>%
      select(-tmp_positions)

    if (preserveMetadataValues) {
      currentMatches <- simplifyPreservedMetadata(currentMatches, kqo@fields)
      for (field in intersect(setdiff(kqo@fields, c("snippet", "tokens")),
                              intersect(names(collectedMatches), names(currentMatches)))) {
        if (is.list(collectedMatches[[field]]) || is.list(currentMatches[[field]])) {
          collectedMatches[[field]] <- as.list(collectedMatches[[field]])
          currentMatches[[field]] <- as.list(currentMatches[[field]])
        }
      }
    }

    if (!is.list(collectedMatches)) {
      collectedMatches <- currentMatches
    } else {
      collectedMatches <- bind_rows(collectedMatches, currentMatches)
    }

    # Get the actual items per page from the API response
    # We now consistently use maxResultsPerPage instead

    # Calculate total pages consistently using fixed maxResultsPerPage
    # This ensures consistent page counting across the function
    total_pages <- ceiling(kqo@totalResults / maxResultsPerPage)

    # Calculate ETA using the centralized function from logging.R
    current_page <- if (randomizePageOrder) page_index else display_page_number
    total_pages_to_fetch <- if (!is.na(maxFetch)) {
      # Account for offset - we can only fetch from the remaining results after offset
      remaining_results_after_offset <- max(0, kqo@totalResults - offset)
      min(ceiling(maxFetch / maxResultsPerPage), ceiling(remaining_results_after_offset / maxResultsPerPage))
    } else {
      total_pages
    }

    eta_info <- calculate_eta(current_page, total_pages_to_fetch, start_time)

    # Extract timing information for display
    time_per_page <- NA
    if (!is.null(res$meta$benchmark) && is.character(res$meta$benchmark)) {
      time_per_page <- suppressWarnings(as.numeric(sub("s", "", res$meta$benchmark)))
    }

    # Create the page display string with proper formatting

    # For global page tracking, calculate the absolute page number
    actual_display_number <- if (randomizePageOrder) {
      current_offset_page + 1 # In randomized mode, this is the actual page (0-based + 1)
    } else {
      # In sequential mode, the absolute page number is the actual offset page + 1 (to make it 1-based)
      current_offset_page + 1
    }

    # For subsequent calls to fetchNext, we need to calculate the correct page numbers
    # based on the current batch being fetched

    # For each call to fetchNext, we want to show 1/2, 2/2 (not 3/4, 4/4)
    # Simply count from 1 within the current batch

    # The relative page number is simply the current position in this batch
    if (randomizePageOrder) {
      relative_page_number <- page_index # In randomized mode, we start from 1 in each batch
    } else {
      relative_page_number <- display_page_number - (page_count_start - 1)
    }

    # How many pages will we fetch in this batch?
    # If maxFetch is specified, calculate the total pages for this fetch operation
    pages_in_this_batch <- if (!is.na(maxFetch)) {
      # Account for offset - we can only fetch from the remaining results after offset
      remaining_results_after_offset <- max(0, kqo@totalResults - offset)
      min(ceiling(maxFetch / maxResultsPerPage), ceiling(remaining_results_after_offset / maxResultsPerPage))
    } else {
      # Otherwise fetch all remaining pages
      total_pages - page_count_start + 1
    }

    # The total pages to be shown in this batch
    batch_total_pages <- pages_in_this_batch

    page_display <- paste0(
      "Retrieved page ",
      sprintf(paste0("%", nchar(batch_total_pages), "d"), relative_page_number),
      "/",
      sprintf("%d", batch_total_pages)
    )

    # If randomized, also show which actual page we fetched
    if (randomizePageOrder) {
      # Determine the maximum width needed for page numbers (based on total pages)
      # This ensures consistent alignment
      max_page_width <- nchar(as.character(total_pages))
      # Add the actual page number that was fetched (0-based + 1 for display) with proper padding
      page_display <- paste0(
        page_display,
        sprintf(" (actual page %*d)", max_page_width, current_offset_page + 1)
      )
    }
    # Always show the absolute page number and total pages (for clarity)
    else {
      # Show the absolute page number (out of total possible pages)
      page_display <- paste0(page_display, sprintf(
        " (page %d of %d total)",
        actual_display_number, total_pages
      ))
    }

    # Add caching or timing information
    if (!is.null(res$meta$cached)) {
      page_display <- paste0(page_display, " [cached]")
    } else {
      page_display <- paste0(
        page_display,
        " in ",
        if (!is.na(time_per_page)) sprintf("%4.1f", time_per_page) else "?",
        "s",
        eta_info
      )
    }

    log_info(verbose, paste0(page_display, "\n"))

    # Increment the appropriate counter based on mode
    if (randomizePageOrder) {
      page_index <- page_index + 1
    } else {
      current_page_number <- current_page_number + 1
    }
    results <- results + res$meta$itemsPerPage
    if (nrow(collectedMatches) >= kqo@totalResults || (!is.na(maxFetch) && results >= maxFetch)) {
      break
    }
  }
  if (!is.null(failed_offset)) {
    warnIncompleteResults(
      "Fetching the query results from offset ", failed_offset, " failed, so the collected matches are incomplete. ",
      "Call fetchRest() to fetch the remaining ones.",
      call. = FALSE
    )
    nextStartIndex <- failed_offset
    res <- last_res
  } else {
    nextStartIndex <- min(res$meta$startIndex + res$meta$itemsPerPage, kqo@totalResults)
  }
  if (preserveMetadataValues) collectedMatches <- simplifyPreservedMetadata(collectedMatches, kqo@fields)
  result <- KorAPQuery(
    nextStartIndex = nextStartIndex,
    korapConnection = kqo@korapConnection,
    fields = kqo@fields,
    requestUrl = kqo@requestUrl,
    request = kqo@request,
    totalResults = kqo@totalResults,
    vc = kqo@vc,
    webUIRequestUrl = kqo@webUIRequestUrl,
    hasMoreMatches = (kqo@totalResults > nextStartIndex),
    apiResponse = res,
    collectedMatches = collectedMatches
  )
  attr(result, "korapMetadataValues") <- if (preserveMetadataValues) "preserved" else "joined"
  result
})

#' Fetch all results of a KorAP query.
#'
#' **`fetchAll`** fetches all results of a KorAP query.
#'
#' @family corpus search functions
#' @param kqo object obtained from [corpusQuery()]
#' @param verbose print progress information if true
#' @param ... further arguments passed to [fetchNext()]
#' @return The updated `kqo` object with all results in `@collectedMatches`
#'
#' @examples
#' \dontrun{
#' # Fetch all metadata of every query hit for "Ameisenplage" and show a summary
#' q <- KorAPConnection() |>
#'   corpusQuery("Ameisenplage") |>
#'   fetchAll()
#' q@collectedMatches
#'
#' # Fetch also all KWICs
#' q <- KorAPConnection() |> auth() |>
#'  corpusQuery("Ameisenplage", metadataOnly = FALSE) |>
#'  fetchAll()
#' q@collectedMatches
#'
#' # Retrieve title and text sigle metadata of all texts published on 1958-03-12
#' q <- KorAPConnection() |>
#'  corpusQuery("<base/s=t>", # this matches each text once
#'     vc = "pubDate in 1958-03-12",
#'     fields = c("textSigle", "title")
#' ) |>
#'  fetchAll()
#' q@collectedMatches
#' }
#'
#' @aliases fetchAll
#' @export
setMethod("fetchAll", "KorAPQuery", function(kqo, verbose = kqo@korapConnection@verbose, ...) {
  attr(kqo, "korapSampling") <- NULL
  kqo@collectedMatches <- NULL
  return(fetchNext(kqo, offset = 0, maxFetch = NA, verbose = verbose, ...))
})

#' Fetches the remaining results of a KorAP query.
#'
#' @param kqo object obtained from [corpusQuery()]
#' @param verbose print progress information if true
#' @param ... further arguments passed to [fetchNext()]
#' @return The updated `kqo` object with remaining results in `@collectedMatches`
#'
#' @examples
#' \dontrun{
#'
#' q <- KorAPConnection() |>
#'   corpusQuery("Ameisenplage") |>
#'   fetchRest()
#' q@collectedMatches
#' }
#'
#' @aliases fetchRest
#' @export
setMethod("fetchRest", "KorAPQuery", function(kqo, verbose = kqo@korapConnection@verbose, ...) {
  return(fetchNext(kqo, maxFetch = NA, verbose = verbose, ...))
})

# Helper to collapse multiple annotation values while preserving order
collapse_features <- function(values) {
  if (length(values) == 0) {
    return(NA_character_)
  }
  unique_values <- values[!duplicated(values)]
  paste(unique_values, collapse = "|")
}

# spans=true makes the server include span annotations, like named entities.
annotation_request_url <- function(base_url, foundry) {
  httr2::url_modify(base_url, query = c(as.list(stats::setNames(foundry, rep("foundry", length(foundry)))),
    spans = "true"))
}

# Extract token-level annotations from a DOM node
collect_token_annotations <- function(parent_node) {
  if (inherits(parent_node, "xml_missing")) {
    return(list(
      node = list(),
      token = character(0),
      lemma = character(0),
      pos = character(0),
      morph = character(0),
      layers = list()
    ))
  }

  leaf_nodes <- xml2::xml_find_all(parent_node, ".//span[not(.//span)]")

  if (length(leaf_nodes) == 0) {
    return(list(
      node = list(),
      token = character(0),
      lemma = character(0),
      pos = character(0),
      morph = character(0),
      layers = list()
    ))
  }

  tokens <- character(0)
  lemmas <- character(0)
  pos_tags <- character(0)
  morph_tags <- character(0)
  other_values <- list()
  kept_nodes <- list()

  for (idx in seq_along(leaf_nodes)) {
    leaf <- leaf_nodes[[idx]]
    token_text <- trimws(xml2::xml_text(leaf))
    if (identical(token_text, "")) {
      next
    }

    kept_nodes[[length(kept_nodes) + 1]] <- leaf
    tokens <- c(tokens, token_text)

    ancestors <- xml2::xml_find_all(leaf, "ancestor-or-self::span")
    titles <- xml2::xml_attr(ancestors, "title")
    titles <- titles[!is.na(titles)]

    feature_pieces <- if (length(titles) > 0) unlist(strsplit(titles, "[[:space:]]+")) else character(0)

    lemma_values <- sub('.*?/l:(.*)$', '\\1', feature_pieces[grepl('/l:', feature_pieces)], perl = TRUE)
    pos_values <- sub('.*?/p:(.*)$', '\\1', feature_pieces[grepl('/p:', feature_pieces)], perl = TRUE)
    morph_values <- sub('.*?/m:(.*)$', '\\1', feature_pieces[grepl('/m:', feature_pieces)], perl = TRUE)

    lemmas <- c(lemmas, collapse_features(lemma_values))
    pos_tags <- c(pos_tags, collapse_features(pos_values))
    morph_tags <- c(morph_tags, collapse_features(morph_values))

    # Other layers, e.g. corenlp/ne:PER or qm/speech:direct. A span annotation
    # is an ancestor of all its tokens, so each of them gets its value.
    other <- feature_pieces[grepl("^[^/:]+/[^/:]+:", feature_pieces) & !grepl("^[^/:]+/[lpm]:", feature_pieces)]
    other_layers <- sub("^[^/:]+/([^/:]+):.*$", "\\1", other)
    other_values[[length(other_values) + 1]] <- vapply(split(sub("^[^:]*:", "", other), other_layers),
      collapse_features, "")
  }

  layer_names <- unique(unlist(lapply(other_values, names)))
  layers <- lapply(stats::setNames(layer_names, layer_names), function(layer) {
    vapply(other_values, function(values) if (layer %in% names(values)) values[[layer]] else NA_character_, "")
  })

  list(
    node = kept_nodes,
    token = tokens,
    lemma = lemmas,
    pos = pos_tags,
    morph = morph_tags,
    layers = layers
  )
}

#'
#' Parse XML annotations into linguistic layers
#'
#' Internal helper function to extract linguistic annotations (lemma, POS, morphology)
#' from XML annotation snippets returned by the KorAP API.
#'
#' @param xml_snippet XML string containing annotation data
#' @return Named list with vectors for 'token', 'lemma', 'pos', and 'morph'
#' @keywords internal
parse_xml_annotations <- function(xml_snippet) {
  if (is.null(xml_snippet) || is.na(xml_snippet) || xml_snippet == "") {
    return(list(token = character(0), lemma = character(0), pos = character(0), morph = character(0)))
  }

  doc <- tryCatch(xml2::read_html(paste0("<root>", xml_snippet, "</root>")), error = function(e) NULL)
  if (is.null(doc)) {
    return(list(token = character(0), lemma = character(0), pos = character(0), morph = character(0)))
  }

  match_node <- xml2::xml_find_first(doc, ".//span[contains(@class, 'match')]")
  if (inherits(match_node, "xml_missing")) {
    match_node <- xml2::xml_find_first(doc, ".//span")
    if (inherits(match_node, "xml_missing")) {
      return(list(token = character(0), lemma = character(0), pos = character(0), morph = character(0)))
    }
  }

  token_info <- collect_token_annotations(match_node)

  list(
    token = token_info$token,
    lemma = token_info$lemma,
    pos = token_info$pos,
    morph = token_info$morph
  )
}

#'
#' Parse XML annotations into linguistic layers with left/match/right structure
#'
#' Internal helper function to extract linguistic annotations (lemma, POS, morphology)
#' from XML annotation snippets returned by the KorAP API, split into left context,
#' match, and right context sections like the tokens field.
#'
#' @param xml_snippet XML string containing annotation data
#' @return Named list with nested structure containing left/match/right for 'atokens', 'lemma', 'pos', and 'morph'
#' @keywords internal
parse_xml_annotations_structured <- function(xml_snippet) {
  if (is.null(xml_snippet) || is.na(xml_snippet) || xml_snippet == "") {
    empty_result <- list(left = character(0), match = character(0), right = character(0))
    return(list(
      atokens = empty_result,
      lemma = empty_result,
      pos = empty_result,
      morph = empty_result
    ))
  }

  doc <- tryCatch(xml2::read_html(paste0("<root>", xml_snippet, "</root>")), error = function(e) NULL)
  if (is.null(doc)) {
    empty_result <- list(left = character(0), match = character(0), right = character(0))
    return(list(
      atokens = empty_result,
      lemma = empty_result,
      pos = empty_result,
      morph = empty_result
    ))
  }

  match_node <- xml2::xml_find_first(doc, ".//span[contains(@class, 'match')]")
  if (inherits(match_node, "xml_missing")) {
    empty_result <- list(left = character(0), match = character(0), right = character(0))
    return(list(
      atokens = empty_result,
      lemma = empty_result,
      pos = empty_result,
      morph = empty_result
    ))
  }

  token_info <- collect_token_annotations(match_node)
  tokens <- token_info$token
  lemmas <- token_info$lemma
  pos_tags <- token_info$pos
  morph_tags <- token_info$morph
  nodes <- token_info$node

  if (length(tokens) == 0) {
    empty_result <- list(left = character(0), match = character(0), right = character(0))
    return(list(
      atokens = empty_result,
      lemma = empty_result,
      pos = empty_result,
      morph = empty_result
    ))
  }

  mark_flags <- vapply(nodes, function(n) {
    !inherits(xml2::xml_find_first(n, "ancestor::mark"), "xml_missing")
  }, logical(1))

  if (any(mark_flags)) {
    first_idx <- which(mark_flags)[1]
    last_idx <- tail(which(mark_flags), 1)
  } else {
    first_idx <- 1
    last_idx <- length(tokens)
  }

  sections <- rep("match", length(tokens))
  if (first_idx > 1) {
    sections[seq_len(first_idx - 1)] <- "left"
  }
  if (last_idx < length(tokens)) {
    sections[seq(from = last_idx + 1, to = length(tokens))] <- "right"
  }

  subset_by_section <- function(values, section) {
    idx <- sections == section
    if (!any(idx)) {
      return(character(0))
    }
    values[idx]
  }

  atokens <- list(
    left = subset_by_section(tokens, "left"),
    match = subset_by_section(tokens, "match"),
    right = subset_by_section(tokens, "right")
  )

  lemma <- list(
    left = subset_by_section(lemmas, "left"),
    match = subset_by_section(lemmas, "match"),
    right = subset_by_section(lemmas, "right")
  )

  pos <- list(
    left = subset_by_section(pos_tags, "left"),
    match = subset_by_section(pos_tags, "match"),
    right = subset_by_section(pos_tags, "right")
  )

  morph <- list(
    left = subset_by_section(morph_tags, "left"),
    match = subset_by_section(morph_tags, "match"),
    right = subset_by_section(morph_tags, "right")
  )

  c(list(
    atokens = atokens,
    lemma = lemma,
    pos = pos,
    morph = morph
  ), lapply(token_info$layers, function(values) list(
    left = subset_by_section(values, "left"),
    match = subset_by_section(values, "match"),
    right = subset_by_section(values, "right")
  )))
}

#' Fetch annotations for all collected matches
#'
#' `r lifecycle::badge("experimental")`
#'
#' **`fetchAnnotations`** fetches token and span annotations
#' for all matches in the `@collectedMatches` slot
#' of a KorAPQuery object and adds annotation columns directly to the `@collectedMatches`
#' data frame. The method uses the `matchID` from collected matches.
#'
#' **Important**: For copyright-restricted corpora, users must be authorized via [auth()]
#' and the initial corpus query must have `metadataOnly = FALSE` to ensure snippets are
#' available for annotation parsing.
#'
#' The method parses XML snippet annotations and adds linguistic columns to the data frame:
#' - `pos`: data frame with `left`, `match`, `right` columns, each containing list vectors of part-of-speech tags
#' - `lemma`: data frame with `left`, `match`, `right` columns, each containing list vectors of lemmas
#' - `morph`: data frame with `left`, `match`, `right` columns, each containing list vectors of morphological tags
#' - `atokens`: data frame with `left`, `match`, `right` columns, each containing list vectors of token text (from annotations)
#' - `annotation_snippet`: original XML snippet from the annotation API
#' - one further column for each other annotation layer, named after the layer, e.g.
#'   `ne` for named entities (`corenlp/ne`) or `speech` for direct speech (`qm/speech`).
#'   Span annotations are given for each token they cover: every token of a
#'   direct speech gets `direct`. Adjacent spans with the same value, like two
#'   adjacent person names, are thus not told apart.
#'
#' Foundries that only annotate spans, like `qm`, have no token boundaries of
#' their own: combine them with a token foundry, e.g. `foundry = c("tt", "qm")`.
#'
#' @family corpus search functions
#' @concept Annotations
#'
#' @param kqo object obtained from [corpusQuery()] with collected matches. Note: the original corpus query should have `metadataOnly = FALSE` for annotation parsing to work.
#' @param foundry character vector of the foundries to fetch annotations from (default: "tt" for TreeTagger),
#'   e.g. `c("tt", "corenlp")` for TreeTagger tags and CoreNLP named entities
#' @param overwrite logical; if TRUE, re-fetch and replace any existing
#'   annotation columns. If FALSE (default), only add missing annotation layers
#'   and preserve already fetched ones (e.g., keep POS/lemma from a previous
#'   foundry while adding morph from another).
#' @param verbose print progress information if true
#' @return The updated `kqo` object with annotation columns
#' like `pos`, `lemma`, `morph` (and `atokens` and `annotation_snippet`)
#' in the `@collectedMatches` slot. Each column is a data frame
#' with `left`, `match`, and `right` columns containing list vectors of annotations
#' for the left context, matched tokens, and right context, respectively.
#' The original XML snippet for each match is also stored in `annotation_snippet`.
#'
#' @examples
#' \dontrun{
#'
#' # Fetch annotations for matches using TreeTagger foundry
#' # Note: Authorization required for copyright-restricted corpora
#' q <- KorAPConnection() |>
#'   auth() |>
#'   corpusQuery("Ameisenplage", metadataOnly = FALSE) |>
#'   fetchNext(maxFetch = 10) |>
#'   fetchAnnotations()
#'
#' # Access linguistic annotations for match i:
#' pos_tags <- q@collectedMatches$pos
#' # Data frame with left/match/right columns for POS tags
#' lemmas <- q@collectedMatches$lemma
#' # Data frame with left/match/right columns for lemmas
#' morphology <- q@collectedMatches$morph
#' # Data frame with left/match/right columns for morphological tags
#' atokens <- q@collectedMatches$atokens
#' # Data frame with left/match/right columns for annotation token text
#' # Original XML snippet for match i
#' raw_snippet <- q@collectedMatches$annotation_snippet[[i]]
#'
#' # Access specific components:
#' # POS tags for the matched tokens in match i
#' match_pos <- q@collectedMatches$pos$match[[i]]
#' # Lemmas for the left context in match i
#' left_lemmas <- q@collectedMatches$lemma$left[[i]]
#' # Token text for the right context in match i
#' right_tokens <- q@collectedMatches$atokens$right[[i]]
#'
#' # Use a different foundry (e.g., MarMoT)
#' q <- KorAPConnection() |>
#'   auth() |>
#'   corpusQuery("Ameisenplage", metadataOnly = FALSE) |>
#'   fetchNext(maxFetch = 10) |>
#'   fetchAnnotations(foundry = "marmot")
#' q@collectedMatches$pos$left[1] # POS tags for the left context of the first match
#'
#' # Search for complete person-name spans, including multi-token names,
#' # in freely accessible DeReKo texts (2026-III or later).
#' dereko <- KorAPConnection()
#' sampleVC <- "corpusSigle = WPD17 & textSigle = /.*98721/ & availability = /CC.*/"
#' q <- corpusQuery(dereko, "<corenlp/ne=PER>", vc = sampleVC, metadataOnly = FALSE) |>
#'   fetchNext(maxFetch = 10) |>
#'   fetchAnnotations(foundry = c("tt", "corenlp"))
#' # One row per token, grouped by the original match number
#' q |>
#'   slot("collectedMatches") |>
#'   dplyr::transmute(match = dplyr::row_number(), token = atokens$match, ne = ne$match) |>
#'   tidyr::unnest(c(token, ne))
#'
#' # Direct speech and named entities in DeLiKo@DNB
#' dnb <- KorAPConnection("https://korap.dnb.de")
#' sampleVC <- "pubDate in 2020 & textSigle = /.*05/"
#' q <- corpusQuery(dnb, "<qm/speech=direct>", vc = sampleVC, metadataOnly = FALSE) |>
#'   fetchNext(maxFetch = 10) |>
#'   fetchAnnotations(foundry = c("tt", "qm", "corenlp"))
#' q |>
#'   slot("collectedMatches") |>
#'   dplyr::transmute(match = dplyr::row_number(), token = atokens$match, speech = speech$match) |>
#'   tidyr::unnest(c(token, speech))
#' }
#' @export
setMethod("fetchAnnotations", "KorAPQuery", function(kqo,
																											 foundry = "tt",
																											 overwrite = FALSE,
																											 verbose = kqo@korapConnection@verbose) {
	if (is.null(kqo@collectedMatches) ||
			nrow(kqo@collectedMatches) == 0) {
		warning("No collected matches found. Please run fetchNext() or fetchAll() first.")
		return(kqo)
	}

  if (!is.character(foundry) || length(foundry) == 0 || anyNA(foundry) || !all(nzchar(foundry))) {
    stop("foundry must be a character vector of foundry names, e.g. c(\"tt\", \"corenlp\").", call. = FALSE)
  }

  df <- kqo@collectedMatches
  kco <- kqo@korapConnection
  original_columns <- colnames(df)

  # Initialize annotation columns as data frames (like tokens field)
  # Create the structure more explicitly to avoid assignment issues
  nrows <- nrow(df)

  # Pre-compute the empty character vector list to avoid repeated computation
  empty_char_list <- I(replicate(nrows, character(0), simplify = FALSE))

  # Helper function to create annotation data frame structure
  create_annotation_df <- function(empty_list) {
    data.frame(
      left = empty_list,
      match = empty_list,
      right = empty_list,
      stringsAsFactors = FALSE
    )
  }

  # Track which annotation columns already existed to decide overwrite behavior
  existing_types <- list(
    pos = "pos" %in% colnames(df),
    lemma = "lemma" %in% colnames(df),
    morph = "morph" %in% colnames(df),
    atokens = "atokens" %in% colnames(df),
    annotation_snippet = "annotation_snippet" %in% colnames(df)
  )

  # Initialize annotation columns using the helper function
  annotation_types <- c("pos", "lemma", "morph", "atokens")
  for (type in annotation_types) {
    if (overwrite || !existing_types[[type]]) {
      df[[type]] <- create_annotation_df(empty_char_list)
    }
  }

  if (overwrite || !existing_types$annotation_snippet) {
  	df$annotation_snippet <- rep(NA_character_, nrows)  # Fixed line
  }

  # Initialize timing for ETA calculation
  start_time <- Sys.time()
  if (verbose) {
    log_info(verbose, paste("Starting to fetch annotations for", nrows, "matches\n"))
  }

  # Helper to decide if existing annotation row is effectively empty
  is_empty_annotation_row <- function(ann_df, row_index) {
    if (is.null(ann_df) || nrow(ann_df) < row_index) return(TRUE)
    left_val <- ann_df$left[[row_index]]
    match_val <- ann_df$match[[row_index]]
    right_val <- ann_df$right[[row_index]]
    all(
      (is.null(left_val) || (length(left_val) == 0) || all(is.na(left_val))),
      (is.null(match_val) || (length(match_val) == 0) || all(is.na(match_val))),
      (is.null(right_val) || (length(right_val) == 0) || all(is.na(right_val)))
    )
  }

  for (i in seq_len(nrow(df))) {
    # ETA logging
    if (verbose && i > 1) {
      eta_info <- calculate_eta(i, nrows, start_time)
      log_info(verbose, paste("Fetching annotations for match", i, "of", nrows, eta_info, "\n"))
    }
    # Use matchID if available, otherwise fall back to constructing from matchStart/matchEnd
    if ("matchID" %in% colnames(df) && !is.na(df$matchID[i])) {
      # matchID format: "match-match-A00/JUN/39609-p202-203" or encrypted format like
      # "match-DNB10/CSL/80400-p2343-2344x_MinDOhu_P6dd2MMZJyyus_7MairdKnr1LxY07Cya-Ow"
      # Extract document path and position, handling both regular and encrypted formats

      # More flexible regex to extract the document path with position and encryption
      # Look for pattern: match-(...)-p(\d+)-(\d+)(.*) where (.*) is the encrypted part
      # We need to capture the entire path including the encrypted suffix
      match_result <- regexpr("match-(.+?-p\\d+-\\d+.*)", df$matchID[i], perl = TRUE)

      if (match_result > 0) {
        # Extract the complete path including encryption (everything after "match-")
        doc_path_with_pos_and_encryption <- gsub("^match-(.+)$", "\\1", df$matchID[i], perl = TRUE)
        # Convert the dash before position to slash, but keep everything after the position
        match_path <- gsub("-p(\\d+-\\d+.*)", "/p\\1", doc_path_with_pos_and_encryption)
        # Use httr2 to construct URL safely
        base_url <- paste0(kco@apiUrl, "corpus/", match_path)
        req <- annotation_request_url(base_url, foundry)
      } else {
        # If regex fails, fall back to the old method with httr2
        # Format numbers to avoid scientific notation
        match_start <- format(df$matchStart[i], scientific = FALSE)
        match_end <- format(df$matchEnd[i], scientific = FALSE)
        base_url <- paste0(kco@apiUrl, "corpus/", df$textSigle[i], "/", "p", match_start, "-", match_end)
        req <- annotation_request_url(base_url, foundry)
      }
    } else {
      # Fallback to the old method with httr2
      # Format numbers to avoid scientific notation
      match_start <- format(df$matchStart[i], scientific = FALSE)
      match_end <- format(df$matchEnd[i], scientific = FALSE)
      base_url <- paste0(kco@apiUrl, "corpus/", df$textSigle[i], "/", "p", match_start, "-", match_end)
      req <- annotation_request_url(base_url, foundry)
    }

    tryCatch({
      res <- apiCall(kco, req, verbose = verbose)

      if (!is.null(res)) {
        # Store the raw annotation snippet (respect overwrite flag)
        if (overwrite || !existing_types$annotation_snippet || is.null(df$annotation_snippet[[i]]) || is.na(df$annotation_snippet[[i]])) {
          df$annotation_snippet[[i]] <- if (is.list(res) && "snippet" %in% names(res)) res$snippet else NA
        }

        # Parse XML annotations if snippet is available
        if (is.list(res) && "snippet" %in% names(res)) {
          parsed_annotations <- parse_xml_annotations_structured(res$snippet)

          # Store the parsed linguistic data in data frame format (like tokens)
          # Use individual assignment to avoid data frame mismatch errors
          tryCatch({
            # Assign POS annotations
            if (overwrite || !existing_types$pos || is_empty_annotation_row(df$pos, i)) {
              df$pos$left[i] <- list(parsed_annotations$pos$left)
              df$pos$match[i] <- list(parsed_annotations$pos$match)
              df$pos$right[i] <- list(parsed_annotations$pos$right)
            }

            # Assign lemma annotations
            if (overwrite || !existing_types$lemma || is_empty_annotation_row(df$lemma, i)) {
              df$lemma$left[i] <- list(parsed_annotations$lemma$left)
              df$lemma$match[i] <- list(parsed_annotations$lemma$match)
              df$lemma$right[i] <- list(parsed_annotations$lemma$right)
            }

            # Assign morphology annotations
            if (overwrite || !existing_types$morph || is_empty_annotation_row(df$morph, i)) {
              df$morph$left[i] <- list(parsed_annotations$morph$left)
              df$morph$match[i] <- list(parsed_annotations$morph$match)
              df$morph$right[i] <- list(parsed_annotations$morph$right)
            }

            # Assign token annotations
            if (overwrite || !existing_types$atokens || is_empty_annotation_row(df$atokens, i)) {
              df$atokens$left[i] <- list(parsed_annotations$atokens$left)
              df$atokens$match[i] <- list(parsed_annotations$atokens$match)
              df$atokens$right[i] <- list(parsed_annotations$atokens$right)
            }

            # Further layers (e.g. ne, speech) get columns named after the layer.
            for (layer in setdiff(names(parsed_annotations), annotation_types)) {
              if (layer %in% names(df) && !is.data.frame(df[[layer]])) next
              if (!layer %in% names(df)) df[[layer]] <- create_annotation_df(empty_char_list)
              if (overwrite || !layer %in% original_columns || is_empty_annotation_row(df[[layer]], i)) {
                df[[layer]]$left[i] <- list(parsed_annotations[[layer]]$left)
                df[[layer]]$match[i] <- list(parsed_annotations[[layer]]$match)
                df[[layer]]$right[i] <- list(parsed_annotations[[layer]]$right)
              }
            }
          }, error = function(assign_error) {
            # Set empty character vectors on assignment error using list assignment
            if (overwrite || !existing_types$pos) {
              df$pos$left[i] <<- list(character(0))
              df$pos$match[i] <<- list(character(0))
              df$pos$right[i] <<- list(character(0))
            }

            if (overwrite || !existing_types$lemma) {
              df$lemma$left[i] <<- list(character(0))
              df$lemma$match[i] <<- list(character(0))
              df$lemma$right[i] <<- list(character(0))
            }

            if (overwrite || !existing_types$morph) {
              df$morph$left[i] <<- list(character(0))
              df$morph$match[i] <<- list(character(0))
              df$morph$right[i] <<- list(character(0))
            }

            if (overwrite || !existing_types$atokens) {
              df$atokens$left[i] <<- list(character(0))
              df$atokens$match[i] <<- list(character(0))
              df$atokens$right[i] <<- list(character(0))
            }
          })
        } else {
          # No snippet available, store empty vectors
          if (overwrite || !existing_types$pos) {
            df$pos$left[i] <- list(character(0))
            df$pos$match[i] <- list(character(0))
            df$pos$right[i] <- list(character(0))
          }

          if (overwrite || !existing_types$lemma) {
            df$lemma$left[i] <- list(character(0))
            df$lemma$match[i] <- list(character(0))
            df$lemma$right[i] <- list(character(0))
          }

          if (overwrite || !existing_types$morph) {
            df$morph$left[i] <- list(character(0))
            df$morph$match[i] <- list(character(0))
            df$morph$right[i] <- list(character(0))
          }

          if (overwrite || !existing_types$atokens) {
            df$atokens$left[i] <- list(character(0))
            df$atokens$match[i] <- list(character(0))
            df$atokens$right[i] <- list(character(0))
          }
        }
      } else {
        # Store NAs for failed requests
        if (overwrite || !existing_types$pos) {
          df$pos$left[i] <- list(NA)
          df$pos$match[i] <- list(NA)
          df$pos$right[i] <- list(NA)
        }

        if (overwrite || !existing_types$lemma) {
          df$lemma$left[i] <- list(NA)
          df$lemma$match[i] <- list(NA)
          df$lemma$right[i] <- list(NA)
        }

        if (overwrite || !existing_types$morph) {
          df$morph$left[i] <- list(NA)
          df$morph$match[i] <- list(NA)
          df$morph$right[i] <- list(NA)
        }

        if (overwrite || !existing_types$atokens) {
          df$atokens$left[i] <- list(NA)
          df$atokens$match[i] <- list(NA)
          df$atokens$right[i] <- list(NA)
        }
        if (overwrite || !existing_types$annotation_snippet) {
          df$annotation_snippet[[i]] <- NA
        }
      }
    }, error = function(e) {
      # Store NAs for failed requests
      if (overwrite || !existing_types$pos) {
        df$pos$left[i] <- list(NA)
        df$pos$match[i] <- list(NA)
        df$pos$right[i] <- list(NA)
      }

      if (overwrite || !existing_types$lemma) {
        df$lemma$left[i] <- list(NA)
        df$lemma$match[i] <- list(NA)
        df$lemma$right[i] <- list(NA)
      }

      if (overwrite || !existing_types$morph) {
        df$morph$left[i] <- list(NA)
        df$morph$match[i] <- list(NA)
        df$morph$right[i] <- list(NA)
      }

      if (overwrite || !existing_types$atokens) {
        df$atokens$left[i] <- list(NA)
        df$atokens$match[i] <- list(NA)
        df$atokens$right[i] <- list(NA)
      }
      if (overwrite || !existing_types$annotation_snippet) {
        df$annotation_snippet[[i]] <- NA
      }
    })
  }

  # A new layer column, e.g. ne, gets NA for each token of matches without that layer.
  new_layers <- setdiff(names(df)[vapply(df, is.data.frame, NA)], c(annotation_types, original_columns))
  for (layer in new_layers) {
    for (i in seq_len(nrows)) {
      if (!is_empty_annotation_row(df[[layer]], i)) next
      for (section in c("left", "match", "right")) {
        df[[layer]][[section]][i] <- list(rep(NA_character_, length(df$atokens[[section]][[i]])))
      }
    }
  }

  # Validate data frame structure before assignment
  if (nrow(df) != nrow(kqo@collectedMatches)) {
  }

  # Update the collectedMatches with annotation data
  tryCatch({
    kqo@collectedMatches <- df
  }, error = function(assign_error) {
    # Try a safer approach: add columns individually
    tryCatch({
      kqo@collectedMatches$pos <- df$pos
      kqo@collectedMatches$lemma <- df$lemma
      kqo@collectedMatches$morph <- df$morph
      kqo@collectedMatches$atokens <- df$atokens
      kqo@collectedMatches$annotation_snippet <- df$annotation_snippet
    }, error = function(col_error) {
      warning("Failed to add annotation data to collectedMatches")
    })
  })

  if (verbose) {
    elapsed_time <- Sys.time() - start_time
    log_info(verbose, paste("Finished fetching annotations for", nrows, "matches in", format_duration(as.numeric(elapsed_time, units = "secs")), "\n"))
  }

  return(kqo)
})

#' Query frequencies of search expressions in virtual corpora
#'
#' **`frequencyQuery`** combines [corpusQuery()], [corpusStats()] and
#' [ci()] to compute a tibble with the absolute and relative frequencies and
#' confidence intervals of one or multiple search terms across one or multiple
#' virtual corpora.
#'
#' @family frequency analysis
#' @aliases frequencyQuery
#' @examples
#' \dontrun{
#'
#' KorAPConnection(verbose = TRUE) |>
#'   frequencyQuery(c("Mücke", "Schnake"), paste0("pubDate in ", 2000:2003))
#' }
#'
# @inheritParams corpusQuery
#' @param kco [KorAPConnection()] object (obtained e.g. from `KorAPConnection()`)
#' @param query corpus query string(s) (can be a vector). The query language depends on the `ql` parameter. Either `query` must be provided or `KorAPUrl`.
#' @param vc virtual corpus definition(s) (can be a vector)
#' @param conf.level confidence level of the returned confidence interval (passed through [ci()] to [prop.test()]).
#' @param as.alternatives LOGICAL that specifies if the query terms should be treated as alternatives. If `as.alternatives` is TRUE, the sum over all query hits, instead of the respective vc token sizes is used as total for the calculation of relative frequencies.
#' @param cacheAs path to an RDS file to keep the result in. If the file exists and records the same call, it is read back instead of contacting the server; otherwise the query is run and its result stored there. Unlike the connection's `cache`, this file belongs to the caller, which is what keeps an analysis reproducible once the corpus has grown or the scores have changed. Defaults to \code{NULL} (no file).
#' @inheritSection corpusQuery,KorAPConnection-method Slow queries
#' @param ... further arguments passed to or from other methods (see [corpusQuery()]), most notably `expand`, a logical that decides if `query` and `vc` parameters are expanded to all of their combinations. It defaults to `TRUE`, if `query` and `vc` have different lengths, and to `FALSE` otherwise.
#' @param dispersionBy Optional [corpusPartition()] table or named list of tables.
#'   Adds a `dispersion` list column computed by [dispersionQuery()]. Each
#'   partition's base corpus must match the frequency row's `vc`.
#' @param dispersionFunctions Named list of replaceable dispersion functions;
#'   see [defaultDispersionFunctions()].
#' @param dispersionExactFrequencies Use exact part counts for the optional
#'   dispersion analysis; `FALSE` uses metadata sampling.
#' @param searchHitsSampleLimit Maximum number of metadata hits to download for
#'   the optional dispersion analysis; see [dispersionQuery()].
#' @param seed Seed for optional dispersion sampling.
#' @export
#'
#' @return A tibble, with each row containing the following result columns for query and vc combinations:
#'   - **query**: the query string used for the frequency analysis.
#'   - **variant**: query-vector names, when supplied, for display labels.
#'   - **as.alternatives**: denominator mode, retained for plotting helpers.
#'   - **totalResults**: absolute frequency of query matches in the vc.
#'   - **vc**: virtual corpus used for the query.
#'   - **queryDuration**: client-side duration of the request in seconds.
#'   - **webUIRequestUrl**: URL of the corresponding web UI request with respect to query and vc.
#'   - **total**: total number of words in vc.
#'   - **f**: relative frequency of query matches in the vc.
#'   - **conf.low**: lower bound of the confidence interval for the relative frequency, given `conf.level`.
#'   - **conf.high**: upper bound of the confidence interval for the relative frequency, given `conf.level`.

setMethod(
  "frequencyQuery", "KorAPConnection",
  function(kco, query, vc = "", conf.level = 0.95, as.alternatives = FALSE,
           cacheAs = NULL, dispersionBy = NULL,
           dispersionFunctions = defaultDispersionFunctions(),
           dispersionExactFrequencies = TRUE, searchHitsSampleLimit = 20000,
           seed = 7, ...) {
    cacheRecord <- NULL
    if (!is.null(cacheAs)) {
      cacheAs <- cacheAsFileName(cacheAs)
      inactive <- if (is.null(dispersionBy)) c("dispersionBy", "dispersionFunctions",
        "dispersionExactFrequencies", "searchHitsSampleLimit", "seed") else character()
      cacheRecord <- cacheAsRecord(environment(), list(...), kco, ignore = inactive)
      cached <- readCacheAs(cacheAs, kco, cacheRecord, "frequency query")
      if (!is.null(cached)) {
        saved <- attr(cached, cacheAsAttribute)$parameters
        if (!is.null(saved$as.alternatives)) {
          cached <- frequencyResultMetadata(cached, saved$query, saved$as.alternatives)
        }
        return(cached)
      }
    }

    result <- (if (as.alternatives) {
      corpusQuery(kco, query, vc, metadataOnly = TRUE, as.df = TRUE, ...) |>
        group_by(vc) |>
        mutate(total = sum(totalResults))
    } else {
      corpusQuery(kco, query, vc, metadataOnly = TRUE, as.df = TRUE, ...) |>
        mutate(total = corpusStats(kco, vc = vc, as.df = TRUE)$tokens)
    }) |>
      ci(conf.level = conf.level)
    result <- frequencyResultMetadata(result, query, as.alternatives)

    if (!is.null(dispersionBy)) {
      partitions <- if (inherits(dispersionBy, "KorAPCorpusPartition")) list(dispersionBy) else dispersionBy
      dots <- list(...)
      result$dispersion <- lapply(seq_len(nrow(result)), function(i) {
        if (!is.list(partitions) || !length(partitions) ||
            !all(vapply(partitions, function(part) identical(attr(part, "partition")$baseVc,
                                                           unname(result$vc[i])), logical(1)))) {
          stop("dispersionBy partitions must use the frequency row's vc as their base corpus.", call. = FALSE)
        }
        dispersionQuery(kco, query = result$query[i], partitions = dispersionBy,
          scoreFunctions = dispersionFunctions,
          exactFrequencies = dispersionExactFrequencies,
          searchHitsSampleLimit = searchHitsSampleLimit, seed = seed,
          ql = if (is.null(dots$ql)) "poliqarp" else dots$ql)
      })
    }

    if (!is.null(cacheAs)) {
      writeCacheAs(cacheAs, kco, cacheRecord, "frequency query", result)
    }
    result
  }
)

#' buildWebUIRequestUrlFromString
#'
#' @rdname KorAPQuery-class
#' @importFrom urltools url_encode
#' @export
buildWebUIRequestUrlFromString <- function(KorAPUrl,
                                           query,
                                           vc = "",
                                           ql = "poliqarp") {
  if ("KorAPConnection" %in% class(KorAPUrl)) {
    KorAPUrl <- KorAPUrl@KorAPUrl
  }

  request <-
    paste0(
      "?q=",
      urltools::url_encode(enc2utf8(as.character(query))),
      ifelse(vc != "",
        paste0("&cq=", urltools::url_encode(enc2utf8(vc))),
        ""
      ),
      "&ql=",
      ql
    )
  paste0(KorAPUrl, request)
}

#' buildWebUIRequestUrl
#'
#' @rdname KorAPQuery-class
#' @importFrom httr2 url_parse
#' @export
buildWebUIRequestUrl <- function(kco,
                                 query = if (missing(KorAPUrl)) {
                                   stop("At least one of the parameters query and KorAPUrl must be specified.", call. = FALSE)
                                 } else {
                                   httr2::url_parse(KorAPUrl)$query$q
                                 },
                                 vc = if (missing(KorAPUrl)) "" else httr2::url_parse(KorAPUrl)$query$cq,
                                 KorAPUrl,
                                 ql = if (missing(KorAPUrl)) "poliqarp" else httr2::url_parse(KorAPUrl)$query$ql) {
  buildWebUIRequestUrlFromString(kco@KorAPUrl, query, vc, ql)
}

#' format()
#' @rdname KorAPQuery-class
#' @param x KorAPQuery object
#' @param ... further arguments passed to or from other methods
#' @importFrom urltools param_get url_decode
#' @export
format.KorAPQuery <- function(x, ...) {
  cat("<KorAPQuery>\n")
  q <- x
  param <- urltools::param_get(q@request) |> lapply(urltools::url_decode)
  cat("           Query: ", param$q, "\n")
  if (!is.null(param$cq) && param$cq != "") {
    cat("  Virtual corpus: ", param$cq, "\n")
  }
  if (!is.null(q@collectedMatches)) {
    cat("==============================================================================================================", "\n")
    print(summary(q@collectedMatches))
    cat("==============================================================================================================", "\n")
  }
  cat("   Total results: ", q@totalResults, "\n")
  cat(" Fetched results: ", q@nextStartIndex, "\n")
  if (!is.null(q@collectedMatches) && "pos" %in% colnames(q@collectedMatches)) {
    successful_annotations <- sum(!is.na(q@collectedMatches$annotation_snippet))
    parsed_annotations <- sum(!is.na(q@collectedMatches$pos))
    cat("     Annotations: ", successful_annotations, " of ", nrow(q@collectedMatches), " matches")
    if (parsed_annotations > 0) {
      cat(" (", parsed_annotations, " with parsed linguistic data)")
    }
    cat("\n")
  }
}

#' show()
#'
#' @rdname KorAPQuery-class
#' @param object KorAPQuery object
#' @export
setMethod("show", "KorAPQuery", function(object) {
  format(object)
  invisible(object)
})
