setGeneric("collocationScoreQuery", function(kco, ...)  standardGeneric("collocationScoreQuery") )

## quiets concerns of R CMD check re: the .'s that appear in pipelines
utils::globalVariables(c("."))


#' Query frequencies of a node and a collocate and calculate collocation association scores
#'
#' @aliases collocationScoreQuery
#'
#' @description
#' Computes various collocation association scores
#' based on [frequencyQuery()]s for a target word and a collocate.
#'
#' @param kco [KorAPConnection()] object (obtained e.g. from `KorAPConnection()`
#' @param node               target word or query as a single character string
#' @param collocate          character vector of one or more collocates of the target word
#' @param vc                 character vector describing the virtual corpus or corpora in which the query should be performed. An empty string (default) means the whole corpus, as far as it is license-wise accessible.
#' @param lemmatizeNodeQuery      logical, set to TRUE if node query should be lemmatized, i.e. `x -> [tt/l=x]`
#' @param lemmatizeCollocateQuery logical, set to TRUE if collocate query should be lemmatized, i.e. `x -> [tt/l=x]`
#' @param leftContextSize    size of the left context window
#' @param rightContextSize   size of the right context window. If both are 0, the
#'   collocate is what the node query focuses on, see [collocationAnalysis()].
#' @param scoreFunctions     named list of score functions of the form function(O1, O2, O, N, E, window_size), see e.g. [pmi]
#' @param smoothingConstant  smoothing constant will be added to all observed values
#' @param observed           if collocation frequencies are already known (or estimated from a sample) they can be passed as a vector here, otherwise: NA
#' @param ignoreCollocateCase     logical, set to TRUE if collocate case should be ignored
#' @param reference          only with `leftContextSize = rightContextSize = 0`: a query
#'   for the population that the collocates are drawn from, focusing on a class
#'   like `node`, e.g. `focus(1: dependency(spacy/d=oa: {1:[tt/p=NN]}, []))` for the
#'   noun objects of any verb. `N` is then the number of its matches and `O2` the
#'   number of those with the collocate, instead of the corpus size and the
#'   corpus frequency of the collocate. The node query must match a subset of it.
#'   See the section on syntactic relations in [collocationAnalysis()].
#' @param withinSpan         KorAP span specification (see <https://korap.ids-mannheim.de/doc/ql/poliqarp-plus?embedded=true#spans>) for collocations to be searched within. Defaults to `base/s=s`.
#' @param cacheAs path to an RDS file to keep the result in. If the file exists and records the same call, it is read back instead of contacting the server; otherwise the query is run and its result stored there. Unlike the connection's `cache`, this file belongs to the caller, which is what keeps an analysis reproducible once the corpus has grown or the scores have changed. Defaults to \code{NULL} (no file).
#'
#' @return tibble with query KorAP web request URL, all observed values and association scores
#'
#' @family collocation analysis functions
#'
#' @examples
#' \dontrun{
#'
#' KorAPConnection(verbose = TRUE) |>
#'   collocationScoreQuery("Grund", "triftiger")
#' }
#'
#' \dontrun{
#'
#' KorAPConnection(verbose = TRUE) |>
#' collocationScoreQuery("Grund", c("guter", "triftiger"),
#'    scoreFunctions = list(localMI = function(O1, O2, O, N, E, window_size) { O * log2(O/E) }) )
#' }
#'
#' \dontrun{
#'
#' library(highcharter)
#' library(tidyr)
#' KorAPConnection(verbose = TRUE) |>
#'   collocationScoreQuery("Team", "agil", vc = paste("pubDate in", c(2014:2018)),
#'                         lemmatizeNodeQuery = TRUE, lemmatizeCollocateQuery = TRUE) |>
#'                          pivot_longer(14:last_col(), names_to = "measure", values_to = "score") |>
#'   hchart(type="spline", hcaes(label, score, group=measure)) |>
#'   hc_add_onclick_korap_search()
#' }
#'
#' @importFrom tidyr pivot_longer
#' @export
setMethod("collocationScoreQuery", "KorAPConnection",
          function(kco,
                   node,
                   collocate,
                   vc = "",
                   lemmatizeNodeQuery = FALSE,
                   lemmatizeCollocateQuery = FALSE,
                   leftContextSize = 5,
                   rightContextSize = 5,
                   scoreFunctions = defaultAssociationScoreFunctions(),
                   smoothingConstant = .5,
                   observed = NA,
                   ignoreCollocateCase = FALSE,
                   withinSpan = "base/s=s",
                   reference = NULL,
                   cacheAs = NULL
          ) {
            cacheRecord <- NULL
            if (!is.null(cacheAs)) {
              cacheAs <- cacheAsFileName(cacheAs)
              cacheRecord <- cacheAsRecord(environment(), NULL, kco)
              cached <- readCacheAs(cacheAs, kco, cacheRecord, "collocation scores")
              if (!is.null(cached)) {
                return(cached)
              }
            }

            # https://stackoverflow.com/questions/8096313/no-visible-binding-for-global-variable-note-in-r-cmd-check
            O1 <- O2 <- O <- N <- E <- w <- 0

            combinations <- tidyr::expand_grid(
              collocate_index = seq_along(collocate),
              vc_index = seq_along(vc)
            )
            combinations$collocate <- collocate[combinations$collocate_index]
            combinations$vc <- vc[combinations$vc_index]

            if (length(observed) == length(collocate)) {
              observed <- observed[combinations$collocate_index]
            } else if (length(observed) == length(vc)) {
              observed <- observed[combinations$vc_index]
            } else if (!length(observed) %in% c(1, nrow(combinations))) {
              stop(
                "`observed` must have length 1, length(collocate), ",
                "length(vc), or length(collocate) * length(vc).",
                call. = FALSE
              )
            }

            query <- buildCollocationQuery(node,
                                           combinations$collocate,
                                           lemmatizeNodeQuery,
                                           lemmatizeCollocateQuery,
                                           leftContextSize,
                                           rightContextSize,
                                           ignoreCollocateCase,
                                           withinSpan)

            nodeFrequency <- frequencyQuery(
              kco,
              lemmatizeWordQuery(node, lemmatizeNodeQuery),
              vc,
              expand = FALSE
            )
            if (is.null(reference)) {
              collocateFrequency <- frequencyQuery(
                kco,
                lemmatizeWordQuery(combinations$collocate, lemmatizeCollocateQuery),
                combinations$vc,
                expand = FALSE
              )
              population <- nodeFrequency$total[combinations$vc_index]
            } else {
              if (leftContextSize > 0 || rightContextSize > 0) {
                stop("reference requires leftContextSize = rightContextSize = 0.", call. = FALSE)
              }
              collocateFrequency <- frequencyQuery(
                kco,
                buildCollocationQuery(reference, combinations$collocate, FALSE, lemmatizeCollocateQuery,
                                      0, 0, ignoreCollocateCase),
                combinations$vc,
                expand = FALSE
              )
              population <- frequencyQuery(kco, reference, vc, expand = FALSE)$totalResults[combinations$vc_index]
            }
            collocationFrequency <- if (is.na(observed[1])) {
              frequencyQuery(kco, query, combinations$vc, expand = FALSE)
            } else {
              NULL
            }

            result <- tibble(
              node = node,
              collocate = combinations$collocate,
              # the names the caller gave their virtual corpora, where there
              # are any, rather than a label guessed from the definitions
              label = vcLabelsOrGuess(vc)[combinations$vc_index],
              vc = combinations$vc,
              query = query,
              webUIRequestUrl = if (is.na(observed[1]))
                collocationFrequency$webUIRequestUrl
              else
                buildWebUIRequestUrl(
                  kco,
                  buildCollocationQuery(
                    removeWithinSpan(node, withinSpan),
                    combinations$collocate,
                    lemmatizeNodeQuery,
                    lemmatizeCollocateQuery,
                    leftContextSize,
                    rightContextSize,
                    ignoreCollocateCase,
                    withinSpan
                  ),
                  combinations$vc
                ),
              # a collocate in the focused match takes up its one position
              w = max(1, leftContextSize + rightContextSize),
              leftContextSize,
              rightContextSize,
              N = population + smoothingConstant,
              O = as.double(if (is.na(observed[1])) collocationFrequency$totalResults else observed) + smoothingConstant,
              O1 = nodeFrequency$totalResults[combinations$vc_index] + smoothingConstant,
              O2 = collocateFrequency$totalResults + smoothingConstant,
              E = w * as.double(O1) * O2 / N
            ) %>%
              mutate(!!! lapply(scoreFunctions, mapply, .$O1, .$O2, .$O, .$N, .$E, .$w))

            if (!is.null(cacheAs)) {
              writeCacheAs(cacheAs, kco, cacheRecord, "collocation scores", result)
            }
            result
          })

# #' @export
buildCollocationQuery <- function(                   node,
                                                     collocate,
                                                     lemmatizeNodeQuery = FALSE,
                                                     lemmatizeCollocateQuery = FALSE,
                                                     leftContextSize = 5,
                                                     rightContextSize = 5,
                                                     ignoreCollocateCase = FALSE,
                                                     withinSpan = "base/s=s"
) {
  if (lemmatizeNodeQuery) {
    node <- lemmatizeWordQuery(node)
  }

  if (ignoreCollocateCase) {
    collocate <- ignoreCollocateCaseWordQuery(collocate)
  }

  if (lemmatizeCollocateQuery) {
    collocate <- lemmatizeWordQuery(collocate)
  }

  # Without any context, the collocate is what the node focuses on, e.g. the
  # object in focus(1: dependency(spacy/d=oa: {1:[tt/p=NN]}, [tt/l=machen])).
  if (leftContextSize <= 0 && rightContextSize <= 0) {
    return(unname(mapply(replaceFocusedClass, node, collocate)))
  }

  query <- ""

  if (leftContextSize > 0) {
    query <-
      paste0(collocate,
             if (leftContextSize > 1) paste0(" []{0,", leftContextSize - 1, "} ") else " ",
             node,
             if (rightContextSize > 0)  " | ")
  }

  if (rightContextSize > 0) {
    query <-
      paste0(query, node,
             if (rightContextSize > 1) paste0(" []{0,", rightContextSize - 1, "} ") else " ", collocate)
  }

  if(!is.null(withinSpan) && !is.na(withinSpan) && nchar(withinSpan) > 0) {
    query <- sprintf("contains(<%s>, (%s))", withinSpan, query)
  }

  query
}

#' Require a collocate in the class that the focus of a node query selects
#'
#' The collocate is added to the conditions of the class, so that the result
#' matches a subset of what the node query matches: `{1:[tt/p=NN]}` becomes
#' `{1:[(tt/p=NN) & orth=Fehler]}`.
#'
#' @param node query with `focus(n: ...)` around a class `{n: ...}`, or with
#'   `focus(...)` around an unnumbered class `{...}`, that holds a single token
#' @param collocate word form, possibly with a flag such as `/i`, or a token query
#'   such as `[tt/l=Fehler]`
#' @return the node query with the collocate required in the focused class
#' @noRd
replaceFocusedClass <- function(node, collocate) {
  usage <- paste0("With leftContextSize = rightContextSize = 0, the node query must focus on a class of a single token, ",
                  "as in focus(1: dependency(spacy/d=oa: {1:[tt/p=NN]}, [tt/l=machen])): ", node)
  focus <- regmatches(node, regexec("focus\\(\\s*(?:([0-9]+)\\s*:)?", node, perl = TRUE))[[1]]
  n <- if (length(focus) && nzchar(focus[2])) focus[2] else "1"
  start <- regexpr(paste0("\\{", n, ":"), node)
  if (start < 0 && n == "1") start <- regexpr("\\{(?![0-9])", node, perl = TRUE) # {...} is class 1, {0,3} a repetition
  if (!length(focus) || start < 0) stop(usage, call. = FALSE)
  chars <- strsplit(node, "")[[1]]
  depth <- cumsum((chars == "{") - (chars == "}"))
  end <- which(seq_along(chars) > start & depth == depth[start] - 1)[1]
  rest <- substring(node, start)
  prefix <- regmatches(rest, regexpr("\\{[0-9]*:?", rest))
  content <- trimws(substr(node, start + nchar(prefix), end - 1))
  # Only a single focused token takes up just the one position that w = 1 assumes.
  if (!grepl("^(\\[[^][]*\\]|[^][(){}|&\\s]+)$", content, perl = TRUE)) stop(usage, call. = FALSE)
  condition <- function(token) {
    if (startsWith(token, "[")) substr(token, 2, nchar(token) - 1) else paste0("orth=", token)
  }
  conditions <- condition(content)
  token <- if (nzchar(conditions)) {
    paste0("[(", conditions, ") & ", condition(collocate), "]")
  } else {
    paste0("[", condition(collocate), "]")
  }
  paste0(substr(node, 1, start - 1), prefix, token, "}", substring(node, end + 1))
}

ignoreCollocateCaseWordQuery <- function(w) {
  paste0(w, '/i')
}

lemmatizeWordQuery <- function(w, apply = TRUE) {
  if (apply)
    paste0('[tt/l=', w, ']')
  else
    w
}

#' Merge duplicate collocate rows and re-calculate association scores and URLs.
#' Useful if collocation analyses were performed separately for collocates on the
#' left and right side of a node.
#'
#' @param ... tibbles with collocate rows returned from [collocationAnalysis()]
#' @param smoothingConstant  original smoothing constant (to be added only once to the observed values)
#' @return tibble with unique collocate rows
#'
#' @importFrom dplyr bind_rows group_by summarise ungroup mutate across first everything
#' @importFrom httr2 url_modify
#' @export
mergeDuplicateCollocates <- function(..., smoothingConstant = .5) {
  # https://stackoverflow.com/questions/8096313/no-visible-binding-for-global-variable-note-in-r-cmd-check
  O1 <- O2 <- O <- N <- E <- w <- leftContextSize <- rightContextSize <- collocate <- tmp_positions <- 0

  combined_df <- bind_rows(...)

  korapUrl <- combined_df$webUIRequestUrl[1] |> httr2::url_modify(query="")

  # Group by collocate and summarize
  combined_df |>
    group_by(collocate, O2, N) |>
    summarise(
      O = sum(O) - smoothingConstant * (n()-1),
      O1 = sum(O1) - smoothingConstant * (n()-1),
      leftContextSize = sum(leftContextSize),
      rightContextSize = sum(rightContextSize),
      w = sum(w),
      E = sum(w) * sum(O1) * first(O2) / first(N),
      logDice = logDice(sum(O1), first(O2), sum(O), first(N), E = sum(w) * sum(O1) * first(O2) / first(N), sum(w)),
      pmi = pmi(sum(O1), first(O2), sum(O), first(N), E = sum(w) * sum(O1) * first(O2) / first(N), sum(w)),
      mi2 = mi2(sum(O1), first(O2), sum(O), first(N), E = sum(w) * sum(O1) * first(O2) / first(N), sum(w)),
      mi3 = mi3(sum(O1), first(O2), sum(O), first(N), E = sum(w) * sum(O1) * first(O2) / first(N), sum(w)),
      ll = RKorAPClient::ll(sum(O1), first(O2), sum(O), first(N), E = sum(w) * sum(O1) * first(O2) / first(N), sum(w)),
      query = paste(query, collapse = " | "),
      webUIRequestUrl = buildWebUIRequestUrlFromString(korapUrl, query = paste(query, collapse = " | "), vc = first(vc)),
      across(everything(), first),
    ) |>
    ungroup()
}
