revisionKco <- function(url, revision) {
  offlineKorapConnection(apiUrl = paste0(url, "api/v1.0/"), KorAPUrl = url,
    authorizationSupported = FALSE, verbose = FALSE, indexRevision = revision)
}
countUrl <- function(kco) paste0(kco@apiUrl, "search?q=Baum&ql=poliqarp&count=0&access-rewrite-disabled=true")

test_that("counts are cached by index revision rather than by address", {
  key <- RKorAPClient:::apiCacheKey
  official <- revisionKco("https://korap.example/", "rev-1")
  tunnel <- revisionKco("http://localhost:4001/", "rev-1")
  expect_identical(key(official, countUrl(official), TRUE), key(tunnel, countUrl(tunnel), TRUE))
  expect_false(identical(key(official, countUrl(official), TRUE),
                         key(revisionKco("https://korap.example/", "rev-2"), countUrl(official), TRUE)))
  # KWICs may depend on the license rules of the instance
  kwic <- function(kco) paste0(kco@apiUrl, "search?q=Baum&ql=poliqarp")
  expect_false(identical(key(official, kwic(official), FALSE), key(tunnel, kwic(tunnel), FALSE)))
  # e.g. the main instance and instance/test-docker, which serve different indexes
  expect_false(identical(key(official, countUrl(official), TRUE),
                         key(revisionKco("https://korap.example/instance/test-docker/", "rev-2"), countUrl(official), TRUE)))
  # without a revision, only the address identifies the index
  for (unknown in list(NULL, "null")) {
    a <- revisionKco("https://korap.example/", unknown)
    b <- revisionKco("http://localhost:4001/", unknown)
    expect_false(identical(key(a, countUrl(a), TRUE), key(b, countUrl(b), TRUE)))
  }

  localKorapTestCache("revision-cache-")
  R.cache::saveCache(list(meta = list(totalResults = 7L)), key = key(official, countUrl(official), TRUE),
                     dir = RKorAPClient:::KorAPCacheSubDir())
  expect_equal(apiCall(tunnel, countUrl(tunnel), cache = TRUE)$meta$totalResults, 7)
  # entries stored under the address before still count
  older <- revisionKco("https://older.example/", "rev-3")
  R.cache::saveCache(list(meta = list(totalResults = 8L)), key = list(countUrl(older), NULL, "rev-3"),
                     dir = RKorAPClient:::KorAPCacheSubDir())
  expect_equal(apiCall(older, countUrl(older), cache = TRUE)$meta$totalResults, 8)
})

test_that("a cacheAs file fits another address of the same index", {
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  official <- revisionKco("https://korap.example/", "rev-1")
  kept <- tibble::tibble(query = "word", vc = "", totalResults = 7, total = 100)
  attr(kept, RKorAPClient:::cacheAsAttribute) <- list(
    scoreVersion = RKorAPClient:::cacheAsScoreVersion, packageVersion = "1.5.1",
    parameters = list(query = "word", vc = "", conf.level = .95, as.alternatives = FALSE),
    dots = list(), apiUrl = official@apiUrl, indexRevision = "rev-1")
  saveRDS(kept, file)
  testthat::local_mocked_bindings(corpusQuery = function(...) stop("must reuse saved results"),
    .package = "RKorAPClient")
  expect_message(result <- frequencyQuery(revisionKco("http://localhost:4001/", "rev-1"), "word", cacheAs = file),
                 "computed via https://korap.example/api/v1.0/, which serves the same index")
  expect_equal(result$totalResults, 7)

  reason <- RKorAPClient:::cacheAsRejectionReason
  stored <- attr(kept, RKorAPClient:::cacheAsAttribute)
  moved <- modifyList(stored, list(apiUrl = "http://localhost:4001/api/v1.0/"))
  expect_null(reason(stored, moved))
  expect_match(reason(stored, modifyList(moved, list(indexRevision = "rev-2"))), "KorAP instance")
  expect_match(reason(modifyList(stored, list(indexRevision = "null")), modifyList(moved, list(indexRevision = "null"))),
               "KorAP instance")
})
