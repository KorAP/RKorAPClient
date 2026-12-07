test_that("fetchAnnotations works with valid matches", {
  withKorapFixtureApi(function(state) {

    kco <- suppressMessages(fixtureKorapConnection())
    q <- kco %>%
      corpusQuery("Test", "pubDate since 2014", metadataOnly = FALSE, fields = c("textSigle", "snippet")) %>%
      fetchNext(maxFetch = 2)

    # Skip test if no matches found
    expect_false(is.null(q@collectedMatches) || nrow(q@collectedMatches) == 0, "No matches found for test query")

    # Test that structured annotation columns are initially absent
    expect_false("atokens" %in% colnames(q@collectedMatches))
    expect_false("pos" %in% colnames(q@collectedMatches))

    # Test that matchID is preserved in collectedMatches
    expect_true("matchID" %in% colnames(q@collectedMatches))
    expect_true(all(!is.na(q@collectedMatches$matchID)))

    # Test fetchAnnotations with default foundry
    q_with_annotations <- fetchAnnotations(q, verbose = FALSE)

    # Check that structured annotation columns are now populated
    expect_true("atokens" %in% colnames(q_with_annotations@collectedMatches))
    expect_true("pos" %in% colnames(q_with_annotations@collectedMatches))

    # Check that the structured columns have left/match/right components
    expect_true(all(c("left", "match", "right") %in% names(q_with_annotations@collectedMatches$atokens)))
    expect_true(all(c("left", "match", "right") %in% names(q_with_annotations@collectedMatches$pos)))

    # Test fetchAnnotations with specific foundry
    q_with_tt <- fetchAnnotations(q, foundry = "tt", verbose = FALSE)
    expect_true("atokens" %in% colnames(q_with_tt@collectedMatches))
    expect_true("pos" %in% colnames(q_with_tt@collectedMatches))

    # Test that annotations contain actual content (regression test for URL construction)
    if (nrow(q_with_tt@collectedMatches) > 0) {
      # Check that the first match has populated annotation data
      expect_true(length(q_with_tt@collectedMatches$atokens$left[[1]]) > 0 ||
        length(q_with_tt@collectedMatches$atokens$match[[1]]) > 0 ||
        length(q_with_tt@collectedMatches$atokens$right[[1]]) > 0)
      expect_true(length(q_with_tt@collectedMatches$pos$left[[1]]) > 0 ||
        length(q_with_tt@collectedMatches$pos$match[[1]]) > 0 ||
        length(q_with_tt@collectedMatches$pos$right[[1]]) > 0)
    }
  }, cassette = "annotation-two")
})

test_that("fetchAnnotations handles empty matches gracefully", {
  withKorapFixtureApi(function(state) {
    kco <- suppressMessages(fixtureKorapConnection())

    # Create a query object with no collected matches
    q <- KorAPQuery(
      korapConnection = kco,
      collectedMatches = NULL
    )

    # Should warn and return original object
    expect_warning(
      result <- fetchAnnotations(q, verbose = FALSE),
      "No collected matches found"
    )
    expect_identical(result, q)
  }, cassette = "connection")
})

test_that("fetchAnnotations preserves original object structure", {
  withKorapFixtureApi(function(state) {

    kco <- suppressMessages(fixtureKorapConnection())
    q <- kco %>%
      corpusQuery("Test", "pubDate since 2014", metadataOnly = FALSE, fields = c("textSigle", "snippet")) %>%
      fetchNext(maxFetch = 1)

    # Skip test if no matches found
    expect_false(is.null(q@collectedMatches) || nrow(q@collectedMatches) == 0, "No matches found for test query")

    q_original <- q
    q_with_annotations <- fetchAnnotations(q, verbose = FALSE)

    # Check that all original slots are preserved
    expect_identical(q_with_annotations@korapConnection, q_original@korapConnection)
    expect_identical(q_with_annotations@request, q_original@request)
    expect_identical(q_with_annotations@vc, q_original@vc)
    expect_identical(q_with_annotations@totalResults, q_original@totalResults)

    # collectedMatches should have additional annotation columns
    expect_true(nrow(q_with_annotations@collectedMatches) == nrow(q_original@collectedMatches))
    expect_true(ncol(q_with_annotations@collectedMatches) > ncol(q_original@collectedMatches))

    # Original columns should be preserved
    original_cols <- colnames(q_original@collectedMatches)
    expect_true(all(original_cols %in% colnames(q_with_annotations@collectedMatches)))

    # New annotation columns should be present
    expect_true("atokens" %in% colnames(q_with_annotations@collectedMatches))
    expect_true("pos" %in% colnames(q_with_annotations@collectedMatches))
  }, cassette = "annotation-one")
})

test_that("fetchAnnotations returns structured left/match/right format", {
  withKorapFixtureApi(function(state) {

    kco <- suppressMessages(fixtureKorapConnection())
    q <- kco %>%
      corpusQuery("Test", "pubDate since 2014", metadataOnly = FALSE, fields = c("textSigle", "snippet")) %>%
      fetchNext(maxFetch = 1)

    # Skip test if no matches found
    expect_false(is.null(q@collectedMatches) || nrow(q@collectedMatches) == 0, "No matches found for test query")

    q_with_annotations <- fetchAnnotations(q, foundry = "tt", verbose = FALSE)

    # Test that structured annotation columns exist
    expect_true("atokens" %in% colnames(q_with_annotations@collectedMatches))
    expect_true("pos" %in% colnames(q_with_annotations@collectedMatches))

    # Test the structure of annotation columns
    atokens <- q_with_annotations@collectedMatches$atokens
    pos <- q_with_annotations@collectedMatches$pos

    expect_true(is.data.frame(atokens))
    expect_true(is.data.frame(pos))

    expect_true(all(c("left", "match", "right") %in% names(atokens)))
    expect_true(all(c("left", "match", "right") %in% names(pos)))

    # Test that each component is a list column
    expect_true(is.list(atokens$left))
    expect_true(is.list(atokens$match))
    expect_true(is.list(atokens$right))
    expect_true(is.list(pos$left))
    expect_true(is.list(pos$match))
    expect_true(is.list(pos$right))

    # Test that the first match has actual data
    if (nrow(q_with_annotations@collectedMatches) > 0) {
      # At least one of left/match/right should have content
      total_tokens <- length(atokens$left[[1]]) + length(atokens$match[[1]]) + length(atokens$right[[1]])
      expect_true(total_tokens > 0)

      total_pos <- length(pos$left[[1]]) + length(pos$match[[1]]) + length(pos$right[[1]])
      expect_true(total_pos > 0)

      # Token count should match POS count
      expect_equal(total_tokens, total_pos)

      # Match tokens should not be empty (since we found a match)
      expect_true(length(atokens$match[[1]]) > 0)
      expect_true(length(pos$match[[1]]) > 0)
    }
  }, cassette = "annotation-one")
})

test_that("parser covers full span across multiple <mark> blocks", {
  # Local, offline test to ensure correct match extraction when multiple
  # <mark>…</mark> segments occur within the match span.
  xml_snippet <- '<span class="context-left"></span>
  <span class="match">
    <span title="tt/l:Wir"><span title="tt/p:PPER">Wir</span></span>
    <mark>
      <span title="tt/l:können"><span title="tt/p:VVFIN">können</span></span>
    </mark>
    <span title="tt/l:alles"><span title="tt/p:PIS">alles</span></span>
    <mark>
      <span title="tt/l:außer"><span title="tt/p:APPR">außer</span></span>
      <span title="tt/l:Plan"><span title="tt/p:NN">Plan</span></span>
    </mark>
  </span>
  <span class="context-right"></span>'

  parsed <- parse_xml_annotations_structured(xml_snippet)

  # Left context contains the pre-mark token
  expect_equal(parsed$atokens$left, c("Wir"))

  # Match should include everything from the first <mark> to the last </mark>,
  # including tokens between them
  expect_equal(parsed$atokens$match, c("können", "alles", "außer", "Plan"))

  # POS and lemma lengths align with tokens in each section
  expect_length(parsed$pos$match, length(parsed$atokens$match))
  expect_length(parsed$lemma$match, length(parsed$atokens$match))
  expect_equal(parsed$pos$match, c("VVFIN", "PIS", "APPR", "NN"))
  expect_equal(parsed$lemma$match, c("können", "alles", "außer", "Plan"))

  # Right context should be empty in this snippet
  expect_length(parsed$atokens$right, 0)
})

test_that("parser keeps tokens separated across &nbsp; between spans", {
  xml_snippet <- '<span class="context-left"></span>
  <span class="match">
    <mark><span title="tt/l:können"><span title="tt/p:VVFIN">können</span></span></mark>&nbsp;<span title="tt/l:alles"><span title="tt/p:PIS">alles</span></span><mark><span title="tt/l:außer"><span title="tt/p:APPR">außer</span></span></mark>
  </span>
  <span class="context-right"></span>'

  parsed <- parse_xml_annotations_structured(xml_snippet)
  expect_equal(parsed$atokens$match, c("können", "alles", "außer"))
  expect_equal(parsed$pos$match, c("VVFIN", "PIS", "APPR"))
  expect_equal(parsed$lemma$match, c("können", "alles", "außer"))
})

test_that("parser keeps tokens separated across punctuation between spans", {
  xml_snippet <- '<span class="context-left"></span>
  <span class="match">
    <mark><span title="tt/l:können"><span title="tt/p:VVFIN">können</span></span></mark>, <span title="tt/l:alles"><span title="tt/p:PIS">alles</span></span><mark><span title="tt/l:außer"><span title="tt/p:APPR">außer</span></span></mark>
  </span>
  <span class="context-right"></span>'

  parsed <- parse_xml_annotations_structured(xml_snippet)
  expect_equal(parsed$atokens$match, c("können", "alles", "außer"))
  expect_equal(parsed$pos$match, c("VVFIN", "PIS", "APPR"))
  expect_equal(parsed$lemma$match, c("können", "alles", "außer"))
})

test_that("fetchAnnotations aligns pos/lemma with tokens for complex query", {
  withKorapFixtureApi(function(state) {

    kco <- suppressMessages(fixtureKorapConnection())
    q <- kco %>%
      corpusQuery('[orth="[wW]ir"] können alles [orth="ausser" | orth="außer"] [tt/pos=NN]',
                  metadataOnly = FALSE,
                  fields = c("textSigle", "snippet", "tokens")) %>%
      fetchNext(maxFetch = 20)

    expect_false(is.null(q@collectedMatches) || nrow(q@collectedMatches) == 0, "No matches found for online test")

    q2 <- fetchAnnotations(q, foundry = "tt", verbose = FALSE)

    # For each match, POS and lemma counts must equal token count in the match span
    for (i in seq_len(nrow(q2@collectedMatches))) {
      tt <- q2@collectedMatches$tokens$match[[i]]
      pp <- q2@collectedMatches$pos$match[[i]]
      ll <- q2@collectedMatches$lemma$match[[i]]
      expect_equal(length(tt), length(pp))
      expect_equal(length(tt), length(ll))
    }
  }, cassette = "annotation-complex")
})

test_that("fetchAnnotations aligns tokens and annotations across multiple <mark> blocks (stubbed API)", {
  # Define a minimal dummy KorAPConnection-like S4 class for offline testing
  setClass('DummyKCO', slots = c(apiUrl='character', verbose='logical'))
  setMethod('apiCall', 'DummyKCO', function(kco, url, json = TRUE, getHeaders = FALSE, cache = FALSE, timeout = 10, verbose = FALSE) {
    list(snippet = '<span class="context-left"></span> <span class="match"> <span title="tt/l:Wir"><span title="tt/p:PPER">Wir</span></span> <mark> <span title="tt/l:können"><span title="tt/p:VVFIN">können</span></span> </mark> <span title="tt/l:alles"><span title="tt/p:PIS">alles</span></span> <mark> <span title="tt/l:außer"><span title="tt/p:APPR">außer</span></span> <span title="tt/l:Plan"><span title="tt/p:NN">Plan</span></span> </mark> </span> <span class="context-right"></span>')
  })

  # Build a minimal KorAPQuery with a dummy connection and a single match row
  kco <- new('DummyKCO', apiUrl = 'http://dummy/', verbose = FALSE)
  df <- data.frame(textSigle = 'A/B/C', matchStart = 1, matchEnd = 5, matchID = 'match-A/B/C-p1-5', stringsAsFactors = FALSE)
  q <- KorAPQuery(korapConnection = kco, collectedMatches = df)

  q2 <- fetchAnnotations(q, foundry = 'tt', verbose = FALSE)

  # Expect full match span to be covered
  expect_equal(q2@collectedMatches$atokens$left[[1]], c('Wir'))
  expect_equal(q2@collectedMatches$atokens$match[[1]], c('können','alles','außer','Plan'))
  expect_equal(q2@collectedMatches$pos$match[[1]], c('VVFIN','PIS','APPR','NN'))
  expect_equal(q2@collectedMatches$lemma$match[[1]], c('können','alles','außer','Plan'))

  # Alignment checks
  expect_length(q2@collectedMatches$pos$match[[1]], length(q2@collectedMatches$atokens$match[[1]]))
  expect_length(q2@collectedMatches$lemma$match[[1]], length(q2@collectedMatches$atokens$match[[1]]))
})

test_that("matchID is preserved in collectedMatches", {
  withKorapFixtureApi(function(state) {

    kco <- suppressMessages(fixtureKorapConnection())
    q <- kco %>%
      corpusQuery("Test", "pubDate since 2014", metadataOnly = FALSE, fields = c("textSigle", "snippet")) %>%
      fetchNext(maxFetch = 1)

    # Skip test if no matches found
    expect_false(is.null(q@collectedMatches) || nrow(q@collectedMatches) == 0, "No matches found for test query")

    # Check that matchID is present and valid
    expect_true("matchID" %in% colnames(q@collectedMatches))
    expect_true(all(!is.na(q@collectedMatches$matchID)))

    # Verify matchID format (should contain position information)
    expect_true(all(grepl("-p\\d+-\\d+", q@collectedMatches$matchID)))

    # Verify that matchStart and matchEnd are correctly extracted from matchID
    for (i in seq_len(nrow(q@collectedMatches))) {
      match_id <- q@collectedMatches$matchID[i]
      positions <- gsub(".*-p(\\d+)-(\\d+).*", "\\1 \\2", match_id)
      expected_start <- as.integer(stringr::word(positions, 1))
      expected_end <- as.integer(stringr::word(positions, 2)) - 1

      expect_equal(q@collectedMatches$matchStart[i], expected_start)
      expect_equal(q@collectedMatches$matchEnd[i], expected_end)
    }
  }, cassette = "annotation-one")
})

test_that("fetchAnnotations handles morphological annotations with pipe separators", {
  withKorapFixtureApi(function(state) {

    kco <- suppressMessages(fixtureKorapConnection())
    q <- kco %>%

      corpusQuery("Ameisenplage", metadataOnly = FALSE) %>%
      fetchNext(maxFetch = 1)

    # Skip test if no matches found
    expect_false(is.null(q@collectedMatches) || nrow(q@collectedMatches) == 0, "No matches found for test query")

    # Test with marmot foundry which provides morphological annotations
    q_with_morph <- fetchAnnotations(q, foundry = "marmot", verbose = FALSE)

    # Check that morphological annotation columns exist
    expect_true("morph" %in% colnames(q_with_morph@collectedMatches))
    expect_true("atokens" %in% colnames(q_with_morph@collectedMatches))

    # Test the structure of morphological annotation columns
    morph <- q_with_morph@collectedMatches$morph
    expect_true(is.data.frame(morph))
    expect_true(all(c("left", "match", "right") %in% names(morph)))
    expect_true(is.list(morph$match))

    # Test that morphological features use pipe separators
    if (nrow(q_with_morph@collectedMatches) > 0) {
      morph_data <- morph$match[[1]]

      # Check that we have morphological data
      expect_false(length(morph_data) == 0 || is.na(morph_data[1]),
              "No morphological data returned for this match (possibly transient API issue)")

      # If morphological data exists and is not NA, it should contain pipe separators
      # for multiple features (e.g., "case:acc|gender:fem|number:sg")
      if (!is.na(morph_data[1]) && nchar(morph_data[1]) > 0) {
        # Should contain morphological features separated by pipes
        expect_true(grepl("^[^|]+", morph_data[1])) # At least one feature

        # If multiple features exist, they should be pipe-separated
        if (grepl("\\|", morph_data[1])) {
          features <- unlist(strsplit(morph_data[1], "\\|"))
          expect_true(length(features) > 1)
          # Each feature should follow the pattern "attribute:value"
          expect_true(all(grepl("^[^:]+:[^:]+$", features)))
        }
      }
    }
  }, cassette = "annotation-morph")
})

test_that("issue #30 regression keeps all morphological features", {
  withKorapFixtureApi(function(state) {

    matches <- suppressMessages(fixtureKorapConnection()) %>%
      corpusQuery("aufgrund einer Ameisenplage", vc = "availability=/CC.*/", metadataOnly = FALSE) %>%
      fetchNext(maxFetch = 5) %>%
      fetchAnnotations("marmot", verbose = FALSE) %>%
      slot("collectedMatches")

    expect_false(is.null(matches) || nrow(matches) == 0, "No matches found for issue #30 query")

    pos_tail <- sapply(matches[["pos"]][["match"]], tail, 1)
    morph_tail <- sapply(matches[["morph"]][["match"]], tail, 1)

    # Ensure we actually received morphological annotations for this query
    expect_false(all(is.na(morph_tail)), "No morphological annotations returned for issue #30 query")

    # POS should still be available for the same tokens (original sanity check from issue report)
    expect_true(all(!is.na(pos_tail)))

    # Regression assertion: MarMoT morph tail must keep all features, not just the last one
    observed_morph <- morph_tail[!is.na(morph_tail)]
    expect_true(all(grepl("\\|", observed_morph)))
    expect_true(all(grepl("case:", observed_morph)))
    expect_true(all(grepl("gender:", observed_morph)))
    expect_true(all(grepl("number:", observed_morph)))
  }, cassette = "annotation-regression")
})

test_that("fetchAnnotations adds missing layer without overwriting existing, and can overwrite when requested", {
  # Define a separate dummy connection that serves different snippets by foundry
  if (!isClass("DummyKCO2")) setClass('DummyKCO2', slots = c(apiUrl='character', verbose='logical'))
  setMethod('apiCall', 'DummyKCO2', function(kco, url, json = TRUE, getHeaders = FALSE, cache = FALSE, timeout = 10, verbose = FALSE) {
    # Return TT-only snippet by default, and TT+MarMoT morph when foundry=marmot
    tt_xml <- '<span class="context-left"></span>
  <span class="match">
    <mark><span title="tt/l:können tt/p:VVFIN">können</span></mark>&nbsp;<span title="tt/l:alles tt/p:PIS">alles</span><mark><span title="tt/l:außer tt/p:APPR">außer</span></mark>
  </span>
  <span class="context-right"></span>'
    marmot_xml <- '<span class="context-left"></span>
  <span class="match">
    <mark><span title="tt/l:können tt/p:VVFIN marmot/m:verbform:fin">können</span></mark>&nbsp;<span title="tt/l:alles tt/p:PIS marmot/m:pos:pron">alles</span><mark><span title="tt/l:außer tt/p:APPR marmot/m:pos:adp|case:acc">außer</span></mark>
  </span>
  <span class="context-right"></span>'
    if (grepl("foundry=marmot", url)) list(snippet = marmot_xml) else list(snippet = tt_xml)
  })

  # Build query with one match row
  kco <- new('DummyKCO2', apiUrl = 'http://dummy/', verbose = FALSE)
  df <- data.frame(textSigle = 'X/Y/Z', matchStart = 1, matchEnd = 3, matchID = 'match-X/Y/Z-p1-3', stringsAsFactors = FALSE)
  q <- KorAPQuery(korapConnection = kco, collectedMatches = df)

  # First call with TT: should populate pos/lemma, morph empty/NA
  q1 <- fetchAnnotations(q, foundry = 'tt', verbose = FALSE)
  pos_tt <- q1@collectedMatches$pos$match[[1]]
  lem_tt <- q1@collectedMatches$lemma$match[[1]]

  expect_equal(pos_tt, c('VVFIN','PIS','APPR'))
  expect_equal(lem_tt, c('können','alles','außer'))
  # Morph should be empty or NA-only at this point
  morph1 <- q1@collectedMatches$morph$match[[1]]
  expect_true(length(morph1) == 0 || all(is.na(morph1)))

  # Second call with marmot: should add morph but keep pos/lemma unchanged when overwrite=FALSE
  q2 <- fetchAnnotations(q1, foundry = 'marmot', verbose = FALSE)
  expect_equal(q2@collectedMatches$pos$match[[1]], pos_tt)
  expect_equal(q2@collectedMatches$lemma$match[[1]], lem_tt)

  morph2 <- q2@collectedMatches$morph$match[[1]]
  expect_equal(morph2, c('verbform:fin','pos:pron','pos:adp|case:acc'))

  # Corrupt existing POS and ensure overwrite=TRUE repairs it
  q2@collectedMatches$pos$match[[1]][1] <- 'DAMAGED'
  q3 <- fetchAnnotations(q2, foundry = 'tt', overwrite = TRUE, verbose = FALSE)
  expect_equal(q3@collectedMatches$pos$match[[1]][1], 'VVFIN')
})

## Additional offline edge-case tests were reverted per request

test_that("annotation_snippet is preserved unless overwrite is TRUE", {
  # Reuse DummyKCO2 logic (TT vs marmot snippets)
  if (!isClass("DummyKCO3")) setClass('DummyKCO3', slots = c(apiUrl='character', verbose='logical'))
  setMethod('apiCall', 'DummyKCO3', function(kco, url, json = TRUE, getHeaders = FALSE, cache = FALSE, timeout = 10, verbose = FALSE) {
    tt_xml <- '<span class="context-left"></span><span class="match"><mark><span title="tt/l:Test tt/p:NN">Test</span></mark></span><span class="context-right"></span>'
    marmot_xml <- '<span class="context-left"></span><span class="match"><mark><span title="tt/l:Test tt/p:NN marmot/m:pos:n">Test</span></mark></span><span class="context-right"></span>'
    if (grepl('foundry=marmot', url)) list(snippet = marmot_xml) else list(snippet = tt_xml)
  })
  kco <- new('DummyKCO3', apiUrl = 'http://dummy/', verbose = FALSE)
  df <- data.frame(textSigle = 'A/B/C', matchStart = 1, matchEnd = 2, matchID = 'match-A/B/C-p1-2', stringsAsFactors = FALSE)
  q <- KorAPQuery(korapConnection = kco, collectedMatches = df)

  q1 <- fetchAnnotations(q, foundry = 'tt', verbose = FALSE)
  sn1 <- q1@collectedMatches$annotation_snippet[[1]]
  q2 <- fetchAnnotations(q1, foundry = 'marmot', verbose = FALSE)
  # snippet should be unchanged because overwrite = FALSE
  expect_identical(q2@collectedMatches$annotation_snippet[[1]], sn1)
  # overwrite = TRUE should replace it
  q3 <- fetchAnnotations(q2, foundry = 'marmot', overwrite = TRUE, verbose = FALSE)
  expect_false(identical(q3@collectedMatches$annotation_snippet[[1]], sn1))
})

test_that("initializes empty vectors when no snippet is returned", {
  # Dummy connection returning a list without 'snippet'
  if (!isClass("DummyKCO_NoSnip")) setClass('DummyKCO_NoSnip', slots = c(apiUrl='character', verbose='logical'))
  setMethod('apiCall', 'DummyKCO_NoSnip', function(kco, url, json = TRUE, getHeaders = FALSE, cache = FALSE, timeout = 10, verbose = FALSE) {
    list(status = "ok")
  })

  kco <- new('DummyKCO_NoSnip', apiUrl = 'http://dummy/', verbose = FALSE)
  df <- data.frame(textSigle = 'A/B/C', matchStart = 1, matchEnd = 2, matchID = 'match-A/B/C-p1-2', stringsAsFactors = FALSE)
  q <- KorAPQuery(korapConnection = kco, collectedMatches = df)

  q2 <- fetchAnnotations(q, foundry = 'tt', verbose = FALSE)

  # Expect atokens initialized with empty character vectors
  expect_true(is.data.frame(q2@collectedMatches$atokens))
  expect_length(q2@collectedMatches$atokens$left[[1]], 0)
  expect_length(q2@collectedMatches$atokens$match[[1]], 0)
  expect_length(q2@collectedMatches$atokens$right[[1]], 0)

  # POS/lemma/morph should also be empty vectors for this row
  expect_length(q2@collectedMatches$pos$left[[1]], 0)
  expect_length(q2@collectedMatches$lemma$left[[1]], 0)
  expect_length(q2@collectedMatches$morph$left[[1]], 0)
})

test_that("initializes NA vectors when API returns NULL", {
  # Dummy connection returning NULL (e.g., failed request)
  if (!isClass("DummyKCO_NullRes")) setClass('DummyKCO_NullRes', slots = c(apiUrl='character', verbose='logical'))
  setMethod('apiCall', 'DummyKCO_NullRes', function(kco, url, json = TRUE, getHeaders = FALSE, cache = FALSE, timeout = 10, verbose = FALSE) {
    NULL
  })

  kco <- new('DummyKCO_NullRes', apiUrl = 'http://dummy/', verbose = FALSE)
  df <- data.frame(textSigle = 'A/B/C', matchStart = 1, matchEnd = 2, matchID = 'match-A/B/C-p1-2', stringsAsFactors = FALSE)
  q <- KorAPQuery(korapConnection = kco, collectedMatches = df)

  q2 <- fetchAnnotations(q, foundry = 'tt', verbose = FALSE)

  # Expect atokens initialized with NA vectors
  expect_true(is.data.frame(q2@collectedMatches$atokens))
  expect_true(length(q2@collectedMatches$atokens$left[[1]]) == 1 && all(is.na(q2@collectedMatches$atokens$left[[1]])))
  expect_true(length(q2@collectedMatches$atokens$match[[1]]) == 1 && all(is.na(q2@collectedMatches$atokens$match[[1]])))
  expect_true(length(q2@collectedMatches$atokens$right[[1]]) == 1 && all(is.na(q2@collectedMatches$atokens$right[[1]])))

  # annotation_snippet should also be NA
  expect_true(is.na(q2@collectedMatches$annotation_snippet[[1]]))
})

test_that("initializes NA vectors when apiCall errors", {
  # Dummy connection throwing an error
  if (!isClass("DummyKCO_Error")) setClass('DummyKCO_Error', slots = c(apiUrl='character', verbose='logical'))
  setMethod('apiCall', 'DummyKCO_Error', function(kco, url, json = TRUE, getHeaders = FALSE, cache = FALSE, timeout = 10, verbose = FALSE) {
    stop("boom")
  })

  kco <- new('DummyKCO_Error', apiUrl = 'http://dummy/', verbose = FALSE)
  df <- data.frame(textSigle = 'A/B/C', matchStart = 1, matchEnd = 2, matchID = 'match-A/B/C-p1-2', stringsAsFactors = FALSE)
  q <- KorAPQuery(korapConnection = kco, collectedMatches = df)

  q2 <- fetchAnnotations(q, foundry = 'tt', verbose = FALSE)

  # Expect NA vectors or empty vectors in atokens (implementation may choose either)
  is_na_or_empty <- function(x) length(x) == 0 || (length(x) == 1 && all(is.na(x)))
  expect_true(is_na_or_empty(q2@collectedMatches$atokens$left[[1]]))
  expect_true(is_na_or_empty(q2@collectedMatches$atokens$match[[1]]))
  expect_true(is_na_or_empty(q2@collectedMatches$atokens$right[[1]]))
})

test_that("span annotations get one column per layer and the request asks for spans", {
  if (!isClass("DummyKCO_Spans")) setClass('DummyKCO_Spans', slots = c(apiUrl='character', verbose='logical'))
  requested <- NULL
  # Shaped like a DeLiKo response for foundry=tt&foundry=qm&foundry=corenlp&spans=true
  snippet <- paste0(
    '<span class="context-left"></span><span class="match"><mark>',
    '<span title="qm/speech:direct"><span title="tt/l:„"><span title="tt/p:$(">„</span></span>',
    '<span title="tt/l:Hallo"><span title="tt/p:ITJ">Hallo</span></span>',
    '<span title="tt/l:“"><span title="tt/p:$(">“</span></span></span></mark> ',
    '<span title="corenlp/ne:PER"><span title="corenlp/ne:PER"><span title="tt/l:Kaspar"><span title="tt/p:NE">Kaspar</span></span></span> ',
    '<span title="corenlp/ne:PER"><span title="tt/l:Hauser"><span title="tt/p:NE">Hauser</span></span></span></span> ',
    '<span title="tt/l:lachen"><span title="tt/p:VVFIN">lacht</span></span></span><span class="context-right"></span>')
  setMethod('apiCall', 'DummyKCO_Spans', function(kco, url, json = TRUE, getHeaders = FALSE, cache = FALSE, timeout = 10, verbose = FALSE) {
    requested <<- url
    list(snippet = snippet)
  })
  kco <- new('DummyKCO_Spans', apiUrl = 'http://dummy/', verbose = FALSE)
  df <- data.frame(textSigle = 'A/B/C', matchStart = 1, matchEnd = 4, matchID = 'match-A/B/C-p1-4', stringsAsFactors = FALSE)
  q <- fetchAnnotations(KorAPQuery(korapConnection = kco, collectedMatches = df),
    foundry = c("tt", "qm", "corenlp"), verbose = FALSE)
  m <- q@collectedMatches

  expect_equal(requested, "http://dummy/corpus/A/B/C/p1-4?foundry=tt&foundry=qm&foundry=corenlp&spans=true")
  expect_equal(m$atokens$match[[1]], c("„", "Hallo", "“"))
  expect_equal(m$atokens$right[[1]], c("Kaspar", "Hauser", "lacht"))
  expect_equal(m$speech$match[[1]], rep("direct", 3))
  expect_equal(m$speech$right[[1]], rep(NA_character_, 3))
  expect_equal(m$ne$right[[1]], c("PER", "PER", NA))
  expect_equal(m$pos$right[[1]], c("NE", "NE", "VVFIN"))
  expect_error(fetchAnnotations(q, foundry = character(0)), "foundry")
})

test_that("matches without a layer get NA for each token in its column", {
  if (!isClass("DummyKCO_SpanRows")) setClass('DummyKCO_SpanRows', slots = c(apiUrl='character', verbose='logical'))
  setMethod('apiCall', 'DummyKCO_SpanRows', function(kco, url, json = TRUE, getHeaders = FALSE, cache = FALSE, timeout = 10, verbose = FALSE) {
    ne <- if (grepl("p1-2", url)) ' title="corenlp/ne:LOC"' else ''
    list(snippet = paste0('<span class="context-left"></span><span class="match"><mark><span', ne,
      '><span title="tt/p:NE">Bonn</span></span></mark> <span title="tt/p:VVFIN">ruft</span></span>',
      '<span class="context-right"></span>'))
  })
  kco <- new('DummyKCO_SpanRows', apiUrl = 'http://dummy/', verbose = FALSE)
  df <- data.frame(textSigle = c('A/B/C', 'A/B/D'), matchStart = c(1, 3), matchEnd = c(2, 4),
    matchID = c('match-A/B/C-p3-4', 'match-A/B/D-p1-2'), stringsAsFactors = FALSE)
  m <- fetchAnnotations(KorAPQuery(korapConnection = kco, collectedMatches = df),
    foundry = c("tt", "corenlp"), verbose = FALSE)@collectedMatches
  expect_equal(m$ne$match[[1]], NA_character_)
  expect_equal(m$ne$right[[1]], NA_character_)
  expect_equal(m$ne$match[[2]], "LOC")
  expect_equal(m$ne$right[[2]], NA_character_)
})
