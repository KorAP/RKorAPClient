################################################################################
# Use setClassUnion to define the unholy NULL-data union as a virtual class.
################################################################################
setClassUnion("characterOrNULL", c("character", "NULL"))
setClassUnion("listOrNULL", c("list", "NULL"))
# setOldClass("httr2_oauth_client")

#' @rdname KorAPConnection
#' @export
setClass("KorAPConnection", slots = c(KorAPUrl = "character", apiVersion = "character", indexRevision = "characterOrNULL", apiUrl = "character", accessToken = "characterOrNULL", oauthClient = "ANY", oauthScope = "characterOrNULL", authorizationSupported = "logical", userAgent = "character", timeout = "numeric", verbose = "logical", cache = "logical", welcome = "listOrNULL"))

generic_kor_app_id <- "99FbPHH7RrN36hbndF7b6f"

kustvakt_redirect_uri <- "http://localhost:1410/"
kustvakt_auth_path <- "settings/oauth/authorize"

#' Default KorAP server URL
#'
#' Returns the KorAP instance URL to connect to if none is given explicitly:
#' the environment variable `KORAP_URL` if it is set and non-empty, and the
#' IDS Mannheim KorAP main instance otherwise.
#'
#' @return URL of the KorAP instance to connect to by default
#' @keywords internal
defaultKorAPUrl <- function() {
  url <- Sys.getenv("KORAP_URL", unset = "")
  if (nzchar(url)) url else "https://korap.ids-mannheim.de/"
}

#' Connect to KorAP Server
#'
#' `KorAPConnection()` creates a connection to a KorAP server for corpus queries.
#' This is your starting point for all corpus analysis tasks.
#'
#' Use `KorAPConnection()` to connect, then `corpusQuery()` to search, and
#' `fetchAll()` to retrieve results. For authorized access to restricted corpora,
#' use `auth()` or provide an `accessToken`.
#'
#' @section Basic Workflow:
#' ```r
#' # Connect to KorAP
#' kcon <- KorAPConnection()
#'
#' # Search for a term
#' query <- corpusQuery(kcon, "Ameisenplage")
#'
#' # Get all results
#' results <- fetchAll(query)
#' ```
#'
#' @section Authorization:
#' For access to restricted corpora, authorize your connection:
#' ```r
#' kcon <- KorAPConnection() |> auth()
#' ```
#'
#' @param KorAPUrl URL of the web user interface of the KorAP server instance you want to access.
#'   Defaults to the environment variable `KORAP_URL` if set and to the IDS Mannheim KorAP main instance
#'   to query DeReKo, otherwise. In order to access the KorAP instance at the German
#'   National Library (DNB) to query the contemporary fiction corpus DeLiKo@@DNB,
#'   for example, set `KorAPUrl` to <https://korap.dnb.de/>.
#' @param apiVersion which version of KorAP's API you want to connect to. Defaults to "v1.0".
#' @param apiUrl URL of the KorAP web service. If not provided, it will be constructed from KorAPUrl and apiVersion.
#' @param accessToken OAuth2 access token. For queries on corpus parts with restricted
#'   access (e.g. textual queries on IPR protected data), you need to authorize
#'   your application with an access token.
#'   You can obtain an access token in the OAuth settings of your KorAP web interface.
#'
#'   More details are explained in the
#'   [authorization section](https://github.com/KorAP/RKorAPClient#authorization)
#'   of the RKorAPClient Readme on GitHub.
#'
#'   To use authorization based on an access token
#'   in subsequent queries, initialize your KorAP connection with:
#'
#'   ```
#'   kco <- KorAPConnection(accessToken="<access token>")
#'   ```
#'
#'   In order to make the API
#'   token persistent for the currently used `KorAPUrl` (you can have one
#'   token per KorAPUrl / KorAP server instance), use:
#'
#'   ```
#'   persistAccessToken(kco)
#'   ```
#'
#'   This will store it in your keyring using the
#'   [keyring::keyring-package]. Subsequent KorAPConnection() calls will
#'   then automatically retrieve the token from your keying. To stop using a
#'   persisted token, call `clearAccessToken(kco)`. Please note that for
#'   DeReKo, authorized queries will behave differently inside and outside the
#'   IDS, because of the special license situation. This concerns also cached
#'   results which do not take into account from where a request was issued. If
#'   you experience problems or unexpected results, please try `kco <-
#'   KorAPConnection(cache=FALSE)` or use
#'   [clearCache()] to clear the cache completely.
#'
#'   An alternative to using an access token is to use a browser-based oauth2 workflow
#'   to obtain an access token. This can be done with the [auth()] method.
#' @param oauthClient     OAuth2 client object.
#' @param oauthScope OAuth2 scope. Defaults to "search match_info".
#' @param authorizationSupported logical that indicates if authorization is supported/necessary for the current KorAP instance. Automatically set during initialization.
#' @param userAgent user agent string. Defaults to "R-KorAP-Client".
#' @param timeout timeout in seconds for API requests (this does not influence server internal timeouts). Defaults to 240 seconds.
#' @param verbose logical that decides whether following operations will default to
#'   be verbose. Defaults to FALSE. If not explicitly provided, this can be overridden
#'   via environment variable `KORAP_VERBOSE` (accepted true-ish values: 1, true, yes, on)
#'   or R option `rkorap.verbose` (logical).
#' @param cache logical that decides if API calls are cached locally. You can clear
#'   the cache with [clearCache()]. Defaults to TRUE.
#'
#' @return [KorAPConnection()] object that can be used e.g. with [corpusQuery()]
#'
#' @details
#' The KorAPConnection object contains various configuration slots for advanced users:
#' KorAPUrl (server URL), apiVersion, accessToken (OAuth2 token),
#' timeout (request timeout), verbose (logging), cache (local caching),
#' and other technical parameters. Most users can ignore these implementation details.
#'
#' @family initialization functions
#' @import R.cache
#' @import utils
#' @import methods
#' @include logging.R
#' @export
KorAPConnection <- function(KorAPUrl = defaultKorAPUrl(),
                            apiVersion = "v1.0",
                            apiUrl,
                            accessToken = getAccessToken(KorAPUrl),
                            oauthClient = NULL,
                            oauthScope = "search match_info",
                            authorizationSupported = TRUE,
                            userAgent = "R-KorAP-Client",
                            timeout = 240,
                            verbose = FALSE,
                            cache = TRUE) {
  # Forward only the arguments that were actually supplied, so that the
  # defaults and the `missing()` based overrides of the initialize method
  # (see below) keep working. The defaults above merely mirror those of the
  # initialize method to document them (see test-korapconnection-signature.R).
  args <- as.list(match.call())[-1L]
  do.call(methods::new, c("KorAPConnection", args), envir = parent.frame())
}

#' Initialize KorAPConnection object
#' @keywords internal
#' @export
#'
setMethod("initialize", "KorAPConnection", function(.Object,
                                                    KorAPUrl = defaultKorAPUrl(),
                                                    apiVersion = "v1.0",
                                                    apiUrl,
                                                    accessToken = getAccessToken(KorAPUrl),
                                                    oauthClient = NULL,
                                                    oauthScope = "search match_info",
                                                    authorizationSupported = TRUE,
                                                    userAgent = "R-KorAP-Client",
                                                    timeout = 240,
                                                    verbose = FALSE,
                                                    cache = TRUE) {
  .Object <- callNextMethod()
  m <- regexpr("https?://[^?]+", KorAPUrl, perl = TRUE)
  .Object@KorAPUrl <- regmatches(KorAPUrl, m)
  if (!endsWith(.Object@KorAPUrl, "/")) {
    .Object@KorAPUrl <- paste0(.Object@KorAPUrl, "/")
  }
  if (missing(apiUrl)) {
    .Object@apiUrl <- paste0(.Object@KorAPUrl, "api/", apiVersion, "/")
  } else {
    .Object@apiUrl <- apiUrl
  }
  .Object@accessToken <- accessToken
  .Object@oauthClient <- oauthClient
  .Object@apiVersion <- apiVersion
  .Object@userAgent <- userAgent
  .Object@oauthScope <- oauthScope
  .Object@authorizationSupported <- authorizationSupported
  .Object@timeout <- timeout
  # Allow environment/option override only if user did not pass `verbose`
  if (missing(verbose)) {
    ev <- Sys.getenv("KORAP_VERBOSE", unset = "")
    if (nzchar(ev)) {
      verbose <- tolower(ev) %in% c("1", "true", "t", "yes", "y", "on")
    } else {
      opt <- getOption("rkorap.verbose", NULL)
      if (!is.null(opt)) verbose <- isTRUE(opt)
    }
  }
  .Object@verbose <- verbose
  .Object@cache <- cache
  welcome <- function(kco) apiCall(kco, kco@apiUrl, json = FALSE, cache = FALSE, getHeaders = TRUE)
  unauthorized <- FALSE
  .Object@welcome <- withCallingHandlers(welcome(.Object), message = function(m) {
    if (grepl("status 401", conditionMessage(m), fixed = TRUE)) unauthorized <<- TRUE
  })
  # An expired stored token must not block queries that need no login (#32).
  if (is.null(.Object@welcome) && unauthorized && !is.null(.Object@accessToken) &&
      is.null(.Object@oauthClient)) {
    warning("The access token for ", .Object@KorAPUrl, " was rejected, probably because it ",
      "has expired. Continuing without authorization, so KWICs from corpora with restricted ",
      "licenses are not available. Renew the token with auth() and persistAccessToken(), ",
      "or remove it with clearAccessToken().", call. = FALSE)
    .Object@accessToken <- NULL
    .Object@welcome <- welcome(.Object)
  }
  if (!is.null(.Object@welcome)) {
    message(.Object@welcome[[2]])
    resp <- httr2::request(.Object@KorAPUrl) |>
      httr2::req_url_path_append(kustvakt_auth_path) |>
      httr2::req_error(is_error = \(resp) FALSE) |>
      performRequest(verbose = .Object@verbose)
    .Object@authorizationSupported <- (httr2::resp_status(resp) == 200)

    .Object@indexRevision <- .Object@welcome[[1]][["x-index-revision"]]
  } else {
    if (grepl(.Object@KorAPUrl, .Object@apiUrl)) {
      message("Could not connect to KorAP instance ", .Object@KorAPUrl)
    } else {
      message("Could not connect to KorAP API at ", .Object@apiUrl)
    }
  }
  .Object
})


accessTokenServiceName <- "RKorAPClientAccessToken"

setGeneric("persistAccessToken", function(kco, ...) standardGeneric("persistAccessToken"))

#' Persist current access token in keyring
#'
#' @family initialization functions
#' @param kco KorAPConnection object
#' @param accessToken access token to be persisted. If not supplied, the current access token of the KorAPConnection object will be used.
#' @return KorAPConnection object.
#'
#' @aliases persistAccessToken
#'
#' @import keyring
#' @export
#'
#' @examples
#' \dontrun{
#' kco <- KorAPConnection(accessToken = "e739u6eOzkwADQPdVChxFg")
#' persistAccessToken(kco)
#'
#' kco <- KorAPConnection() %>%
#'   auth(app_id = "<my application id>") %>%
#'   persistAccessToken()
#' }
#'
#' @seealso [clearAccessToken()], [auth()]
#'
setMethod("persistAccessToken", "KorAPConnection", function(kco, accessToken = kco@accessToken) {
  if (!is.null(kco@oauthClient)) {
    warning("Short lived access tokens from a confidential application cannot be persisted.")
    return(kco)
  }
  if (is.null(accessToken)) {
    stop("It seems that you have not supplied any access token that could be persisted.", call. = FALSE)
  }

  kco@accessToken <- accessToken
  key_set_with_value(accessTokenServiceName, kco@KorAPUrl, accessToken)
  return(kco)
})

setGeneric("clearAccessToken", function(kco) standardGeneric("clearAccessToken"))

#' Clear access token from keyring and KorAPConnection object
#'
#' @family initialization functions
#' @aliases clearAccessToken
#' @import keyring
#' @param kco KorAPConnection object
#' @return KorAPConnection object with access token set to `NULL`.
#' @export
#' @examples
#' \dontrun{
#' kco <- KorAPConnection()
#' kco <- clearAccessToken(kco)
#' }
#'
#' @seealso [persistAccessToken()]
#'
setMethod("clearAccessToken", "KorAPConnection", function(kco) {
  key_delete(accessTokenServiceName, kco@KorAPUrl)
  kco@accessToken <- NULL
  kco
})


oauthRefresh <- function(req, client, scope, kco) {
  httr2::req_oauth_auth_code(req, client,
    scope = scope,
    auth_url = paste0(kco@KorAPUrl, kustvakt_auth_path),
    redirect_uri = kustvakt_redirect_uri,
    cache_key = kco@KorAPUrl
  )
}

setGeneric("auth", function(kco, app_id = generic_kor_app_id, app_secret = NULL, scope = kco@oauthScope) standardGeneric("auth"))

#' Authorize RKorAPClient
#'
#' @family initialization functions
#' @aliases auth
#'
#' @description
#'
#' Authorize RKorAPClient to make KorAP queries and download results on behalf of the user.
#'
#' @param kco KorAPConnection object
#' @param app_id OAuth2 application id. Defaults to the generic KorAP client application id.
#' @param app_secret OAuth2 application secret. Used with confidential client applications. Defaults to `NULL`.
#' @param scope OAuth2 scope. Defaults to "search match_info".
#' @return KorAPConnection object with access token set in `@accessToken`.
#'
#' @importFrom httr2 oauth_client oauth_flow_auth_code
#' @examples
#' \dontrun{
#' kco <- KorAPConnection(verbose = TRUE) %>% auth()
#' df <- collocationAnalysis(kco, "focus([marmot/p=ADJA] {Ameisenplage})",
#'   leftContextSize = 1, rightContextSize = 0
#' )
#' }
#'
#' @seealso [persistAccessToken()], [clearAccessToken()]
#'
#' @export
setMethod("auth", "KorAPConnection", function(kco, app_id = generic_kor_app_id, app_secret = NULL, scope = kco@oauthScope) {
  if (kco@authorizationSupported == FALSE) {
    log_info(kco@verbose, "Authorization is not supported by this KorAP instance.")
    return(kco)
  }
  if (kco@KorAPUrl != "https://korap.ids-mannheim.de/" & app_id == generic_kor_app_id) {
    warning(paste("You can use the default app_id only for the IDS Mannheim KorAP main instance for querying DeReKo. Please provide your own app_id for accesing", kco@KorAPUrl))
    return(kco)
  }
  if (is.null(kco@accessToken) || is.null(kco@welcome)) { # if access token is not set or invalid
    client <- if (!is.null(kco@oauthClient)) {
      kco@oauthClient
    } else {
      httr2::oauth_client(
        id = app_id,
        secret = app_secret,
        token_url = paste0(kco@apiUrl, "oauth2/token")
      )
    }
    if (is.null(app_secret)) {
      kco@accessToken <- (client |>
        httr2::oauth_flow_auth_code(
          scope = scope,
          auth_url = paste0(kco@KorAPUrl, kustvakt_auth_path),
          redirect_uri = kustvakt_redirect_uri
        ))$access_token
      log_info(kco@verbose, "Client authorized. New access token set.")
    } else {
      kco@oauthClient <- client
      kco@oauthScope <- scope
      req <- request(kco@apiUrl) |>
        oauthRefresh(client, scope, kco) |>
        performRequest(verbose = kco@verbose)
      log_info(kco@verbose, "Client authorized. Short lived access token will be refreshed automatically.")
    }
  } else {
    log_info(kco@verbose, "Access token already set.")
  }
  return(kco)
})



#' @import keyring
getAccessToken <- function(KorAPUrl) {
  keyList <- tryCatch(
    withCallingHandlers(key_list(service = accessTokenServiceName),
      warning = function(w) invokeRestart("muffleWarning"),
      error = function(e) {
        return(NULL)
      }
    ),
    error = function(e) { }
  )
  if (KorAPUrl %in% keyList$username) {
    key_get(accessTokenServiceName, KorAPUrl)
  } else {
    NULL
  }
}


warnIfNotAuthorized <- function(kco) {
  if (kco@authorizationSupported & is.null(kco@accessToken) & is.null(kco@oauthClient)) {
    warning(
      paste0(
        "In order to receive KWICs also from corpora with restricted licenses, you may need to\n",
        "authorize your application with an access token or the auth() method.\n",
        "To generate an access token, login to KorAP and navigate to KorAP's OAuth settings <",
        kco@KorAPUrl,
        "settings/oauth#page-top>"
      )
    )
  }
}

# Deliberately not the package version: the index revision in the cache key
# already invalidates entries when the corpus changes, so a release must not
# throw away hours of cached queries. Raise this only when apiCall() changes
# what it stores. Frozen at the directory name 1.5.x used, to keep those caches.
cacheGeneration <- "1.5"

KorAPCacheSubDir <- function() {
  paste0("RKorAPClient_", cacheGeneration)
}

setGeneric("apiCall", function(kco, ...) standardGeneric("apiCall"))

# how often a request is tried, and how long it may wait in all, when the
# server answers 429 (Too Many Requests) or 503 (Service Unavailable)
maxApiTries <- 10
maxRetryWaitSeconds <- 600

# Perform a request without entering the error debugger on a user interrupt.
# R's default interrupt action runs options(error), including when curl polls
# for cancellation inside R_ToplevelExec. An interrupt handler alone cannot
# prevent that first debugger entry. Scope the option to this request and let
# native interrupts unwind normally, so callers can still catch them and an
# interrupted script cannot continue with NULL or incomplete results.
# Restore the user's error handler before ordinary errors are handled, too.
performRequest <- function(req, verbose = FALSE) {
  previous <- options(error = NULL)
  on.exit(options(previous), add = TRUE)
  withCallingHandlers(
    httr2::req_perform(req),
    error = function(e) options(previous),
    interrupt = function(e) log_info(verbose, "\nRequest cancelled by user.\n")
  )
}

#' Seconds to wait before retrying a request, as the server asks
#'
#' Reads the Retry-After header of a 429 or 503 response. Kustvakt rounds it
#' down to full seconds, hence the extra second.
#'
#' @param resp httr2 response
#' @param verbose logical that decides if the wait is reported
#' @return seconds to wait, or `NA` to let httr2 back off exponentially
#' @noRd
retryAfterSeconds <- function(resp, verbose = FALSE) {
  seconds <- suppressWarnings(as.numeric(httr2::resp_header(resp, "Retry-After", default = NA)))
  if (is.na(seconds)) {
    return(NA)
  }
  seconds <- seconds + 1
  log_info(
    verbose, "\n", ansi("The KorAP server asks to slow down", "yellow"),
    " (", httr2::resp_status(resp), " ", httr2::resp_status_desc(resp), "), retrying in ",
    seconds, "s\n"
  )
  seconds
}

## quiets concerns of R CMD check re: the .'s that appear in pipelines
utils::globalVariables(c("."))

#' Key of a cached API response
#'
#' Results that the server computes the same for everybody, such as counts
#' without access rewrite and corpus statistics, belong to the index rather than
#' to the address it was reached by: an index revision identifies the index from
#' its segments, so that the same counts are found again via an SSH tunnel, a
#' renamed host or a copy of the index. Other results keep the full URL and the
#' access token, as they may depend on the instance's license rules.
#'
#' @param kco [KorAPConnection()] object
#' @param url request URL
#' @param metadataOnly whether the result is independent of access rights
#' @return list to use as R.cache key
#' @noRd
apiCacheKey <- function(kco, url, metadataOnly) {
  if (metadataOnly && knownIndexRevision(kco@indexRevision) && startsWith(url, kco@apiUrl)) {
    list(substring(url, nchar(kco@apiUrl) + 1), kco@indexRevision)
  } else {
    list(url, if (!metadataOnly) kco@accessToken, kco@indexRevision)
  }
}

# Krill reports "null" for an empty index, which identifies nothing.
knownIndexRevision <- function(revision) {
  is.character(revision) && length(revision) == 1 && !is.na(revision) && nzchar(revision) && revision != "null"
}

#' Internal API call method
#' @keywords internal
#' @aliases apiCall
#' @param kco KorAPConnection object
#' @param url request url
#' @param json logical that determines if JSON result is expected
#' @param getHeaders logical that determines if headers and content should be returned (as a list)
#' @param cache whether to use the local response cache
#' @param timeout request timeout in seconds
#' @param verbose whether to report cancellation in the progress output
#' @importFrom jsonlite fromJSON
#' @importFrom curl has_internet
#' @import httr2
#' @export
setMethod("apiCall", "KorAPConnection", function(kco, url, json = TRUE, getHeaders = FALSE, cache = kco@cache, timeout = kco@timeout, verbose = kco@verbose) {
  result <- ""
  # The token cannot change metadata-only results (the server skips its license
  # rewrite for them) or corpus statistics, so a renewed token must not discard
  # their cache (#32). Checked against KorAP with and without token and VPN.
  metadataOnly <- grepl("access-rewrite-disabled=true", url, fixed = TRUE) ||
    startsWith(url, paste0(kco@apiUrl, "statistics?"))
  cacheKey <- apiCacheKey(kco, url, metadataOnly)

  # Handle caching if enabled
  if (cache) {
    result <- R.cache::loadCache(dir = KorAPCacheSubDir(), key = cacheKey)
    # shortcut: entries written before #32 still carry the token; drop with the next cacheGeneration
    if (is.null(result) && metadataOnly && !is.null(kco@accessToken)) {
      result <- R.cache::loadCache(dir = KorAPCacheSubDir(), key = list(url, kco@accessToken, kco@indexRevision))
    }
    # shortcut: entries written before the cache followed the index revision; drop with the next cacheGeneration
    if (is.null(result) && metadataOnly) {
      result <- R.cache::loadCache(dir = KorAPCacheSubDir(), key = list(url, NULL, kco@indexRevision))
    }
    # an error response that earlier versions cached is requested again
    if (is.list(result) && !is.null(result$errors)) result <- NULL
    if (!is.null(result)) {
      if (!is.null(result$meta)) result$meta$cached <- "local"
      return(result)
    }
  }

  # Check for internet connection
  if (!curl::has_internet()) {
    message("No internet connection.")
    return(invisible(NULL))
  }

  maintenanceNotices(kco)

  # Create the request
  # disable the curl low-speed abort (r-curl kills "stalled" transfers
  # with less than 1 byte/s after 600s by default): long running
  # searches are guarded by the overall request timeout instead
  # Kustvakt limits the number of requests per access token and answers
  # with 429 and a Retry-After header beyond that, so that fetching many
  # pages waits for the limit to recover instead of failing
  req <- httr2::request(url) |>
    httr2::req_user_agent(kco@userAgent) |>
    httr2::req_options(low_speed_limit = 0, low_speed_time = 0) |>
    httr2::req_timeout(timeout) |>
    httr2::req_retry(
      max_tries = maxApiTries,
      max_seconds = maxRetryWaitSeconds,
      after = function(resp) retryAfterSeconds(resp, kco@verbose)
    )

  if (!is.null(kco@oauthClient)) {
    req <- req |> oauthRefresh(kco@oauthClient, scope = kco@oauthScope, kco)
  } else if (!is.null(kco@accessToken)) {
    req <- req |> httr2::req_auth_bearer_token(kco@accessToken)
  }

  resp <- tryCatch(req |> performRequest(verbose = verbose),
    error = function(e) {
      if (is.null(e$resp)) {
        message(paste("Error: ", e$message, collapse = " "), if ("parent" %in% names(e)) paste0("\n", e$parent$message) else "")
        return(invisible(NULL))
      }
      return(e$resp)
    }
  )

  if (is.null(resp)) {
    return(invisible(NULL))
  }

  if (resp |> httr2::resp_status() != 200) {
    message("Error: Request failed with status ", resp |> httr2::resp_status(), ": ", resp |> httr2::resp_status_desc())
    if (resp |> httr2::resp_content_type() == "application/json") {
      result <- tryCatch(
        resp |> httr2::resp_body_json(),
        error = function(e) {
          # Kustvakt labels some plain text error messages as JSON
          message("Error details: ", trimws(resp |> httr2::resp_body_string()))
          return(NULL)
        }
      )
      # Handle errors in the response (if any)
      if (!is.null(result$errors)) {
        errors <- result$errors
        warning_msgs <- if (is.data.frame(errors)) {
          apply(errors, 1, function(warning) paste(warning[1], ": ", warning[2]))
        } else {
          lapply(errors, function(error) paste(error, collapse = " "))
        }
        message(paste("Warning: ", warning_msgs, collapse = "\n"))
      }
    }
    return(invisible(NULL))
  }

  # Process JSON response or raw text based on `json` parameter
  if (json) {
    content_type <- resp |> httr2::resp_content_type()
    if (!content_type %in% c("application/json", "application/ld+json")) {
      message("API did not return JSON")
      return(invisible(NULL))
    }

    result <- tryCatch(
      resp |> httr2::resp_body_string() |> jsonlite::fromJSON(),
      error = function(e) {
        message("Failed to parse JSON: ", e$message)
        return(NULL)
      }
    )

    # Handle warnings in the response (if any)
    if (!is.null(result$warnings)) {
      warnings <- result$warnings
      warning_msgs <- if (is.data.frame(warnings)) {
        apply(warnings, 1, function(warning) paste(warning[1], ": ", warning[2]))
      } else {
        lapply(warnings, function(warning) paste(warning, collapse = " "))
      }
      message(paste0("\nWarning: ", paste(warning_msgs, collapse = " ")))
      if (cache & any(grepl("682", warning_msgs))) {
        cache <- FALSE
        log_info(kco@verbose, "Caching will be skipped because of warnings ")
      }
    }

    # KorAP reports some failures with status 200, e.g. a query that Krill
    # rejects, which then lacks a result count: treat them as failed requests.
    if (is.list(result) && !is.null(result$errors)) {
      errors <- result$errors
      error_msgs <- if (is.data.frame(errors) || is.matrix(errors)) {
        apply(errors, 1, paste, collapse = ": ")
      } else {
        vapply(errors, paste, "", collapse = " ")
      }
      message("Error: ", paste(error_msgs, collapse = "\n"))
      return(invisible(NULL))
    }
  } else {
    result <- resp |> httr2::resp_body_string()
  }

  # Save to cache if enabled
  if (cache && resp |> httr2::resp_status() == 200) {
    R.cache::saveCache(result, key = cacheKey, dir = KorAPCacheSubDir(), compress = TRUE)
  }

  # Return headers and content as a list if `getHeaders` is TRUE
  if (getHeaders) {
    list(headers = resp |> httr2::resp_headers(), content = result)
  } else {
    result
  }
})

setGeneric("clearCache", function(kco) standardGeneric("clearCache"))

#' Clear local cache
#'
#' Clears the local cache of API responses. Cached responses are kept across
#' package updates and are refetched automatically when the corpus index changes.
#' Useful when you want to force fresh data retrieval or free up disk space.
#'
#' @family connection-initialization
#' @param kco KorAPConnection object
#' @return Invisible NULL (function called for side effects)
#' @examples
#' \dontrun{
#' kco <- KorAPConnection()
#' clearCache(kco)
#' }
#'
#' @aliases clearCache
#' @export
setMethod("clearCache", "KorAPConnection", function(kco) {
  R.cache::clearCache(dir = KorAPCacheSubDir())
})

#' Display KorAPConnection object
#' @keywords internal
#' @param object KorAPConnection object
#' @export
setMethod("show", "KorAPConnection", function(object) {
  cat("<KorAPConnection>", "\n")
  cat("apiUrl: ", object@apiUrl, "\n")
})

##' Funtion KorAPConnection()
##'
##' Wrappper function for KorAPConnection()
##'
##' @rdname KorAPConnection-constructor
##' @name KorAPConnection-constructor
##' @export
## XKorAPConnection <- function(...) KorAPConnection(...)
