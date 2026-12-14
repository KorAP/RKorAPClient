#' Hide or change the credits of ECharts plots
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' The plots of the `ec_` functions name the package in grey at their bottom
#' right corner, like those of the `hc_` functions. This is the counterpart of
#' [highcharter::hc_credits()].
#'
#' @family echarts-helpers
#' @param e A plot made by one of the `ec_` functions.
#' @param enabled Whether to show the credits.
#' @param text The text to show.
#' @param href The address that a click on the text opens.
#' @return The plot with the changed credits.
#' @export
#' @examples
#' \dontrun{
#' KorAPConnection() |>
#'   frequencyQuery("Team", vc = paste("pubDate in", 2014:2018)) |>
#'   ec_freq_by_year_ci() |>
#'   ec_credits(enabled = FALSE)
#' }
ec_credits <- function(e, enabled = TRUE, text = "KorAP R Client Package",
                       href = "https://github.com/KorAP/RKorAPClient/") {
  requireEcharts()
  e$x$opts$korapCredits <- list(show = enabled, text = text, link = href)
  e
}
