#' Curated catalog of popular BCB-SGS macroeconomic and financial series
#'
#' Returns a tibble of widely used Brazilian macroeconomic and financial time
#' series from the Central Bank of Brazil (BCB-SGS), organized by category.
#' The returned tibble contains \code{id} and \code{series_name} columns, so it
#' can be passed directly to \code{\link{gbcbd_get_series}} or
#' \code{\link{gbcbd_get_metadata}}.
#'
#' @param category Optional character vector of categories to filter by
#'   (case-insensitive). Available categories: \code{'interest_rates'},
#'   \code{'inflation'}, \code{'exchange_rate'}, \code{'activity'},
#'   \code{'fiscal'}, \code{'external'}, and \code{'labor'}. Use \code{NULL}
#'   (default) to return all series.
#'
#' @return A tibble with columns \code{id} (integer), \code{series_name}
#'   (character), \code{category} (character), \code{frequency} (character),
#'   and \code{description} (character).
#' @export
#'
#' @examples
#' gbcbd_common_series()
#' gbcbd_common_series('inflation')
#'
#' \dontrun{
#' # Fetch the latest 12 observations for all curated inflation series
#' gbcbd_get_series(gbcbd_common_series('inflation'), last_n = 12)
#' }
gbcbd_common_series <- function(category = NULL) {

  df <- dplyr::tibble(
    id = c(
      # interest_rates
      432L, 11L, 4390L, 4189L, 12L, 4391L,
      # inflation
      433L, 13522L, 189L, 190L, 192L,
      # exchange_rate
      1L, 10813L,
      # activity
      24363L, 24364L, 4380L, 7326L, 22099L, 22109L,
      # fiscal
      4513L, 4505L,
      # external
      22707L,
      # labor
      24369L
    ),
    series_name = c(
      'Selic Target', 'Selic Daily', 'Selic Monthly', 'Selic Annualized',
      'CDI Daily', 'CDI Monthly',
      'IPCA Monthly', 'IPCA 12m', 'IGP-M Monthly', 'IGP-DI Monthly', 'INCC Monthly',
      'USD/BRL Sell (PTAX)', 'USD/BRL Buy (PTAX)',
      'IBC-Br', 'IBC-Br (Seasonally Adjusted)', 'GDP Monthly (BRL M)',
      'GDP Annual Real Growth', 'GDP Quarterly (Observed)',
      'GDP Quarterly (Seasonally Adjusted)',
      'Net Public Debt (% GDP)', 'Central Bank Net Debt (% GDP)',
      'Trade Balance (Monthly)',
      'Unemployment Rate (PNADC)'
    ),
    category = c(
      rep('interest_rates', 6L),
      rep('inflation', 5L),
      rep('exchange_rate', 2L),
      rep('activity', 6L),
      rep('fiscal', 2L),
      'external',
      'labor'
    ),
    frequency = c(
      'daily', 'daily', 'monthly', 'monthly', 'daily', 'monthly',
      'monthly', 'monthly', 'monthly', 'monthly', 'monthly',
      'daily', 'daily',
      'monthly', 'monthly', 'monthly', 'annual', 'quarterly', 'quarterly',
      'monthly', 'monthly',
      'monthly',
      'monthly'
    ),
    description = c(
      'Selic target interest rate defined by Copom (% p.a.)',
      'Effective Selic daily interest rate (% p.d.)',
      'Selic interest rate accumulated in the month (%)',
      'Selic interest rate accumulated in the month, annualized base 252 (% p.a.)',
      'CDI interbank deposit daily rate (% p.d.)',
      'CDI interbank deposit rate accumulated in the month (%)',
      'Broad National Consumer Price Index - IPCA monthly variation (%)',
      'Broad National Consumer Price Index - IPCA 12-month accumulated (%)',
      'General Market Price Index - IGP-M monthly variation (%)',
      'General Price Index - Internal Availability - IGP-DI monthly variation (%)',
      'National Construction Cost Index - INCC monthly variation (%)',
      'Free market USD/BRL exchange rate, sell, daily (PTAX)',
      'Free market USD/BRL exchange rate, buy, daily (PTAX)',
      'BCB Economic Activity Index - IBC-Br (index)',
      'BCB Economic Activity Index - IBC-Br, seasonally adjusted (index)',
      'Monthly GDP at current prices (R$ millions)',
      'Annual real GDP growth rate (%)',
      'Quarterly GDP at market prices, observed (index)',
      'Quarterly GDP at market prices, seasonally adjusted (index)',
      'Consolidated Public Sector Net Debt (% of GDP)',
      'Central Bank Net Debt (% of GDP)',
      'Monthly trade balance - Balance of Payments (US$ millions)',
      'Unemployment rate - Continuous PNAD (%)'
    )
  )

  if (is.null(category)) {
    return(df)
  }

  if (!is.character(category) || length(category) == 0L || anyNA(category)) {
    stop('Argument category should be a character vector (or NULL).')
  }

  cat_norm <- tolower(trimws(category))
  valid_cats <- unique(df$category)
  invalid <- setdiff(cat_norm, valid_cats)

  if (length(invalid) > 0L) {
    stop(paste0(
      "Unknown category: ", paste(invalid, collapse = ', '),
      ". Available categories: ", paste(valid_cats, collapse = ', '), "."
    ))
  }

  df[df$category %in% cat_norm, ]
}
