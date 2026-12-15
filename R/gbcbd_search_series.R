#' Searches BCB-SGS series by text and metadata filters
#'
#' Searches the BCB-SGS catalog (sistema gerenciador de series temporais) using
#' the official BCB-SGS OData API
#' (<https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html>). Results can
#' be filtered by name text, status (active/inactive), frequency, and date of
#' latest observation. The returned tibble can be passed directly to
#' \code{\link{gbcbd_get_series}}.
#'
#' @param search_text A single string with the text to search for (e.g.
#'   \code{'selic'}), or \code{NULL} to filter only by \code{frequency},
#'   \code{updated_since}, or \code{status}.
#' @param max_results Maximum number of series to return. Use \code{Inf} for no
#'   limit.
#' @param status Filter by series status: \code{'all'} (default),
#'   \code{'active'}, or \code{'inactive'}.
#' @param frequency Optional frequency filter. Accepts English or Portuguese
#'   names (case-insensitive): \code{'daily'} (\code{'Diaria'}),
#'   \code{'weekly'} (\code{'Semanal'}), \code{'monthly'} (\code{'Mensal'}),
#'   \code{'quarterly'} (\code{'Trimestral'}), \code{'annual'} (\code{'Anual'}),
#'   or \code{'decennial'} (\code{'Decenal'}).
#' @param updated_since Optional \code{Date} or \code{'YYYY-MM-DD'} string.
#'   Returns only series with \code{last_date >= updated_since}.
#' @param be_quiet Logical. Should functions output messages to screen? - FALSE
#'   (default) or TRUE
#' @param use_memoise Logical. Sets the use of caching system - TRUE (default)
#'   or FALSE
#' @param cache_path Path to save cache files - defaults to
#'   \code{getOption('GetBCBData.cache_path')} or a temporary directory.
#' @param cache_max_age Maximum age of cached entries in seconds. Defaults to
#'   \code{getOption('GetBCBData.cache_max_age', Inf)}.
#'
#' @return A tibble with the columns \code{id}, \code{series_name},
#'   \code{status}, \code{frequency} and \code{last_date}. Returns zero rows
#'   when nothing matches.
#' @export
#'
#' @examples
#'
#' \dontrun{
#' df_search <- gbcbd_search_series('selic', status = 'active', frequency = 'daily')
#' print(df_search)
#'
#' # pass search results directly to gbcbd_get_series()
#' df_series <- gbcbd_get_series(df_search[1, ], last_n = 10)
#' }
gbcbd_search_series <- function(search_text = NULL,
                                max_results = 100,
                                status = 'all',
                                frequency = NULL,
                                updated_since = NULL,
                                be_quiet = FALSE,
                                use_memoise = TRUE,
                                cache_path = gbcbd_get_default_cache_folder(),
                                cache_max_age = gbcbd_get_default_cache_max_age()) {

  # verify search_text
  if (!is.null(search_text)) {
    if (!is.character(search_text) || length(search_text) != 1 || is.na(search_text)) {
      stop('Argument search_text should be a single string (or NULL).')
    }
    search_text <- trimws(search_text)
    if (!nzchar(search_text)) {
      stop('Argument search_text should be a non-empty string (or NULL).')
    }
  }

  # verify status
  status_norm <- gbcbd_normalize_status(status)

  # verify frequency
  freq_norm <- gbcbd_normalize_frequency(frequency)

  # verify updated_since
  updated_date <- NULL
  if (!is.null(updated_since)) {
    updated_date <- tryCatch(as.Date(updated_since), error = function(e) as.Date(NA))
    if (length(updated_date) != 1 || anyNA(updated_date)) {
      stop('Argument updated_since is not a valid date!')
    }
  }

  if (is.null(search_text) && is.null(freq_norm) && is.null(updated_date) && status_norm == 'all') {
    stop("Provide at least one filter: 'search_text', 'status', 'frequency', or 'updated_since'.")
  }

  if (!is.numeric(max_results) || length(max_results) != 1 ||
      is.na(max_results) || max_results <= 0) {
    stop('Argument max_results should be a positive number (use Inf for no limit).')
  }

  gbcbd_check_logical(be_quiet, 'be_quiet')
  gbcbd_check_logical(use_memoise, 'use_memoise')
  gbcbd_check_cache_max_age(cache_max_age)

  # check for internet connection
  gbcbd_test_internet()

  if (!be_quiet) {
    label <- if (!is.null(search_text)) paste0("'", search_text, "'") else "filters"
    cli::cli_alert_info("Searching BCB-SGS series for {label}")
  }

  fct_JSON <- gbcbd_get_JSON_fct(use_memoise = use_memoise,
                                 cache_path = cache_path,
                                 cache_max_age = cache_max_age,
                                 be_quiet = be_quiet,
                                 label = 'search')

  df_out <- gbcbd_search_fetch_all(search_text = search_text,
                                   max_results = max_results,
                                   status = status_norm,
                                   frequency = freq_norm,
                                   updated_since = updated_date,
                                   fct_JSON = fct_JSON)

  if (!be_quiet) {
    cli::cli_alert_success("Found {nrow(df_out)} matching series")
  }

  return(df_out)
}

#' Normalizes status filter argument
#'
#' @noRd
gbcbd_normalize_status <- function(status) {
  if (!is.character(status) || length(status) != 1 || is.na(status)) {
    stop("Argument status should be one of 'all', 'active', or 'inactive'.")
  }
  s <- tolower(trimws(status))
  if (s %in% c('all', 'todas')) return('all')
  if (s %in% c('active', 'ativa')) return('Ativa')
  if (s %in% c('inactive', 'desativada')) return('Desativada')

  stop("Argument status should be one of 'all', 'active', or 'inactive'.")
}

#' Normalizes frequency filter argument to BCB OData Periodicidade values
#'
#' @noRd
gbcbd_normalize_frequency <- function(frequency) {
  if (is.null(frequency)) return(NULL)
  if (!is.character(frequency) || length(frequency) != 1 || is.na(frequency)) {
    stop('Argument frequency should be a single string (or NULL).')
  }

  f <- tolower(trimws(frequency))
  # strip common Portuguese accent in Diaria
  f <- gsub('\u00e1', 'a', f, fixed = TRUE)

  freq_map <- c(
    daily = 'Di\u00e1ria',
    diaria = 'Di\u00e1ria',
    weekly = 'Semanal',
    semanal = 'Semanal',
    monthly = 'Mensal',
    mensal = 'Mensal',
    quarterly = 'Trimestral',
    trimestral = 'Trimestral',
    annual = 'Anual',
    yearly = 'Anual',
    anual = 'Anual',
    decennial = 'Decenal',
    decenal = 'Decenal'
  )

  if (!(f %in% names(freq_map))) {
    stop("Argument frequency should be one of: 'daily', 'weekly', 'monthly', 'quarterly', 'annual', 'decennial' (or Portuguese equivalents).")
  }

  unname(freq_map[[f]])
}

#' Builds the OData /Series URL for a catalog search
#'
#' @noRd
gbcbd_search_url <- function(search_text = NULL,
                             frequency = NULL,
                             updated_since = NULL,
                             skip = 0L,
                             top = NULL) {

  clauses <- character()

  if (!is.null(search_text)) {
    escaped <- gsub("'", "''", tolower(search_text), fixed = TRUE)
    clauses <- c(clauses, sprintf("contains(tolower(Nome),'%s')", escaped))
  }

  if (!is.null(frequency)) {
    clauses <- c(clauses, sprintf("Periodicidade eq '%s'", frequency))
  }

  if (!is.null(updated_since)) {
    clauses <- c(clauses, sprintf("DataUltimoValor ge %s", format(updated_since, '%Y-%m-%d')))
  }

  filter_param <- if (length(clauses) > 0L) {
    paste0('$filter=', curl::curl_escape(paste(clauses, collapse = ' and ')), '&')
  } else {
    ''
  }

  top_param <- if (!is.null(top) && top < gbcbd_odata_page_size()) {
    paste0('&$top=', as.integer(top))
  } else {
    ''
  }

  my_url <- paste0(
    gbcbd_odata_base_url(), '/Series?',
    filter_param,
    '$orderby=', curl::curl_escape('Codigo asc'),
    top_param,
    '&$skip=', as.integer(skip),
    '&$format=json'
  )

  return(my_url)
}

#' Fetches and parses all pages of a search (internal use)
#'
#' @noRd
gbcbd_search_fetch_all <- function(search_text = NULL,
                                   max_results = 100,
                                   status = 'all',
                                   frequency = NULL,
                                   updated_since = NULL,
                                   fct_JSON = NULL) {

  if (is.null(fct_JSON)) {
    fct_JSON <- gbcbd_get_JSON_fct(use_memoise = FALSE)
  }

  skip <- 0L
  pages <- list()
  n_collected <- 0L

  repeat {
    remaining <- if (is.finite(max_results)) {
      as.integer(max_results - n_collected)
    } else {
      NULL
    }

    if (!is.null(remaining) && remaining <= 0L) break

    # Only pass $top when not filtering client-side by status
    page_top <- if (status == 'all') remaining else NULL

    page_now <- gbcbd_search_fetch_page(search_text = search_text,
                                        frequency = frequency,
                                        updated_since = updated_since,
                                        skip = skip,
                                        top = page_top,
                                        fct_JSON = fct_JSON)

    n_raw <- page_now$n_raw
    if (n_raw == 0L) break

    df_page <- page_now$df
    if (status != 'all') {
      df_page <- df_page[!is.na(df_page$status) & df_page$status == status, ]
    }

    if (nrow(df_page) > 0L) {
      pages[[length(pages) + 1L]] <- df_page
      n_collected <- n_collected + nrow(df_page)
    }

    if (!page_now$has_next) break
    if (is.finite(max_results) && n_collected >= max_results) break

    skip <- skip + n_raw
  }

  if (length(pages) == 0L) {
    return(gbcbd_search_empty_df())
  }

  df_out <- dplyr::bind_rows(pages)

  # remove any duplicated id (page overlaps)
  df_out <- df_out[!duplicated(df_out$id), ]

  if (is.finite(max_results) && nrow(df_out) > max_results) {
    df_out <- df_out[seq_len(max_results), ]
  }

  return(df_out)
}

#' Fetches a single result page from the BCB-SGS OData /Series endpoint
#'
#' @noRd
gbcbd_search_fetch_page <- function(search_text = NULL,
                                    frequency = NULL,
                                    updated_since = NULL,
                                    skip = 0L,
                                    top = NULL,
                                    fct_JSON = NULL) {

  if (is.null(fct_JSON)) {
    fct_JSON <- gbcbd_get_JSON_fct(use_memoise = FALSE)
  }

  my_url <- gbcbd_search_url(search_text = search_text,
                             frequency = frequency,
                             updated_since = updated_since,
                             skip = skip,
                             top = top)

  parsed <- fct_JSON(my_url)
  val <- parsed$value
  has_next <- !is.null(parsed[['@odata.nextLink']])

  df_out <- gbcbd_parse_series_df(val)
  return(list(df = df_out, n_raw = nrow(df_out), has_next = has_next))
}

#' Parses OData /Series JSON value array into a standard tibble
#'
#' @noRd
gbcbd_parse_series_df <- function(val) {
  if (!is.data.frame(val) || nrow(val) == 0L) {
    return(gbcbd_search_empty_df())
  }

  last_dates <- if (is.null(val$DataUltimoValor)) {
    rep(NA_character_, nrow(val))
  } else {
    as.character(val$DataUltimoValor)
  }

  dplyr::tibble(
    id = as.integer(val$Codigo),
    series_name = as.character(val$Nome),
    status = as.character(val$Situacao),
    frequency = as.character(val$Periodicidade),
    last_date = as.Date(last_dates, '%Y-%m-%d')
  )
}

#' Returns an empty search/metadata result with the right structure
#'
#' @noRd
gbcbd_search_empty_df <- function() {
  dplyr::tibble(
    id = integer(),
    series_name = character(),
    status = character(),
    frequency = character(),
    last_date = as.Date(character())
  )
}
