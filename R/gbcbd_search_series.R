#' Searches BCB-SGS series by text
#'
#' Searches the BCB-SGS catalog (sistema gerenciador de series temporais) for
#' series whose name matches a given text. The search is performed against the
#' official BCB-SGS OData API
#' (<https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html>). The returned
#' \code{id} column can be passed directly to \code{\link{gbcbd_get_series}}.
#'
#' @param search_text A single string with the text to search for (e.g. 'selic').
#' @param max_results Maximum number of series to return. Use \code{Inf} for no limit.
#' @param be_quiet Logical. Should functions output messages to screen? - FALSE (default) or TRUE
#' @param use_memoise Logical. Sets the use of caching system - TRUE (default) or FALSE
#' @param cache_path Path to save cache files - 'gbcbd_cache' (default)
#'
#' @return A tibble with the columns \code{id}, \code{series_name},
#'   \code{status}, \code{frequency} and \code{last_date}. Returns zero rows
#'   when nothing matches.
#' @export
#'
#' @examples
#'
#' \dontrun{
#' df_search <- gbcbd_search_series('selic')
#' print(df_search)
#'
#' # fetch the first matching series
#' my_id <- df_search$id[1]
#' names(my_id) <- df_search$series_name[1]
#' df_series <- gbcbd_get_series(my_id)
#' }
gbcbd_search_series <- function(search_text,
                                max_results = 100,
                                be_quiet = FALSE,
                                use_memoise = TRUE,
                                cache_path = gbcbd_get_default_cache_folder()) {

  # verify arguments
  if (!is.character(search_text) || length(search_text) != 1 || is.na(search_text)) {
    stop('Argument search_text should be a single string.')
  }

  search_text <- trimws(search_text)
  if (!nzchar(search_text)) {
    stop('Argument search_text should be a non-empty string.')
  }

  if (!is.numeric(max_results) || length(max_results) != 1 ||
      is.na(max_results) || max_results <= 0) {
    stop('Argument max_results should be a positive number (use Inf for no limit).')
  }

  check_logical <- function(x, arg_name) {
    if (!is.logical(x) || length(x) != 1 || is.na(x)) {
      stop(paste0('Argument ', arg_name, ' should be either TRUE or FALSE.'))
    }
  }

  check_logical(be_quiet, 'be_quiet')
  check_logical(use_memoise, 'use_memoise')

  # check for internet connection
  gbcbd_test_internet()

  if (!be_quiet) {
    cli::cli_alert_info("Searching BCB-SGS series for '{search_text}'")
  }

  fct_search <- gbcbd_search_get_fct(use_memoise, cache_path)
  df_out <- fct_search(search_text, max_results)

  if (!be_quiet) {
    cli::cli_alert_success("Found {nrow(df_out)} series matching '{search_text}'")
  }

  return(df_out)
}

#' Returns the search function, possibly memoised
#'
#' Internal use. Switches between the plain and the memoised version of the
#' search depending on the user choice and the cache path.
#'
#' @noRd
gbcbd_search_get_fct <- function(use_memoise = TRUE,
                                 cache_path = gbcbd_get_default_cache_folder()) {

  if (!use_memoise) {
    return(gbcbd_search_fetch_all)
  }

  # check if memoized function exists in env for the same cache path
  if (exists('fct_search_memoized', envir = .gbcbd_env)) {
    if (identical(get('search_cache_path', envir = .gbcbd_env), cache_path)) {
      return(get('fct_search_memoized', envir = .gbcbd_env))
    }
  }

  fct_search <- memoise::memoise(f = gbcbd_search_fetch_all,
                                 cache = memoise::cache_filesystem(cache_path))

  assign('fct_search_memoized', fct_search, envir = .gbcbd_env)
  assign('search_cache_path', cache_path, envir = .gbcbd_env)

  return(fct_search)
}

#' Builds the OData /Series URL for a text search
#'
#' @noRd
gbcbd_search_url <- function(search_text,
                             skip = 0L,
                             top = NULL) {

  escaped <- gsub("'", "''", tolower(search_text), fixed = TRUE)
  filter_expr <- sprintf("contains(tolower(Nome),'%s')", escaped)

  top_param <- if (!is.null(top) && top < gbcbd_odata_page_size()) {
    paste0('&$top=', as.integer(top))
  } else {
    ''
  }

  my_url <- paste0(
    gbcbd_odata_base_url(), '/Series?',
    '$filter=', curl::curl_escape(filter_expr),
    '&$orderby=', curl::curl_escape('Codigo asc'),
    top_param,
    '&$skip=', as.integer(skip),
    '&$format=json'
  )

  return(my_url)
}

#' Fetches and parses all pages of a search (internal use)
#'
#' @noRd
gbcbd_search_fetch_all <- function(search_text, max_results) {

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

    page_now <- gbcbd_search_fetch_page(search_text,
                                        skip = skip,
                                        top = remaining)

    if (nrow(page_now$df) == 0L) break

    pages[[length(pages) + 1L]] <- page_now$df
    n_collected <- n_collected + nrow(page_now$df)

    if (!page_now$has_next) break
    if (is.finite(max_results) && n_collected >= max_results) break

    skip <- skip + nrow(page_now$df)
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
gbcbd_search_fetch_page <- function(search_text,
                                    skip = 0L,
                                    top = NULL) {

  my_url <- gbcbd_search_url(search_text, skip = skip, top = top)
  res <- curl::curl_fetch_memory(my_url)

  if (res$status_code != 200) {
    stop(paste0('BCB-SGS search failed with HTTP status ', res$status_code))
  }

  txt <- rawToChar(res$content)
  Encoding(txt) <- 'UTF-8'
  parsed <- jsonlite::fromJSON(txt)

  val <- parsed$value
  has_next <- !is.null(parsed[['@odata.nextLink']])

  if (!is.data.frame(val) || nrow(val) == 0L) {
    return(list(df = gbcbd_search_empty_df(), has_next = FALSE))
  }

  last_dates <- if (is.null(val$DataUltimoValor)) {
    rep(NA_character_, nrow(val))
  } else {
    as.character(val$DataUltimoValor)
  }

  df_out <- dplyr::tibble(
    id = as.integer(val$Codigo),
    series_name = as.character(val$Nome),
    status = as.character(val$Situacao),
    frequency = as.character(val$Periodicidade),
    last_date = as.Date(last_dates, '%Y-%m-%d')
  )

  return(list(df = df_out, has_next = has_next))
}

#' Returns an empty search result with the right structure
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
