gbcbd_odata_base_url <- function() {
  return('https://www3.bcb.gov.br/sgspub/rest/odata')
}

gbcbd_odata_page_size <- function() {
  return(500L)
}

get_url <- function(id, first_date, last_date, skip = 0L) {

  # 20261215: migrated to BCB-SGS OData v4 API (Comunicado BCB 46.468)
  filter_expr <- sprintf(
    'CodigoSerie eq %s and Data ge %s and Data le %s',
    id,
    format(first_date, '%Y-%m-%d'),
    format(last_date, '%Y-%m-%d')
  )

  my_url <- paste0(
    gbcbd_odata_base_url(), '/Valores?',
    '$filter=', curl::curl_escape(filter_expr),
    '&$orderby=', curl::curl_escape('Data asc'),
    '&$skip=', as.integer(skip),
    '&$format=json'
  )

  return(my_url)
}

query_api_page <- function(my_url, fct_JSON, id, be_quiet, max_retries = 3) {

  res <- NULL
  attempt <- 1
  while (attempt <= max_retries) {
    res <- tryCatch(suppressWarnings(fct_JSON(my_url)),
                    error = function(e) NULL)

    if (!is.null(res)) break

    if (attempt < max_retries) {
      wait_time <- 2 ^ attempt
      if (!be_quiet) {
        cli::cli_alert_warning("Fetch failed for id={id}. Retrying in {wait_time}s (attempt {attempt}/{max_retries})...")
      }
      Sys.sleep(wait_time)
    }
    attempt <- attempt + 1
  }

  return(res)
}

query_api_failed_df <- function(id, series_name, format_data) {
  if (format_data == 'wide') {
    df <- dplyr::tibble(ref_date = as.Date(NA))
    df[[series_name]] <- as.numeric(NA)
  } else {
    df <- dplyr::tibble(ref_date = as.Date(NA),
                        value = as.numeric(NA),
                        id_num = id,
                        series_name = series_name)
  }

  attr(df, 'fetch_failed') <- TRUE
  return(df)
}

query_api <- function(id, series_name, first_date, last_date, format_data,
                      be_quiet,
                      use_memoise, cache_path,
                      max_retries = 3) {

  if (!be_quiet) {
    cli::cli_alert_info("Fetching {series_name} [id={id}] | {first_date} -> {last_date}")
  }

  cache_db <- cache_path
  fct_JSON <- gbcbd_get_JSON_fct(use_memoise, cache_db)

  skip <- 0L
  pages <- list()
  fetch_failed <- FALSE

  repeat {
    my_url <- get_url(id, first_date, last_date, skip = skip)

    res <- query_api_page(my_url, fct_JSON, id, be_quiet,
                          max_retries = max_retries)

    if (is.null(res)) {
      fetch_failed <- TRUE
      break
    }

    page_val <- res$value
    if (!is.data.frame(page_val) || nrow(page_val) == 0) {
      break
    }

    pages[[length(pages) + 1L]] <- page_val

    has_next <- !is.null(res[['@odata.nextLink']])
    if (!has_next) {
      break
    }

    skip <- skip + nrow(page_val)
  }

  if (fetch_failed || length(pages) == 0) {
    df <- query_api_failed_df(id, series_name, format_data)

    if (!be_quiet) {
      if (fetch_failed) {
        cli::cli_alert_danger("Failed to fetch data for id={id} after {max_retries} attempts.")
      } else {
        cli::cli_alert_danger("No data returned for id={id} in {first_date} -> {last_date}.")
      }
      cli::cli_alert_info("Check if the ID is correct using gbcbd_search_series() or at <https://www3.bcb.gov.br/sgspub/>.")
    }

    return(df)
  }

  df_raw <- dplyr::bind_rows(pages)

  df <- dplyr::tibble(
    ref_date = as.Date(df_raw$Data, '%Y-%m-%d'),
    value = as.numeric(df_raw$Valor),
    id_num = id,
    series_name = series_name
  )

  # ensure no duplicate rows across pages
  df <- unique(df)

  # change format
  if (format_data == 'wide') {
    df$id_num <- NULL
    df$series_name <- NULL
    names(df) <- c('ref_date', series_name)
  }

  return(df)
}
