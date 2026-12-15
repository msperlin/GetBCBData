gbcbd_odata_base_url <- function() {
  return('https://www3.bcb.gov.br/sgspub/rest/odata')
}

gbcbd_odata_page_size <- function() {
  return(500L)
}

get_url <- function(id,
                    first_date = NULL,
                    last_date = NULL,
                    skip = 0L,
                    last_n = NULL,
                    top = NULL) {

  # 20261215: migrated to BCB-SGS OData v4 API (Comunicado BCB 46.468)
  if (!is.null(last_n)) {
    filter_expr <- sprintf('CodigoSerie eq %s', id)
    orderby_expr <- 'Data desc'
    top_param <- if (!is.null(top) && top < gbcbd_odata_page_size()) {
      paste0('&$top=', as.integer(top))
    } else {
      ''
    }
  } else {
    filter_expr <- sprintf(
      'CodigoSerie eq %s and Data ge %s and Data le %s',
      id,
      format(first_date, '%Y-%m-%d'),
      format(last_date, '%Y-%m-%d')
    )
    orderby_expr <- 'Data asc'
    top_param <- ''
  }

  my_url <- paste0(
    gbcbd_odata_base_url(), '/Valores?',
    '$filter=', curl::curl_escape(filter_expr),
    '&$orderby=', curl::curl_escape(orderby_expr),
    top_param,
    '&$skip=', as.integer(skip),
    '&$format=json'
  )

  return(my_url)
}

query_api_page <- function(my_url, fct_JSON, id, be_quiet, max_retries = 3L) {
  tryCatch(
    fct_JSON(my_url),
    error = function(e) NULL
  )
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
                      cache_max_age = gbcbd_get_default_cache_max_age(),
                      last_n = NULL,
                      max_retries = 3L) {

  if (!be_quiet) {
    if (!is.null(last_n)) {
      cli::cli_alert_info("Fetching {series_name} [id={id}] | latest {last_n} obs")
    } else {
      cli::cli_alert_info("Fetching {series_name} [id={id}] | {first_date} -> {last_date}")
    }
  }

  fct_JSON <- gbcbd_get_JSON_fct(use_memoise = use_memoise,
                                 cache_path = cache_path,
                                 cache_max_age = cache_max_age,
                                 max_retries = max_retries,
                                 be_quiet = be_quiet,
                                 label = paste0('id=', id))

  skip <- 0L
  pages <- list()
  n_collected <- 0L
  fetch_failed <- FALSE

  repeat {
    remaining <- if (!is.null(last_n)) as.integer(last_n - n_collected) else NULL
    if (!is.null(remaining) && remaining <= 0L) break

    my_url <- get_url(id = id,
                      first_date = first_date,
                      last_date = last_date,
                      skip = skip,
                      last_n = last_n,
                      top = remaining)

    res <- query_api_page(my_url, fct_JSON, id, be_quiet,
                          max_retries = max_retries)

    if (is.null(res)) {
      fetch_failed <- TRUE
      break
    }

    page_val <- res$value
    if (!is.data.frame(page_val) || nrow(page_val) == 0L) {
      break
    }

    pages[[length(pages) + 1L]] <- page_val
    n_collected <- n_collected + nrow(page_val)

    has_next <- !is.null(res[['@odata.nextLink']])
    if (!has_next) {
      break
    }

    if (!is.null(last_n) && n_collected >= last_n) {
      break
    }

    skip <- skip + nrow(page_val)
  }

  if (fetch_failed || length(pages) == 0L) {
    df <- query_api_failed_df(id, series_name, format_data)

    if (!be_quiet) {
      if (fetch_failed) {
        cli::cli_alert_danger("Failed to fetch data for id={id} after {max_retries} attempts.")
      } else if (!is.null(last_n)) {
        cli::cli_alert_danger("No data returned for id={id}.")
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

  # trim to last_n if requested and ensure chronological order
  if (!is.null(last_n)) {
    if (nrow(df) > last_n) {
      df <- df[seq_len(last_n), ]
    }
    df <- df[order(df$ref_date), ]
  }

  # change format
  if (format_data == 'wide') {
    df$id_num <- NULL
    df$series_name <- NULL
    names(df) <- c('ref_date', series_name)
  }

  return(df)
}
