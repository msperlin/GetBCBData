#' Imports time series data from BCB-SGS System (Banco Central do Brasil, sistema de series temporais)
#'
#' Using BCB's official OData API
#' (<https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html>), this function
#' downloads data for a specific set of ids and dates (or the latest \code{last_n}
#' observations). The main advantage is the use of caching and optional parallel
#' computing for fast operations. You can search for available series using
#' \code{\link{gbcbd_search_series}}, browse popular series with
#' \code{\link{gbcbd_common_series}}, or inspect metadata with
#' \code{\link{gbcbd_get_metadata}}.
#'
#' @param id Id of time series. Accepts either a numeric/character vector
#'   (the names set the series names in the output, e.g. \code{c('SELIC' = 11)})
#'   or a \code{data.frame} containing an \code{id} column (and optional
#'   \code{series_name} column), such as the output of
#'   \code{\link{gbcbd_search_series}} or \code{\link{gbcbd_common_series}}.
#' @param first_date First date of time series (ignored when \code{last_n} is
#'   provided).
#' @param last_date Last date of time series (ignored when \code{last_n} is
#'   provided).
#' @param last_n Optional positive integer. When provided, fetches the latest
#'   \code{last_n} observations for each series (ordered chronologically)
#'   without needing to specify \code{first_date}/\code{last_date}.
#' @param format_data The format of the datasets - \code{'long'} (default,
#'   series stacked by rows) or \code{'wide'} (series as separate columns).
#' @param be_quiet Logical. Should functions output messages to screen? - FALSE
#'   (default) or TRUE
#' @param use_memoise Logical. Sets the use of caching system - TRUE (default)
#'   or FALSE
#' @param cache_path Path to save cache files. Defaults to
#'   \code{getOption('GetBCBData.cache_path')} or a temporary directory.
#' @param cache_max_age Maximum age of cached entries in seconds. Defaults to
#'   \code{getOption('GetBCBData.cache_max_age', Inf)}.
#' @param do_parallel Logical for parallel data importation - FALSE (default).
#'   Requires the suggested packages \code{future}, \code{furrr}, and
#'   \code{parallelly}.
#' @param first.date Deprecated. Use \code{first_date} instead.
#' @param last.date Deprecated. Use \code{last_date} instead.
#' @param format.data Deprecated. Use \code{format_data} instead.
#' @param be.quiet Deprecated. Use \code{be_quiet} instead.
#' @param use.memoise Deprecated. Use \code{use_memoise} instead.
#' @param cache.path Deprecated. Use \code{cache_path} instead.
#' @param do.parallel Deprecated. Use \code{do_parallel} instead.
#'
#' @return A tibble with the requested datasets
#' @export
#'
#' @examples
#'
#' \dontrun{
#' my_id <- c('Selic Rate' = 432)
#' df <- gbcbd_get_series(my_id, cache_path = tempdir())
#'
#' # Fetch only the latest 10 observations
#' df_latest <- gbcbd_get_series(my_id, last_n = 10)
#'
#' # Pipe directly from gbcbd_common_series() or gbcbd_search_series()
#' df_infl <- gbcbd_get_series(gbcbd_common_series('inflation'), last_n = 12)
#' }
gbcbd_get_series <- function(id,
                             first_date = Sys.Date() - 5*365,
                             last_date = Sys.Date(),
                             last_n = NULL,
                             format_data = 'long',
                             be_quiet = FALSE,
                             use_memoise = TRUE,
                             cache_path = gbcbd_get_default_cache_folder(),
                             cache_max_age = gbcbd_get_default_cache_max_age(),
                             do_parallel = FALSE,
                             first.date = NULL,
                             last.date = NULL,
                             format.data = NULL,
                             be.quiet = NULL,
                             use.memoise = NULL,
                             cache.path = NULL,
                             do.parallel = NULL) {

  # accept deprecated dot-case arguments, with a warning
  first_date <- gbcbd_resolve_arg(first.date, 'first.date', 'first_date',
                                  !missing(first_date), first_date)
  last_date <- gbcbd_resolve_arg(last.date, 'last.date', 'last_date',
                                 !missing(last_date), last_date)
  format_data <- gbcbd_resolve_arg(format.data, 'format.data', 'format_data',
                                   !missing(format_data), format_data)
  be_quiet <- gbcbd_resolve_arg(be.quiet, 'be.quiet', 'be_quiet',
                                !missing(be_quiet), be_quiet)
  use_memoise <- gbcbd_resolve_arg(use.memoise, 'use.memoise', 'use_memoise',
                                   !missing(use_memoise), use_memoise)
  cache_path <- gbcbd_resolve_arg(cache.path, 'cache.path', 'cache_path',
                                  !missing(cache_path), cache_path)
  do_parallel <- gbcbd_resolve_arg(do.parallel, 'do.parallel', 'do_parallel',
                                   !missing(do_parallel), do_parallel)

  # verify arguments
  args <- gbcbd_verify_args(id, first_date, last_date, last_n, format_data,
                            be_quiet, use_memoise, cache_max_age, do_parallel)
  id <- args$id
  first_date <- args$first_date
  last_date <- args$last_date
  last_n <- args$last_n

  # check for internet connection
  gbcbd_test_internet()

  # set args
  my_args <- list(id = id,
                  series_name = names(id),
                  first_date = first_date,
                  last_date = last_date,
                  last_n = list(last_n),
                  format_data = format_data,
                  be_quiet = be_quiet,
                  use_memoise = use_memoise,
                  cache_path = cache_path,
                  cache_max_age = cache_max_age)

  if (!do_parallel) {
    my_l <- purrr::pmap(.l = my_args,
                        gbcbd_get_single_series)
  } else {
    gbcbd_setup_parallel(be_quiet)

    my_l <- furrr::future_pmap(.l = my_args,
                               gbcbd_get_single_series,
                               .progress = TRUE)
  }

  # check and change desired format output
  df_out <- gbcbd_format_output(my_l, format_data)

  n_failed <- sum(vapply(my_l,
                         function(x) isTRUE(attr(x, 'fetch_failed')),
                         logical(1)))

  if (!be_quiet) {
    if (n_failed > 0) {
      cli::cli_alert_danger("Failed to fetch {n_failed}/{length(my_l)} series. Check the ids and date ranges.")
    } else {
      cli::cli_alert_success("Finished fetching data. Total rows: {nrow(df_out)}")
    }
  }

  return(df_out)
}


#' Resolves a (possibly deprecated) argument
#'
#' Allows the old dot-case argument names to keep working while the new
#' snake_case names are preferred. Errors if both are supplied at once.
#'
#' @noRd
gbcbd_resolve_arg <- function(old_value, old_name, new_name,
                              new_supplied, new_value) {
  if (is.null(old_value)) return(new_value)

  if (new_supplied) {
    stop(paste0("Use either '", new_name, "' or the deprecated '", old_name,
                "', not both."), call. = FALSE)
  }

  cli::cli_warn("Argument '{old_name}' is deprecated, use '{new_name}' instead.")

  return(old_value)
}

#' Gets a single series from BCB-SGS (internal use)
#'
#' This function should not be called directly. Its a helper for gbcbd_get_series
#'
#' @noRd
gbcbd_get_single_series <- function(id,
                                    series_name = paste0('SGS ', id),
                                    first_date = Sys.Date() - 360,
                                    last_date = Sys.Date(),
                                    last_n = NULL,
                                    format_data = 'long',
                                    be_quiet = FALSE,
                                    use_memoise = TRUE,
                                    cache_path = gbcbd_get_default_cache_folder(),
                                    cache_max_age = gbcbd_get_default_cache_max_age()) {

  df_all <- query_api(id = id,
                      series_name = series_name,
                      first_date = first_date,
                      last_date = last_date,
                      format_data = format_data,
                      be_quiet = be_quiet,
                      use_memoise = use_memoise,
                      cache_path = cache_path,
                      cache_max_age = cache_max_age,
                      last_n = last_n)

  if (!be_quiet && !isTRUE(attr(df_all, 'fetch_failed'))) {
    n_rows <- nrow(df_all)
    n_cols <- ncol(df_all)
    cli::cli_alert_success("got data with {n_rows} rows and {n_cols} columns")
  }

  return(df_all)
}

#' Verifies arguments for gbcbd_get_series
#' @noRd
gbcbd_verify_args <- function(id, first_date, last_date, last_n, format_data,
                              be_quiet, use_memoise, cache_max_age, do_parallel) {
  # normalize id (vector or data.frame) and fill missing/blank names
  id <- gbcbd_parse_id_input(id)

  if (!is.null(last_n)) {
    if (!is.numeric(last_n) || length(last_n) != 1 || is.na(last_n) ||
        !is.finite(last_n) || last_n < 1 || last_n != floor(last_n)) {
      stop('Argument last_n should be a single positive integer (or NULL).')
    }
    last_n <- as.integer(last_n)
  }

  first_date <- tryCatch(as.Date(first_date), error = function(e) as.Date(NA))
  if (length(first_date) != 1 || anyNA(first_date)) {
    stop('Argument first_date is not a valid date!')
  }

  last_date <- tryCatch(as.Date(last_date), error = function(e) as.Date(NA))
  if (length(last_date) != 1 || anyNA(last_date)) {
    stop('Argument last_date is not a valid date!')
  }

  if (is.null(last_n) && last_date < first_date) {
    stop('It seems that last_date < first_date. Check your inputs.')
  }

  possible_values <- c('long', 'wide')
  if (!(format_data %in% possible_values)) {
    stop('Input format_data should be "long" or "wide".')
  }

  gbcbd_check_logical(be_quiet, 'be_quiet')
  gbcbd_check_logical(use_memoise, 'use_memoise')
  gbcbd_check_logical(do_parallel, 'do_parallel')
  gbcbd_check_cache_max_age(cache_max_age)

  # guard against duplicate series names in wide format
  if (format_data == 'wide' && anyDuplicated(names(id)) > 0L) {
    dup_names <- unique(names(id)[duplicated(names(id))])
    cli::cli_warn("Duplicate series names detected for wide format ({paste(dup_names, collapse = ', ')}). Disambiguating with series IDs.")
    is_dup <- names(id) %in% dup_names
    names(id)[is_dup] <- paste0(names(id)[is_dup], ' [id=', id[is_dup], ']')
    if (anyDuplicated(names(id)) > 0L) {
      names(id) <- make.unique(names(id), sep = '_')
    }
  }

  return(list(id = id, first_date = first_date, last_date = last_date, last_n = last_n))
}

#' Sets up parallel processing
#' @noRd
gbcbd_setup_parallel <- function(be_quiet) {
  needed <- c('future', 'furrr', 'parallelly')
  missing_pkgs <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]

  if (length(missing_pkgs) > 0L) {
    stop(paste0(
      "Parallel execution (do_parallel = TRUE) requires the following packages: ",
      paste(missing_pkgs, collapse = ', '), ".\n",
      "Install them with: install.packages(c(",
      paste(sprintf("'%s'", missing_pkgs), collapse = ', '), "))"
    ), call. = FALSE)
  }

  # find number of used cores
  used_workers <- future::nbrOfWorkers()
  available_cores <- parallelly::availableCores()

  if (!be_quiet) {
    cli::cli_alert_info('Running parallel GetBCBData with {used_workers} cores ({available_cores} available)')
  }

  # test if plan() was called
  is_sequential <- inherits(future::plan(), "sequential")

  if (is_sequential) {
    stop(paste0('When using do_parallel = TRUE, you need to call future::plan() to configure your parallel settings. \n',
                'A suggestion, write the following lines:\n\n',
                'future::plan(future::multisession, workers = floor(parallelly::availableCores()/2))',
                '\n\n',
                'The last line should be placed just before calling GetBCBData.\n',
                'Notice it will use half of your available cores so that your OS has some room to breathe.'))
  }
}

#' Formats output of gbcbd_get_series
#' @noRd
gbcbd_format_output <- function(my_l, format_data) {
  if (format_data == 'long') {
    df_out <- dplyr::bind_rows(my_l)
  } else {
    df_out <- purrr::reduce(my_l,
                            dplyr::full_join, by = "ref_date")

    # order by date
    idx <- order(df_out$ref_date)
    df_out <- df_out[idx, ]
  }
  return(df_out)
}
