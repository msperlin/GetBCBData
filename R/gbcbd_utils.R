#' Tests for an internet connection
#'
#' @noRd
gbcbd_test_internet <- function() {
  test_internet <- curl::has_internet()

  if (!test_internet) {
    stop('No internet connection found...')
  }
}

#' Returns default cache folder
#'
#' Internal use. Uses \code{getOption('GetBCBData.cache_path')} when set,
#' otherwise falls back to a subdirectory of \code{tempdir()}.
#'
#' @noRd
gbcbd_get_default_cache_folder <- function() {
  opt <- getOption('GetBCBData.cache_path')
  if (!is.null(opt) && is.character(opt) && length(opt) == 1 && nzchar(opt)) {
    return(opt)
  }

  return(file.path(tempdir(), 'gbcbd_cache'))
}

#' Returns default cache max age (in seconds)
#'
#' Internal use. Uses \code{getOption('GetBCBData.cache_max_age', Inf)}.
#'
#' @noRd
gbcbd_get_default_cache_max_age <- function() {
  getOption('GetBCBData.cache_max_age', Inf)
}

#' Inspects the GetBCBData cache directory
#'
#' Reports the path, file count, total size, and modification timestamps of
#' cached responses stored by \code{GetBCBData}.
#'
#' To use a persistent cross-session cache, set
#' \code{options(GetBCBData.cache_path = tools::R_user_dir('GetBCBData', 'cache'))}.
#'
#' @param cache_path Path to the cache folder. Defaults to
#'   \code{getOption('GetBCBData.cache_path')} or a temporary directory.
#'
#' @return A one-row tibble with columns \code{cache_path}, \code{exists},
#'   \code{n_files}, \code{size_bytes}, \code{size_mb}, \code{oldest_file},
#'   and \code{newest_file}.
#' @export
#'
#' @examples
#' gbcbd_cache_info()
gbcbd_cache_info <- function(cache_path = gbcbd_get_default_cache_folder()) {
  if (!is.character(cache_path) || length(cache_path) != 1 || is.na(cache_path) || !nzchar(cache_path)) {
    stop('Argument cache_path should be a single non-empty string.')
  }

  exists_dir <- dir.exists(cache_path)

  if (!exists_dir) {
    return(dplyr::tibble(
      cache_path = cache_path,
      exists = FALSE,
      n_files = 0L,
      size_bytes = 0,
      size_mb = 0,
      oldest_file = as.POSIXct(NA),
      newest_file = as.POSIXct(NA)
    ))
  }

  files <- list.files(cache_path, full.names = TRUE, recursive = TRUE, all.files = FALSE)
  files <- files[!file.info(files)$isdir]

  if (length(files) == 0L) {
    return(dplyr::tibble(
      cache_path = cache_path,
      exists = TRUE,
      n_files = 0L,
      size_bytes = 0,
      size_mb = 0,
      oldest_file = as.POSIXct(NA),
      newest_file = as.POSIXct(NA)
    ))
  }

  info <- file.info(files)
  total_bytes <- sum(info$size, na.rm = TRUE)

  dplyr::tibble(
    cache_path = cache_path,
    exists = TRUE,
    n_files = as.integer(length(files)),
    size_bytes = as.numeric(total_bytes),
    size_mb = round(as.numeric(total_bytes) / (1024^2), 4),
    oldest_file = min(info$mtime, na.rm = TRUE),
    newest_file = max(info$mtime, na.rm = TRUE)
  )
}

#' Clears the GetBCBData cache directory
#'
#' Deletes cached files from \code{cache_path} and resets internal memoised
#' function handles.
#'
#' @param cache_path Path to the cache folder. Defaults to
#'   \code{getOption('GetBCBData.cache_path')} or a temporary directory.
#' @param be_quiet Logical. Should status messages be suppressed? Defaults to
#'   \code{FALSE}.
#'
#' @return Invisibly returns the number of removed cache files (integer).
#' @export
#'
#' @examples
#' gbcbd_clear_cache(cache_path = file.path(tempdir(), 'gbcbd_example_cache'))
gbcbd_clear_cache <- function(cache_path = gbcbd_get_default_cache_folder(),
                              be_quiet = FALSE) {
  if (!is.character(cache_path) || length(cache_path) != 1 || is.na(cache_path) || !nzchar(cache_path)) {
    stop('Argument cache_path should be a single non-empty string.')
  }
  gbcbd_check_logical(be_quiet, 'be_quiet')

  info <- gbcbd_cache_info(cache_path)
  n_removed <- info$n_files

  if (info$exists) {
    unlink(cache_path, recursive = TRUE)
  }

  # reset cached memoised functions in package env
  rm(list = ls(envir = .gbcbd_env), envir = .gbcbd_env)

  if (!be_quiet) {
    if (n_removed > 0L) {
      cli::cli_alert_success("Cleared {n_removed} cached file{?s} from '{cache_path}'.")
    } else {
      cli::cli_alert_info("Cache directory '{cache_path}' was already empty.")
    }
  }

  invisible(n_removed)
}

# hidden environment for memoization
.gbcbd_env <- new.env(parent = emptyenv())

#' Validates a single non-NA logical argument
#'
#' @noRd
gbcbd_check_logical <- function(x, arg_name) {
  if (!is.logical(x) || length(x) != 1 || is.na(x)) {
    stop(paste0('Argument ', arg_name, ' should be either TRUE or FALSE.'))
  }
}

#' Validates cache_max_age (positive number or Inf)
#'
#' @noRd
gbcbd_check_cache_max_age <- function(cache_max_age) {
  if (!is.numeric(cache_max_age) || length(cache_max_age) != 1 ||
      is.na(cache_max_age) || cache_max_age <= 0) {
    stop('Argument cache_max_age should be a positive number of seconds (or Inf).')
  }
}

#' Normalizes id input (vector or data.frame with id column)
#'
#' @noRd
gbcbd_parse_id_input <- function(id) {
  if (is.data.frame(id)) {
    if (!('id' %in% names(id))) {
      stop("When 'id' is a data.frame, it must contain an 'id' column.")
    }
    if (nrow(id) == 0L) {
      stop("Argument 'id' data.frame has zero rows.")
    }

    vec <- id$id
    if ('series_name' %in% names(id)) {
      nm <- as.character(id$series_name)
    } else {
      nm <- paste0('id = ', vec)
    }
    names(vec) <- nm
    id <- vec
  }

  if (!(is.numeric(id) || is.character(id)) || length(id) == 0L) {
    stop('Argument id should be a non-empty vector of ids (e.g. c("Selic" = 11)) or a data.frame with an "id" column.')
  }

  if (anyNA(id)) {
    stop('Argument id cannot contain NA values.')
  }

  if (is.null(names(id))) {
    names(id) <- paste0('id = ', id)
  } else {
    nm <- names(id)
    missing_nm <- is.na(nm) | !nzchar(trimws(nm))
    nm[missing_nm] <- paste0('id = ', id[missing_nm])
    names(id) <- nm
  }

  return(id)
}

#' Low-level HTTP GET wrapper (isolated for easy mocking in tests)
#'
#' @noRd
gbcbd_http_fetch_raw <- function(url, timeout = getOption('GetBCBData.timeout', 30)) {
  h <- curl::new_handle(timeout = timeout)
  curl::curl_fetch_memory(url, handle = h)
}

#' Unified HTTP GET + JSON parser with exponential backoff retries and timeout
#'
#' @noRd
gbcbd_http_get_json <- function(url,
                                max_retries = 3L,
                                timeout = getOption('GetBCBData.timeout', 30),
                                pause = 0.2,
                                be_quiet = TRUE,
                                label = NULL) {
  last_err <- NULL
  attempt <- 1L

  while (attempt <= max_retries) {
    if (attempt == 1L && pause > 0) {
      Sys.sleep(pause)
    }

    res <- tryCatch(
      suppressWarnings(gbcbd_http_fetch_raw(url, timeout = timeout)),
      error = function(e) e
    )

    if (!inherits(res, 'error') && identical(res$status_code, 200L)) {
      parsed <- tryCatch({
        txt <- rawToChar(res$content)
        Encoding(txt) <- 'UTF-8'
        jsonlite::fromJSON(txt)
      }, error = function(e) e)

      if (!inherits(parsed, 'error')) {
        return(parsed)
      }
      last_err <- parsed
    } else if (inherits(res, 'error')) {
      last_err <- res
    } else {
      last_err <- simpleError(paste0('BCB-SGS OData API failed with HTTP status ', res$status_code))
    }

    if (attempt < max_retries) {
      wait_time <- 2 ^ attempt
      if (!be_quiet) {
        lbl <- if (!is.null(label)) paste0(' for ', label) else ''
        cli::cli_alert_warning("Fetch failed{lbl}. Retrying in {wait_time}s (attempt {attempt}/{max_retries})...")
      }
      Sys.sleep(wait_time)
    }

    attempt <- attempt + 1L
  }

  stop(last_err)
}

#' Function for switching JSON fetcher depending on memoise settings
#'
#' Internal use. Returns a plain or memoised JSON fetcher for a given
#' \code{cache_path} and \code{cache_max_age}.
#'
#' @noRd
gbcbd_get_JSON_fct <- function(use_memoise = TRUE,
                               cache_path = gbcbd_get_default_cache_folder(),
                               cache_max_age = gbcbd_get_default_cache_max_age(),
                               max_retries = 3L,
                               be_quiet = TRUE,
                               label = NULL) {

  fct_to_use <- function(url) {
    gbcbd_http_get_json(url,
                        max_retries = max_retries,
                        be_quiet = be_quiet,
                        label = label)
  }

  if (!use_memoise) {
    return(fct_to_use)
  }

  cache_key <- paste0(cache_path, '::', cache_max_age)

  if (exists('fct_JSON_memoized', envir = .gbcbd_env)) {
    if (identical(get('cache_key', envir = .gbcbd_env), cache_key)) {
      return(get('fct_JSON_memoized', envir = .gbcbd_env))
    }
  }

  cache_obj <- memoise::cache_filesystem(cache_path)

  # Memoise a wrapper without capturing per-call label/be_quiet in the cache key
  base_fetch <- function(url) {
    gbcbd_http_get_json(url, max_retries = 3L, be_quiet = TRUE)
  }

  if (is.finite(cache_max_age)) {
    fct_JSON <- memoise::memoise(
      f = base_fetch,
      ~memoise::timeout(cache_max_age),
      cache = cache_obj
    )
  } else {
    fct_JSON <- memoise::memoise(
      f = base_fetch,
      cache = cache_obj
    )
  }

  assign('fct_JSON_memoized', fct_JSON, envir = .gbcbd_env)
  assign('cache_key', cache_key, envir = .gbcbd_env)

  return(fct_JSON)
}
