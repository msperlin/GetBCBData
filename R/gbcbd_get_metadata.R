#' Fetches metadata for BCB-SGS series by ID
#'
#' Queries the BCB-SGS OData \code{/Series} endpoint
#' (<https://www3.bcb.gov.br/sgspub/rest/swagger-ui/index.html>) to retrieve
#' metadata (series name, status, frequency, and date of latest observation)
#' for one or more series IDs without downloading time-series values.
#'
#' @param id Vector of BCB-SGS series IDs (e.g. \code{c(432, 433)}) or a
#'   data.frame containing an \code{id} column.
#' @param be_quiet Logical. Should status messages be suppressed? Defaults to
#'   \code{FALSE}.
#' @param use_memoise Logical. Should responses be cached using \code{memoise}?
#'   Defaults to \code{TRUE}.
#' @param cache_path Path to save cache files. Defaults to
#'   \code{getOption('GetBCBData.cache_path')} or a temporary directory.
#' @param cache_max_age Maximum age of cached entries in seconds. Defaults to
#'   \code{getOption('GetBCBData.cache_max_age', Inf)}.
#'
#' @return A tibble with columns \code{id}, \code{series_name}, \code{status},
#'   \code{frequency}, and \code{last_date}, ordered to match the requested
#'   \code{id}s. IDs not found in the catalog are omitted (with a warning unless
#'   \code{be_quiet = TRUE}).
#' @export
#'
#' @examples
#' \dontrun{
#' gbcbd_get_metadata(c(432, 433, 1))
#' }
gbcbd_get_metadata <- function(id,
                               be_quiet = FALSE,
                               use_memoise = TRUE,
                               cache_path = gbcbd_get_default_cache_folder(),
                               cache_max_age = gbcbd_get_default_cache_max_age()) {

  id_vec <- gbcbd_parse_id_input(id)
  gbcbd_check_logical(be_quiet, 'be_quiet')
  gbcbd_check_logical(use_memoise, 'use_memoise')
  gbcbd_check_cache_max_age(cache_max_age)

  ids_int <- suppressWarnings(as.integer(unname(id_vec)))
  if (anyNA(ids_int)) {
    stop('All series IDs must be coercible to integers.')
  }
  ids_unique <- unique(ids_int)

  gbcbd_test_internet()

  if (!be_quiet) {
    cli::cli_alert_info("Fetching metadata for {length(ids_unique)} BCB-SGS series")
  }

  fct_JSON <- gbcbd_get_JSON_fct(use_memoise = use_memoise,
                                 cache_path = cache_path,
                                 cache_max_age = cache_max_age,
                                 be_quiet = be_quiet,
                                 label = 'metadata')

  # Query in chunks of 50 IDs to keep OData URLs well within length limits
  chunk_size <- 50L
  chunks <- split(ids_unique, ceiling(seq_along(ids_unique) / chunk_size))

  pages <- lapply(chunks, function(chunk_ids) {
    filter_expr <- sprintf('Codigo in (%s)', paste(chunk_ids, collapse = ','))
    my_url <- paste0(
      gbcbd_odata_base_url(), '/Series?',
      '$filter=', curl::curl_escape(filter_expr),
      '&$format=json'
    )
    parsed <- fct_JSON(my_url)
    gbcbd_parse_series_df(parsed$value)
  })

  df_out <- dplyr::bind_rows(pages)

  if (nrow(df_out) == 0L) {
    if (!be_quiet) {
      cli::cli_alert_warning("No metadata found for requested ID{?s}: {paste(ids_unique, collapse = ', ')}.")
    }
    return(gbcbd_search_empty_df())
  }

  df_out <- df_out[!duplicated(df_out$id), ]

  # Preserve requested ID order
  ord <- match(ids_unique, df_out$id)
  missing_ids <- ids_unique[is.na(ord)]
  df_out <- df_out[ord[!is.na(ord)], ]

  if (length(missing_ids) > 0L && !be_quiet) {
    cli::cli_alert_warning("Metadata not found for ID{?s}: {paste(missing_ids, collapse = ', ')}.")
  }

  if (!be_quiet) {
    cli::cli_alert_success("Retrieved metadata for {nrow(df_out)}/{length(ids_unique)} series.")
  }

  return(df_out)
}
