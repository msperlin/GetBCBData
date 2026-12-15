make_json_resp <- function(obj, status = 200L) {
  list(
    status_code = as.integer(status),
    content = charToRaw(jsonlite::toJSON(obj, auto_unbox = TRUE))
  )
}

# --- Unified HTTP client & retries ------------------------------------------

test_that("gbcbd_http_get_json retries transient failures and succeeds", {
  attempts <- 0L

  local_mocked_bindings(
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      attempts <<- attempts + 1L
      if (attempts < 2L) {
        return(list(status_code = 503L, content = charToRaw("Service Unavailable")))
      }
      make_json_resp(list(value = list(list(Codigo = 432L))))
    }
  )

  # Speed up retry sleep by using max_retries = 2 (wait 2s once) or check attempts
  # Override Sys.sleep locally? Base Sys.sleep isn't in package ns, so test 2 attempts (2s)
  res <- gbcbd_http_get_json("https://example.test/odata",
                             max_retries = 2L,
                             pause = 0,
                             be_quiet = TRUE)
  expect_equal(attempts, 2L)
  expect_equal(res$value$Codigo, 432L)
})

test_that("gbcbd_http_get_json errors after max_retries are exhausted", {
  attempts <- 0L

  local_mocked_bindings(
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      attempts <<- attempts + 1L
      list(status_code = 500L, content = charToRaw("Internal Error"))
    }
  )

  expect_error(
    gbcbd_http_get_json("https://example.test/odata",
                        max_retries = 1L,
                        pause = 0,
                        be_quiet = TRUE),
    "HTTP status 500"
  )
  expect_equal(attempts, 1L)
})

# --- OData pagination & last_n (mocked) -------------------------------------

test_that("gbcbd_get_series paginates across @odata.nextLink and deduplicates", {
  urls_seen <- character()

  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      urls_seen <<- c(urls_seen, url)
      if (grepl("skip=0", url, fixed = TRUE)) {
        make_json_resp(list(
          value = data.frame(
            CodigoSerie = c(432L, 432L),
            Data = c("2025-01-02", "2025-01-03"),
            Valor = c(12.25, 12.25)
          ),
          `@odata.nextLink` = "https://example.test/next"
        ))
      } else {
        make_json_resp(list(
          value = data.frame(
            CodigoSerie = c(432L, 432L),
            Data = c("2025-01-03", "2025-01-06"),
            Valor = c(12.25, 12.50)
          )
        ))
      }
    }
  )

  df <- gbcbd_get_series(c(Selic = 432),
                         first_date = "2025-01-01",
                         last_date = "2025-01-10",
                         use_memoise = FALSE,
                         be_quiet = TRUE)

  expect_equal(length(urls_seen), 2L)
  expect_true(grepl("skip=2", urls_seen[2], fixed = TRUE))
  expect_equal(nrow(df), 3L) # duplicate 2025-01-03 removed
  expect_equal(df$ref_date, as.Date(c("2025-01-02", "2025-01-03", "2025-01-06")))
  expect_equal(df$value, c(12.25, 12.25, 12.50))
})

test_that("gbcbd_get_series supports last_n with descending OData query sorted ascending", {
  urls_seen <- character()

  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      urls_seen <<- c(urls_seen, url)
      make_json_resp(list(
        value = data.frame(
          CodigoSerie = c(432L, 432L, 432L),
          Data = c("2025-01-10", "2025-01-09", "2025-01-08"),
          Valor = c(13.25, 13.00, 12.75)
        )
      ))
    }
  )

  df <- gbcbd_get_series(c(Selic = 432),
                         last_n = 3,
                         use_memoise = FALSE,
                         be_quiet = TRUE)

  expect_equal(length(urls_seen), 1L)
  expect_true(grepl("Data%20desc", urls_seen[1], fixed = TRUE))
  expect_true(grepl("\\$top=3", urls_seen[1]))
  expect_equal(df$ref_date, as.Date(c("2025-01-08", "2025-01-09", "2025-01-10")))
  expect_equal(df$value, c(12.75, 13.00, 13.25))
})

test_that("gbcbd_get_series validates last_n", {
  expect_error(gbcbd_get_series(432, last_n = 0), "positive integer")
  expect_error(gbcbd_get_series(432, last_n = -5), "positive integer")
  expect_error(gbcbd_get_series(432, last_n = 2.5), "positive integer")
  expect_error(gbcbd_get_series(432, last_n = Inf), "positive integer")
  expect_error(gbcbd_get_series(432, last_n = "5"), "positive integer")
})

# --- Data frame input & duplicate/blank name guards -------------------------

test_that("gbcbd_get_series accepts a data.frame with id and optional series_name", {
  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      id_val <- if (grepl("432", url)) 432L else 433L
      make_json_resp(list(
        value = data.frame(
          CodigoSerie = id_val,
          Data = "2025-01-02",
          Valor = as.numeric(id_val)
        )
      ))
    }
  )

  df_in <- dplyr::tibble(id = c(432L, 433L), series_name = c("Selic", "IPCA"))
  df_out <- gbcbd_get_series(df_in, last_n = 1, use_memoise = FALSE, be_quiet = TRUE)
  expect_equal(df_out$series_name, c("Selic", "IPCA"))

  df_no_name <- dplyr::tibble(id = c(432L))
  df_out2 <- gbcbd_get_series(df_no_name, last_n = 1, use_memoise = FALSE, be_quiet = TRUE)
  expect_equal(df_out2$series_name, "id = 432")

  expect_error(gbcbd_get_series(dplyr::tibble(code = 432L)), "must contain an 'id' column")
  expect_error(gbcbd_get_series(dplyr::tibble(id = integer())), "zero rows")
})

test_that("wide format disambiguates duplicate series names with a warning", {
  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      id_val <- if (grepl("432", url)) 432L else 11L
      make_json_resp(list(
        value = data.frame(
          CodigoSerie = id_val,
          Data = "2025-01-02",
          Valor = as.numeric(id_val)
        )
      ))
    }
  )

  expect_warning(
    df_wide <- gbcbd_get_series(c(Rate = 432, Rate = 11),
                                last_n = 1,
                                format_data = "wide",
                                use_memoise = FALSE,
                                be_quiet = TRUE),
    "Duplicate series names"
  )

  expect_equal(names(df_wide), c("ref_date", "Rate [id=432]", "Rate [id=11]"))
  expect_equal(df_wide[["Rate [id=432]"]], 432)
  expect_equal(df_wide[["Rate [id=11]"]], 11)
})

test_that("blank names in id vector are filled with id labels", {
  parsed <- gbcbd_parse_id_input(c(Selic = 432, 11))
  expect_equal(names(parsed), c("Selic", "id = 11"))
})

# --- Metadata lookup (mocked) -----------------------------------------------

test_that("gbcbd_get_metadata fetches, orders, chunks, and reports missing IDs", {
  urls_seen <- character()

  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      urls_seen <<- c(urls_seen, url)
      make_json_resp(list(
        value = data.frame(
          Codigo = c(433L, 432L),
          Nome = c("IPCA", "Meta Selic"),
          Situacao = c("Ativa", "Ativa"),
          Periodicidade = c("Mensal", "Di\u00e1ria"),
          DataUltimoValor = c("2025-11-01", "2025-12-01")
        )
      ))
    }
  )

  # Request in order 432, 999999, 433 -> output should preserve 432, 433 order
  df_meta <- gbcbd_get_metadata(c(432, 999999, 433),
                                use_memoise = FALSE,
                                be_quiet = TRUE)

  expect_equal(length(urls_seen), 1L)
  expect_equal(df_meta$id, c(432L, 433L))
  expect_equal(df_meta$series_name, c("Meta Selic", "IPCA"))
  expect_equal(names(df_meta), c("id", "series_name", "status", "frequency", "last_date"))
  expect_s3_class(df_meta$last_date, "Date")

  # Chunking > 50 IDs triggers 2 requests
  urls_seen <- character()
  gbcbd_get_metadata(seq_len(60), use_memoise = FALSE, be_quiet = TRUE)
  expect_equal(length(urls_seen), 2L)
})

# --- Enhanced search filters (mocked) ---------------------------------------

test_that("gbcbd_search_series builds OData filters and filters status client-side", {
  urls_seen <- character()

  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      urls_seen <<- c(urls_seen, url)
      if (grepl("skip=0", url, fixed = TRUE)) {
        make_json_resp(list(
          value = data.frame(
            Codigo = c(1L, 2L),
            Nome = c("Selic old", "Selic active 1"),
            Situacao = c("Desativada", "Ativa"),
            Periodicidade = c("Di\u00e1ria", "Di\u00e1ria"),
            DataUltimoValor = c("2010-01-01", "2025-12-01")
          ),
          `@odata.nextLink` = "https://example.test/next"
        ))
      } else {
        make_json_resp(list(
          value = data.frame(
            Codigo = c(3L),
            Nome = c("Selic active 2"),
            Situacao = c("Ativa"),
            Periodicidade = c("Di\u00e1ria"),
            DataUltimoValor = c("2025-12-02")
          )
        ))
      }
    }
  )

  df <- gbcbd_search_series("selic",
                            max_results = 2,
                            status = "active",
                            frequency = "daily",
                            updated_since = "2020-01-01",
                            use_memoise = FALSE,
                            be_quiet = TRUE)

  expect_equal(length(urls_seen), 2L)
  expect_true(grepl("Periodicidade", urls_seen[1], fixed = TRUE))
  expect_true(grepl("DataUltimoValor", urls_seen[1], fixed = TRUE))
  expect_equal(df$id, c(2L, 3L))
  expect_true(all(df$status == "Ativa"))
})

test_that("gbcbd_search_series validates new filter arguments", {
  expect_error(gbcbd_search_series(), "Provide at least one filter")
  expect_error(gbcbd_search_series("selic", status = "unknown"), "all.*active.*inactive")
  expect_error(gbcbd_search_series("selic", frequency = "hourly"), "frequency")
  expect_error(gbcbd_search_series("selic", updated_since = "not-a-date"), "valid date")
})

# --- Cache helpers & TTL ----------------------------------------------------

test_that("gbcbd_cache_info, gbcbd_clear_cache, options, and cache_max_age work", {
  tmp_cache <- file.path(tempdir(), paste0("gbcbd_test_cache_", Sys.getpid()))
  on.exit(unlink(tmp_cache, recursive = TRUE), add = TRUE)

  # Non-existent cache dir
  info0 <- gbcbd_cache_info(tmp_cache)
  expect_false(info0$exists)
  expect_equal(info0$n_files, 0L)

  calls <- 0L
  local_mocked_bindings(
    gbcbd_test_internet = function() invisible(TRUE),
    gbcbd_http_fetch_raw = function(url, timeout = 30) {
      calls <<- calls + 1L
      make_json_resp(list(
        value = data.frame(
          CodigoSerie = 432L,
          Data = "2025-01-02",
          Valor = as.numeric(calls)
        )
      ))
    }
  )

  # Option override for default cache folder
  old_opt <- options(GetBCBData.cache_path = tmp_cache)
  on.exit(options(old_opt), add = TRUE)
  expect_equal(gbcbd_get_default_cache_folder(), tmp_cache)

  # First call populates cache; second hits cache
  df1 <- gbcbd_get_series(c(Selic = 432), last_n = 1, use_memoise = TRUE, be_quiet = TRUE)
  df2 <- gbcbd_get_series(c(Selic = 432), last_n = 1, use_memoise = TRUE, be_quiet = TRUE)
  expect_equal(calls, 1L)
  expect_equal(df1$value, df2$value)

  info1 <- gbcbd_cache_info(tmp_cache)
  expect_true(info1$exists)
  expect_gte(info1$n_files, 1L)
  expect_gt(info1$size_bytes, 0)

  # Clear cache forces re-fetch
  n_removed <- gbcbd_clear_cache(tmp_cache, be_quiet = TRUE)
  expect_gte(n_removed, 1L)
  expect_false(gbcbd_cache_info(tmp_cache)$exists)

  df3 <- gbcbd_get_series(c(Selic = 432), last_n = 1, use_memoise = TRUE, be_quiet = TRUE)
  expect_equal(calls, 2L)

  # TTL expiration via cache_max_age
  gbcbd_clear_cache(tmp_cache, be_quiet = TRUE)
  df_ttl1 <- gbcbd_get_series(c(Selic = 432), last_n = 1, use_memoise = TRUE,
                              cache_max_age = 0.5, be_quiet = TRUE)
  expect_equal(calls, 3L)
  Sys.sleep(0.7)
  df_ttl2 <- gbcbd_get_series(c(Selic = 432), last_n = 1, use_memoise = TRUE,
                              cache_max_age = 0.5, be_quiet = TRUE)
  expect_equal(calls, 4L)
})

# --- Curated common series helper -------------------------------------------

test_that("gbcbd_common_series returns expected catalog and filters by category", {
  df_all <- gbcbd_common_series()
  expect_s3_class(df_all, "tbl_df")
  expect_equal(names(df_all), c("id", "series_name", "category", "frequency", "description"))
  expect_gt(nrow(df_all), 15L)
  expect_equal(anyDuplicated(df_all$id), 0L)
  expect_true(all(c(432L, 433L, 1L) %in% df_all$id))

  df_infl <- gbcbd_common_series("INFLATION")
  expect_gt(nrow(df_infl), 0L)
  expect_true(all(df_infl$category == "inflation"))

  df_multi <- gbcbd_common_series(c("fiscal", "labor"))
  expect_setequal(unique(df_multi$category), c("fiscal", "labor"))

  expect_error(gbcbd_common_series("nonexistent"), "Unknown category")
})

# --- Parallel dependency guard ----------------------------------------------

test_that("gbcbd_setup_parallel errors cleanly when future plan is sequential", {
  skip_if_not_installed("future")
  skip_if_not_installed("furrr")
  skip_if_not_installed("parallelly")

  old_plan <- future::plan(future::sequential)
  on.exit(future::plan(old_plan), add = TRUE)

  expect_error(gbcbd_setup_parallel(be_quiet = TRUE), "future::plan")
})
