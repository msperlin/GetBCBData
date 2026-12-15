skip_metadata_tests <- function() {
  skip_if_offline()
  skip_on_cran()
}

test_that("gbcbd_get_metadata fetches live metadata and handles unknown IDs", {
  skip_metadata_tests()

  df_meta <- gbcbd_get_metadata(c(432, 433, 99999999),
                                use_memoise = FALSE,
                                be_quiet = TRUE)

  expect_equal(df_meta$id, c(432L, 433L))
  expect_equal(names(df_meta), c("id", "series_name", "status", "frequency", "last_date"))
  expect_s3_class(df_meta$last_date, "Date")
})

test_that("gbcbd_get_series works live with last_n and data.frame input", {
  skip_metadata_tests()

  df_latest <- gbcbd_get_series(gbcbd_common_series("exchange_rate"),
                                last_n = 3,
                                use_memoise = FALSE,
                                be_quiet = TRUE)

  expect_equal(nrow(df_latest), 6L) # 2 series x 3 obs
  expect_equal(length(unique(df_latest$id_num)), 2L)
})

test_that("gbcbd_search_series works live with status, frequency, and updated_since", {
  skip_metadata_tests()

  df_active <- gbcbd_search_series("selic",
                                   max_results = 5,
                                   status = "active",
                                   frequency = "daily",
                                   be_quiet = TRUE,
                                   use_memoise = FALSE)

  expect_gt(nrow(df_active), 0L)
  expect_lte(nrow(df_active), 5L)
  expect_true(all(df_active$status == "Ativa"))
  expect_true(all(df_active$frequency == "Di\u00e1ria"))

  df_no_text <- gbcbd_search_series(frequency = "annual",
                                    updated_since = "2024-01-01",
                                    max_results = 5,
                                    be_quiet = TRUE,
                                    use_memoise = FALSE)

  expect_gt(nrow(df_no_text), 0L)
  expect_true(all(df_no_text$last_date >= as.Date("2024-01-01")))
})
