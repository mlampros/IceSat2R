# verify_RGTs(): an input without rows gives a valid data.table without rows, with the same columns and column types
# as for an input with rows. Offline: getTracks() is replaced.

bbox_f2_empty <- c(xmin = -53.108876, ymin = 60.119614, xmax = -19.203521, ymax = 80.793117)

testthat::test_that("an input without rows gives a valid data.table without rows and sends no request", {
  requests <- 0L
  testthat::local_mocked_bindings(getTracks = function(...) {
    requests <<- requests + 1L
    data.table::data.table(track = c(1251L, 1252L, 1260L))
  })

  one_row <- verify_RGTs(nsidc_rgts = data.frame(RGT = 1260L, Date_time = "2020-12-15"), bbx_aoi = bbox_f2_empty)
  testthat::expect_identical(requests, 1L)
  expected <- as.data.frame(one_row)[0, ]

  types <- list(
    character = "2020-12-15",
    factor = factor("2020-12-15"),
    date = as.Date("2020-12-15"),
    posixct = as.POSIXct("2020-12-15", tz = "UTC")
  )

  for (type in names(types)) {
    rgts <- data.frame(RGT = 1260L, Date_time = types[[type]])[0, ]
    testthat::expect_silent(res <- verify_RGTs(nsidc_rgts = rgts, bbx_aoi = bbox_f2_empty))

    testthat::expect_s3_class(res, "data.table")
    testthat::expect_equal(as.data.frame(res), expected, info = type)
    testthat::expect_identical(lapply(res, typeof), lapply(one_row, typeof), info = type)

    # the operations that need a valid data.table
    testthat::expect_identical(nrow(res[res$RGT_NSIDC > 1000, ]), 0L, info = type)
    testthat::expect_identical(nrow(merge(res, one_row, by = "Date_time")), 0L, info = type)
    testthat::expect_identical(nrow(rbind(res, one_row)), nrow(one_row), info = type)
  }
  testthat::expect_identical(requests, 1L)
})
