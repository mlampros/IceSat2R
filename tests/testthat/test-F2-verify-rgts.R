# verify_RGTs(): one block per input row, one request per date, failed requests as NA with a warning.
# Offline: getTracks() is replaced. The tracks of 2020-12-15 and 2020-12-16 are those that OpenAltimetry returns
# for the bounding box of the help page.

bbox_f2 <- c(xmin = -53.108876, ymin = 60.119614, xmax = -19.203521, ymax = 80.793117)

tracks_f2 <- list(
  "2020-12-15" = c(1251L, 1252L, 1260L),
  "2020-12-16" = c(1267L, 1275L, 1276L),
  "2020-12-17" = integer(0), # a successful request without a track
  "2020-12-18" = 1300L
)

# runs verify_RGTs() and returns the result, the dates of the requests and the warnings
run_verify <- function(rgts, failed = character(0), tracks = tracks_f2, bbx = bbox_f2, ...) {
  requests <- warns <- character(0)
  testthat::local_mocked_bindings(getTracks = function(minx, miny, maxx, maxy, date, ...) {
    requests <<- c(requests, date)
    if (date %in% c(failed, NA)) {
      return(NULL)
    } # as getTracks() does when a request fails
    data.table::data.table(track = tracks[[date]])
  })
  out <- withCallingHandlers(verify_RGTs(nsidc_rgts = rgts, bbx_aoi = bbx, ...), warning = function(w) {
    warns <<- c(warns, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(out = out, requests = requests, warnings = warns)
}

# reference: base R left join of the input rows with the tracks of each date, in input order
reference_f2 <- function(dates, rgt, tracks = tracks_f2) {
  x <- data.frame(row = seq_along(rgt), Date_time = dates, RGT_NSIDC = rgt)
  y <- data.frame(Date_time = rep(names(tracks), lengths(tracks)), RGT_OpenAlt = unlist(tracks, use.names = FALSE))
  y$pos <- seq_len(nrow(y))
  res <- merge(x, y, by = "Date_time", all.x = TRUE)
  res <- res[order(res$row, res$pos), c("Date_time", "RGT_OpenAlt", "RGT_NSIDC")]
  rownames(res) <- NULL
  res
}

rgts_f2 <- function() {
  data.table::data.table(
    RGT = c(1251L, 1252L, 1260L, 1267L, 1275L),
    Date_time = c("2020-12-15", "2020-12-15", "2020-12-15", "2020-12-16", "2020-12-16")
  )
}


testthat::test_that("every input RGT is returned with all OpenAltimetry RGTs of its date", {
  rgts <- rgts_f2()
  res <- run_verify(rgts)$out

  testthat::expect_s3_class(res, "data.table")
  testthat::expect_identical(colnames(res), c("Date_time", "RGT_OpenAlt", "RGT_NSIDC"))
  testthat::expect_identical(unique(res$RGT_NSIDC), rgts$RGT)
  testthat::expect_identical(as.data.frame(res), reference_f2(rgts$Date_time, rgts$RGT))
})


testthat::test_that("the result is equal to a base R join for random input rows (unsorted and repeated dates and RGTs)", {
  set.seed(1)
  for (n in c(1, 2, 5, 50)) {
    rgts <- data.frame(RGT = sample(1250:1300, n, replace = TRUE), Date_time = sample(names(tracks_f2), n, replace = TRUE))
    res <- run_verify(rgts)
    testthat::expect_identical(as.data.frame(res$out), reference_f2(rgts$Date_time, rgts$RGT))
    testthat::expect_length(res$warnings, 0)
  }
})


testthat::test_that("the output has one row per OpenAltimetry RGT, or one NA row, for 0, 1 and several tracks of a date", {
  rgts <- data.frame(RGT = c(1L, 2L, 3L), Date_time = c("2020-12-17", "2020-12-18", "2020-12-15"))
  res <- run_verify(rgts)

  testthat::expect_identical(res$out$RGT_NSIDC, c(1L, 2L, 3L, 3L, 3L))
  testthat::expect_identical(res$out$RGT_OpenAlt, c(NA, 1300L, 1251L, 1252L, 1260L))
  testthat::expect_length(res$warnings, 0) # a date without tracks is not a failure

  no_tracks <- run_verify(rgts[1, ])$out
  testthat::expect_identical(no_tracks$RGT_OpenAlt, NA_integer_)
})


testthat::test_that("a failed request gives NA and a warning, and the other dates are kept", {
  rgts <- rgts_f2()
  reference <- reference_f2(rgts$Date_time, rgts$RGT)

  # the first or the last date fails
  for (bad in unique(rgts$Date_time)) {
    res <- run_verify(rgts, failed = bad)
    testthat::expect_length(res$warnings, 1)
    testthat::expect_match(res$warnings, "1 of 2 dates", fixed = TRUE)
    testthat::expect_match(res$warnings, bad, fixed = TRUE)
    testthat::expect_identical(
      as.data.frame(res$out[res$out$Date_time != bad, ]),
      `rownames<-`(reference[reference$Date_time != bad, ], NULL)
    )
    failed_rows <- res$out[res$out$Date_time == bad, ]
    testthat::expect_identical(failed_rows$RGT_NSIDC, rgts$RGT[rgts$Date_time == bad])
    testthat::expect_true(all(is.na(failed_rows$RGT_OpenAlt)))
  }

  # all dates fail
  res <- run_verify(rgts, failed = unique(rgts$Date_time))
  testthat::expect_match(res$warnings, "2 of 2 dates", fixed = TRUE)
  testthat::expect_identical(res$out$RGT_NSIDC, rgts$RGT)
  testthat::expect_identical(res$out$RGT_OpenAlt, rep(NA_integer_, 5))
})


testthat::test_that("each date is requested once", {
  rgts <- data.frame(RGT = 1:100, Date_time = rep(names(tracks_f2), times = 25))
  testthat::expect_identical(run_verify(rgts)$requests, names(tracks_f2))
})


testthat::test_that("the type of 'Date_time' does not change the result", {
  rgts <- rgts_f2()
  expected <- as.data.frame(run_verify(rgts)$out)
  times <- c("00:00:00", "12:00:00", "23:59:59", "00:00:00", "23:59:59")

  types <- list(
    date = as.Date(rgts$Date_time),
    posixct = as.POSIXct(paste(rgts$Date_time, times), tz = "UTC"),
    factor = factor(rgts$Date_time),
    date_and_time = paste(rgts$Date_time, times),
    mixed_formats = c("2020-12-15", "2020/12/15", "2020-12-15", "2020/12/16", "2020-12-16")
  )

  for (type in names(types)) {
    res <- run_verify(data.frame(RGT = rgts$RGT, Date_time = types[[type]]))
    testthat::expect_identical(as.data.frame(res$out), expected, info = type)
    testthat::expect_identical(res$requests, c("2020-12-15", "2020-12-16"), info = type)
  }
})


testthat::test_that("a missing date gives NA and a warning, a missing column is an error", {
  rgts <- data.frame(RGT = c(1L, 2L), Date_time = c(NA, "2020-12-18"))
  res <- run_verify(rgts)
  testthat::expect_identical(res$out$RGT_NSIDC, c(1L, 2L))
  testthat::expect_identical(res$out$RGT_OpenAlt, c(NA, 1300L))
  testthat::expect_match(res$warnings, "1 of 2 dates", fixed = TRUE)

  testthat::expect_error(run_verify(rgts["RGT"]))
  testthat::expect_error(run_verify(rgts["Date_time"]))
})


testthat::test_that("an sf object (output of the orbit functions) and an sf-bbox are accepted", {
  rgts <- rgts_f2()
  points <- sf::st_as_sf(data.frame(rgts, x = -(1:5), y = 61:65), coords = c("x", "y"), crs = 4326)
  bbx <- sf::st_bbox(bbox_f2, crs = sf::st_crs(4326))
  testthat::expect_identical(run_verify(points, bbx = bbx)$out, run_verify(rgts)$out)
})
