# Offline tests of time_specific_orbits() and vsi_time_specific_orbits_wkt(). The .kml files are written here with the
# structure of the NASA files (a track line without description, then one folder with one point per minute). The names,
# dates and times of the tracks 1264 (cycle 9) and 300 (cycle 1) are those of the NASA files.

descr_orbit <- function(rgt, date, time = NULL, doy = NULL, cycle = NULL, sep = "\n") {
  paste(c(paste("RGT", rgt), paste(c(date, time), collapse = " "), if (!is.null(doy)) paste("DOY", doy), if (!is.null(cycle)) paste("Cycle", cycle)), collapse = sep)
}

write_orbit_kml <- function(dir, file, rgt, descr) {
  n <- length(descr)
  folders <- sprintf(
    "<Folder><Placemark><name>RGT %d</name><visibility>1</visibility><description>%s</description><Point><coordinates>%f,%f,1</coordinates></Point></Placemark><name>RGT %d point %d</name></Folder>",
    rgt, descr, -10 - seq_len(n), 20 + seq_len(n), rgt, seq_len(n)
  )
  pth <- file.path(dir, file)
  writeLines(c(
    "<?xml version=\"1.0\" encoding=\"utf-8\"?>", "<kml xmlns=\"http://www.opengis.net/kml/2.2\"><Document>", sprintf("<name>%s</name>", file),
    sprintf("<Placemark><name>RGT %d</name><description/><LineString><coordinates>-10,20,0 -40,50,0</coordinates></LineString></Placemark>", rgt),
    folders, "</Document></kml>"
  ), pth)
  pth
}

orbit_dir <- function(env = parent.frame()) {
  withr::local_tempdir(.local_envir = env)
}

mock_rgts <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    available_RGTs = function(...) {
      cycles <- c("RGT_cycle_1", "RGT_cycle_9", "RGT_cycle_10")
      list(
        orbit_files = stats::setNames(as.list(paste0("https://localhost/", cycles, ".zip")), cycles),
        orbit_dates = stats::setNames(list(
          seq(as.Date("2018-10-13"), as.Date("2018-12-28"), by = "1 day"),
          seq(as.Date("2020-09-24"), as.Date("2020-12-23"), by = "1 day"),
          seq(as.Date("2020-12-24"), as.Date("2021-03-24"), by = "1 day")
        ), cycles),
        names_cycles = cycles
      )
    },
    .env = env
  )
}

# each cycle has its own folder of .kml files: dirs is a named list
run_vsi <- function(dirs, ...) {
  testthat::local_mocked_bindings(vsi_kml_from_zip = function(icesat_rgt_url, ...) {
    cycle <- sub("\\.zip$", "", basename(icesat_rgt_url))
    data.table::data.table(file = if (is.null(dirs[[cycle]])) character(0) else list.files(dirs[[cycle]], full.names = TRUE))
  })
  vsi_time_specific_orbits_wkt(...)
}

run_tso <- function(dir, ...) {
  testthat::skip_if(Sys.which(Sys.getenv("R_ZIPCMD", "zip")) == "", "no zip program")
  zip_file <- withr::local_tempfile(fileext = ".zip")
  withr::with_dir(dir, utils::zip(zip_file, list.files("."), flags = "-q"))
  testthat::local_mocked_bindings(download_file = function(url, destfile, ...) invisible(file.copy(zip_file, destfile)))
  time_specific_orbits(...)
}

utc <- function(x) format(as.POSIXct(x), "%Y-%m-%d %H:%M:%S", tz = "UTC")

write_track_1264 <- function(dir, sep = "\n") {
  write_orbit_kml(dir, "IS2_RGT_1264_cycle9_15-Dec-2020.kml", 1264, c(
    descr_orbit(1264, "15-Dec-2020", "23:59:00", 350, 9, sep),
    descr_orbit(1264, "16-Dec-2020", NULL, 351, 9, sep),
    descr_orbit(1264, "16-Dec-2020", "00:01:00", 351, 9, sep)
  ))
}
times_1264 <- c("2020-12-15 23:59:00", "2020-12-16 00:00:00", "2020-12-16 00:01:00")


testthat::test_that("a point at midnight (no time in the description) keeps the time of all rows, for each separator", {
  mock_rgts()
  for (sep in c("\n", "\r\n", " ")) {
    d <- orbit_dir()
    write_track_1264(d, sep)
    r_tso <- run_tso(d, date_from = "2020-12-15", date_to = "2020-12-16")
    r_vsi <- run_vsi(list(RGT_cycle_9 = d), date_from = "2020-12-15", date_to = "2020-12-16", RGTs = 1264)
    for (r in list(r_tso, r_vsi)) {
      testthat::expect_s3_class(r, c("sf", "data.table", "data.frame"), exact = TRUE)
      testthat::expect_identical(utc(r$Date_time), times_1264)
      testthat::expect_identical(r$RGT, rep(1264L, 3))
      testthat::expect_identical(r$day_of_year, c(350L, 351L, 351L))
      testthat::expect_identical(r$cycle, rep(9L, 3))
      testthat::expect_equal(unname(sf::st_coordinates(r)), cbind(-10 - 1:3, 20 + 1:3))
      testthat::expect_false(any(c("description", "Description") %in% colnames(r)))
    }
  }
})


testthat::test_that("'Date_time' is POSIXct in UTC in any time zone of the session and the result can be saved", {
  mock_rgts()
  for (tz in c("UTC", "Europe/Athens", "America/Los_Angeles")) {
    withr::local_timezone(tz)
    d <- orbit_dir()
    write_track_1264(d)
    r_tso <- run_tso(d, date_from = "2020-12-15", date_to = "2020-12-16")
    r_vsi <- run_vsi(list(RGT_cycle_9 = d), date_from = "2020-12-15", date_to = "2020-12-16", RGTs = 1264)
    for (r in list(r_tso, r_vsi)) {
      testthat::expect_s3_class(r$Date_time, "POSIXct")
      testthat::expect_identical(attr(r$Date_time, "tzone"), "UTC")
      testthat::expect_equal(as.numeric(r$Date_time), as.numeric(ISOdatetime(2020, 12, 15, 23, 59, 0, tz = "UTC")) + c(0, 60, 120))
      testthat::expect_identical(as.character(as.Date(r$Date_time)), substr(times_1264, 1, 10))
      gpkg <- withr::local_tempfile(fileext = ".gpkg")
      sf::st_write(r[, c("RGT", "Date_time")], gpkg, quiet = TRUE)
      testthat::expect_equal(nrow(sf::st_read(gpkg, quiet = TRUE)), 3)
    }
  }
})


# one track per day from the 12th to the 17th, each with a point at 00:00:00, 23:59:59 and 00:00:30 of the next day
write_daily_tracks <- function(dir) {
  for (k in 12:17) {
    write_orbit_kml(dir, sprintf("IS2_RGT_%04d_cycle9_%d-Dec-2020.kml", 1200 + k, k), 1200 + k, c(
      descr_orbit(1200 + k, sprintf("%d-Dec-2020", k), NULL, 335 + k, 9),
      descr_orbit(1200 + k, sprintf("%d-Dec-2020", k), "23:59:59", 335 + k, 9),
      descr_orbit(1200 + k, sprintf("%d-Dec-2020", k + 1), "00:00:30", 336 + k, 9)
    ))
  }
}

testthat::test_that("vsi_time_specific_orbits_wkt() returns the rows from 'date_from' to 'date_to', both included", {
  mock_rgts()
  d <- orbit_dir()
  write_daily_tracks(d)
  all_rows <- data.frame(RGT = rep(1212:1217, each = 3), day = as.vector(rbind(12:17, 12:17, 13:18)), time = c("00:00:00", "23:59:59", "00:00:30"))
  for (from in 13:17) {
    for (to in from:17) {
      r <- run_vsi(list(RGT_cycle_9 = d), date_from = sprintf("2020-12-%d", from), date_to = as.Date(sprintf("2020-12-%d", to)), RGTs = 1212:1217)
      ref <- all_rows[all_rows$day >= from & all_rows$day <= to, ]
      testthat::expect_identical(r$RGT, as.integer(ref$RGT))
      testthat::expect_identical(utc(r$Date_time), sprintf("2020-12-%d %s", ref$day, ref$time))
    }
  }
  # no row of the selected tracks in the interval: an empty list, as documented
  testthat::expect_identical(run_vsi(list(RGT_cycle_9 = d), date_from = "2020-10-01", date_to = "2020-10-02", RGTs = 1212:1217), list())
  testthat::expect_error(run_vsi(list(RGT_cycle_9 = d), date_from = "2020-12-15", date_to = "2020-12-14", RGTs = 1212))
})


testthat::test_that("vsi_time_specific_orbits_wkt() reads only the files from the day before 'date_from' to 'date_to'", {
  mock_rgts()
  d <- orbit_dir()
  write_daily_tracks(d)
  files_read <- character(0)
  st_layers_sf <- sf::st_layers
  testthat::local_mocked_bindings(st_layers = function(dsn, ...) {
    files_read <<- c(files_read, basename(dsn))
    st_layers_sf(dsn, ...)
  }, .package = "sf")
  r <- run_vsi(list(RGT_cycle_9 = d), date_from = "2020-12-14", date_to = "2020-12-15", RGTs = 1212:1217)
  testthat::expect_identical(unique(files_read), sprintf("IS2_RGT_%d_cycle9_%d-Dec-2020.kml", 1213:1215, 13:15))
})


testthat::test_that("vsi_time_specific_orbits_wkt() finds the track that started on the last day of the previous cycle", {
  mock_rgts()
  d9 <- orbit_dir()
  write_orbit_kml(d9, "IS2_RGT_1387_cycle9_23-Dec-2020.kml", 1387, c(
    descr_orbit(1387, "23-Dec-2020", "23:59:30", 358, 9), descr_orbit(1387, "24-Dec-2020", "00:00:30", 359, 9)
  ))
  d10 <- orbit_dir()
  write_orbit_kml(d10, "IS2_RGT_0001_cycle10_24-Dec-2020.kml", 1, descr_orbit(1, "24-Dec-2020", "01:18:46", 359, 10))
  r <- run_vsi(list(RGT_cycle_9 = d9, RGT_cycle_10 = d10), date_from = "2020-12-24", date_to = "2020-12-24", RGTs = c(1, 1387))
  testthat::expect_identical(r$RGT, c(1387L, 1L))
  testthat::expect_identical(r$cycle, c(9L, 10L))
  testthat::expect_identical(utc(r$Date_time), c("2020-12-24 00:00:30", "2020-12-24 01:18:46"))
})


testthat::test_that("the files of cycle 1 (no day of year and cycle in the description) are read by both functions", {
  mock_rgts()
  d <- orbit_dir()
  write_orbit_kml(d, "IS2_RGT_0300_18-Oct-2018_18-Oct-2018.kml", 300, c(
    descr_orbit(300, "18-Oct-2018", "06:12:29"), descr_orbit(300, "18-Oct-2018", "06:13:29")
  ))
  # the name of a track that crosses midnight has the start and the end date
  write_orbit_kml(d, "IS2_RGT_0311_18-Oct-2018_19-Oct-2018.kml", 311, c(
    descr_orbit(311, "18-Oct-2018", "23:59:30"), descr_orbit(311, "19-Oct-2018", "00:00:30")
  ))
  r_vsi <- run_vsi(list(RGT_cycle_1 = d), date_from = "2018-10-18", date_to = "2018-10-18", RGTs = c(300, 311))
  testthat::expect_identical(utc(r_vsi$Date_time), paste("2018-10-18", c("06:12:29", "06:13:29", "23:59:30")))
  r_tso <- run_tso(d, RGT_cycle = "RGT_cycle_1")
  testthat::expect_identical(r_tso$RGT, c(300L, 300L, 311L, 311L))
  for (r in list(r_vsi, r_tso)) {
    testthat::expect_identical(r$day_of_year, rep(NA_integer_, nrow(r)))
    testthat::expect_identical(r$cycle, rep(NA_integer_, nrow(r)))
  }
})


testthat::test_that("each file is read once, with the same rows as a separate read of each layer", {
  mock_rgts()
  d <- orbit_dir()
  write_track_1264(d)
  write_orbit_kml(d, "IS2_RGT_1265_cycle9_16-Dec-2020.kml", 1265, sapply(sprintf("00:%02d:17", 1:20), function(x) descr_orbit(1265, "16-Dec-2020", x, 351, 9)))
  files <- list.files(d, full.names = TRUE)
  by_layer <- lapply(files, function(f) lapply(sf::st_layers(f)$name, function(l) sf::st_zm(sf::st_read(f, layer = l, quiet = TRUE))))
  by_layer <- Filter(function(x) all(sf::st_geometry_type(x) == "POINT"), unlist(by_layer, recursive = FALSE)) # without the track lines
  by_layer <- do.call(rbind, lapply(by_layer, sf::st_coordinates))
  testthat::expect_equal(nrow(by_layer), 23)

  n_read <- 0
  st_read_sf <- sf::st_read
  testthat::local_mocked_bindings(st_read = function(...) {
    n_read <<- n_read + 1
    st_read_sf(...)
  }, .package = "sf")
  r_tso <- run_tso(d, date_from = "2020-12-15", date_to = "2020-12-16")
  testthat::expect_equal(n_read, length(files))
  n_read <- 0
  r_vsi <- run_vsi(list(RGT_cycle_9 = d), date_from = "2020-12-15", date_to = "2020-12-16", RGTs = 1264:1265)
  testthat::expect_equal(n_read, length(files))
  testthat::expect_equal(unname(sf::st_coordinates(r_tso)), unname(by_layer))
  testthat::expect_equal(unname(sf::st_coordinates(r_vsi)), unname(by_layer))
})


testthat::test_that("the 'wkt_filter' keeps only the points inside the area", {
  mock_rgts()
  d <- orbit_dir()
  write_track_1264(d) # points (-11, 21), (-12, 22), (-13, 23)
  wkt <- "POLYGON ((-12.5 21.5, -11.5 21.5, -11.5 22.5, -12.5 22.5, -12.5 21.5))"
  r <- run_vsi(list(RGT_cycle_9 = d), date_from = "2020-12-15", date_to = "2020-12-16", RGTs = 1264, wkt_filter = wkt)
  testthat::expect_identical(utc(r$Date_time), "2020-12-16 00:00:00")
  testthat::expect_equal(unname(sf::st_coordinates(r)), cbind(-12, 22))
  # an area without points, crossed or not by the track line
  for (x in c(-11.5, 100)) {
    wkt <- sf::st_as_text(sf::st_buffer(sf::st_point(c(x, 21.5)), 0.1))
    testthat::expect_identical(run_vsi(list(RGT_cycle_9 = d), date_from = "2020-12-15", date_to = "2020-12-16", RGTs = 1264, wkt_filter = wkt), list())
  }
})


testthat::test_that("time_specific_orbits() returns the same result with 1 and 2 threads", {
  testthat::skip_on_cran() # starts new processes
  testthat::skip_on_os("windows") # the workers need the installed package
  mock_rgts()
  d <- orbit_dir()
  write_daily_tracks(d)
  r1 <- run_tso(d, date_from = "2020-12-12", date_to = "2020-12-17", threads = 1)
  r2 <- run_tso(d, date_from = "2020-12-12", date_to = "2020-12-17", threads = 2)
  testthat::expect_equal(nrow(r1), 18)
  testthat::expect_identical(r1, r2)
})


testthat::test_that("a description without a readable track, date or time is an error, not a wrong value", {
  mock_rgts()
  for (descr in c("16-Dec-2020 00:01:00", "RGT 1264", "RGT 1264\n16-Dec-2020 25:61:00", "RGT 1264\n16-Abc-2020 00:01:00")) {
    d <- orbit_dir()
    write_orbit_kml(d, "IS2_RGT_1264_cycle9_15-Dec-2020.kml", 1264, c(descr_orbit(1264, "15-Dec-2020", "23:59:00", 350, 9), descr))
    testthat::expect_error(run_tso(d, date_from = "2020-12-15", date_to = "2020-12-16"), "could not be read")
    testthat::expect_error(run_vsi(list(RGT_cycle_9 = d), date_from = "2020-12-15", date_to = "2020-12-16", RGTs = 1264), "could not be read")
  }
})
