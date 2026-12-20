# Offline tests of vsi_kml_from_zip() with download_zip = FALSE. The .zip files are written here byte by byte (stored
# entries without data) and a mock of httr::GET() serves them as a web server does. The reference is utils::unzip().

ZIP_URL <- "https://localhost/orbits.zip"
TAIL_SIZE <- 22 + 65535 # the bytes of the first request

to_bytes <- function(x, size) as.raw((x %/% 256^(seq_len(size) - 1)) %% 256)

# 'pad' is the size of the data of the first entry
write_zip <- function(names, pad = 0, comment = raw(0), extra = raw(0), end = list(), env = parent.frame()) {
  sizes <- c(pad, rep(0, length(names)))[seq_along(names)]
  head_len <- 30 + nchar(names, type = "bytes") + sizes
  offsets <- cumsum(c(0, head_len))[seq_along(names)]
  common <- function(i) c(to_bytes(c(10), 2), raw(2), raw(2), raw(2), to_bytes(33, 2), raw(4), to_bytes(sizes[i], 4), to_bytes(sizes[i], 4), to_bytes(nchar(names[i], type = "bytes"), 2))
  local_part <- lapply(seq_along(names), function(i) c(as.raw(c(0x50, 0x4b, 3, 4)), common(i), raw(2), charToRaw(names[i]), raw(sizes[i])))
  central <- lapply(seq_along(names), function(i) {
    c(as.raw(c(0x50, 0x4b, 1, 2)), to_bytes(10, 2), common(i), to_bytes(length(extra), 2), raw(2 + 2 + 2 + 4), to_bytes(offsets[i], 4), charToRaw(names[i]), extra)
  })
  local_part <- as.raw(unlist(local_part))
  central <- as.raw(unlist(central))
  val <- utils::modifyList(list(n = length(names), size = length(central), first = length(local_part)), end)
  bytes <- c(local_part, central, as.raw(c(0x50, 0x4b, 5, 6)), raw(4), to_bytes(val$n, 2), to_bytes(val$n, 2), to_bytes(val$size, 4), to_bytes(val$first, 4), to_bytes(length(comment), 2), comment)
  pth <- withr::local_tempfile(fileext = ".zip", .local_envir = env)
  writeBin(bytes, pth)
  attr(pth, "dir_size") <- length(central)
  pth
}

# a web server for one file; returns an environment with the 'Range' header and the number of sent bytes of each request
serve_zip <- function(pth, ranges = TRUE, status = NULL, content_range = TRUE, cut = 0, env = parent.frame()) {
  bytes <- readBin(pth, "raw", n = file.size(pth))
  LEN <- length(bytes)
  log <- new.env()
  log$range <- character(0)
  log$sent <- numeric(0)
  testthat::local_mocked_bindings(
    GET = function(url, ...) {
      args <- list(...)
      range <- unlist(lapply(args, function(x) unname(x$headers["Range"])))
      range <- sub("^bytes=", "", range[!is.na(range)])
      limit <- unlist(lapply(args, function(x) x$options$maxfilesize))
      log$range <- c(log$range, range)
      idx <- as.numeric(strsplit(range, "-")[[1]])
      idx <- if (is.na(idx[1])) c(max(0, LEN - idx[2]), LEN - 1) else c(idx[1], min(idx[2], LEN - 1))
      body <- if (ranges) bytes[(idx[1] + 1):(idx[2] + 1 - cut * (length(log$range) > 1))] else bytes
      if (length(limit) && length(body) > limit) stop("Maximum file size exceeded") # as libcurl
      log$sent <- c(log$sent, length(body))
      headers <- if (ranges && content_range) list(`content-range` = sprintf("bytes %.0f-%.0f/%.0f", idx[1], idx[2], LEN)) else list()
      structure(list(url = url, status_code = if (is.null(status)) if (ranges) 206L else 200L else status, headers = structure(headers, class = c("insensitive", "list")), content = body), class = "response")
    },
    .package = "httr", .env = env
  )
  log
}

kml_names <- function(n, dir = "") sprintf("%sIS2_RGT_%04d_cycle6_28-Dec-2019.kml", dir, seq_len(n))

vsi_paths <- function(names) paste0("/vsizip/vsicurl/", ZIP_URL, "/", names)

list_zip <- function(...) {
  pth <- write_zip(...)
  serve_zip(pth)
  list(result = list_remote_zip(ZIP_URL), reference = utils::unzip(pth, list = TRUE)$Name)
}


testthat::test_that("all files of a time specific orbits .zip file are returned without downloading it", {
  for (n in c(1221, 1387)) {
    files <- kml_names(n, dir = "IS2_RGTs/")
    pth <- write_zip(c("IS2_RGTs/", files), pad = 1e6)
    server <- serve_zip(pth)

    testthat::expect_no_warning(res <- vsi_kml_from_zip(ZIP_URL, download_zip = FALSE))
    testthat::expect_s3_class(res, "data.table")
    testthat::expect_identical(res$file, vsi_paths(files))
    testthat::expect_identical(res$file, vsi_paths(grep("kml$", utils::unzip(pth, list = TRUE)$Name, value = TRUE)))
    testthat::expect_lt(sum(server$sent), 0.25 * file.size(pth))
  }
})


testthat::test_that("the hidden MACOSX files are removed and the nominal orbits are returned", {
  files <- kml_names(1387, dir = "IS2_RGTs/")
  serve_zip(write_zip(c("IS2_RGTs/", files, "__MACOSX/", paste0("__MACOSX/IS2_RGTs/._", basename(files)), "__MACOSX/._IS2_RGTs")))
  testthat::expect_identical(vsi_kml_from_zip(ZIP_URL)$file, vsi_paths(files))

  for (n in c(7, 56)) {
    files <- sprintf("Arctic_repeat%d_GT7.kmz", seq_len(n))
    serve_zip(write_zip(files))
    testthat::expect_identical(vsi_kml_from_zip(ZIP_URL)$file, vsi_paths(files))
  }
})


testthat::test_that("both values of 'download_zip' give the same files", {
  pth <- write_zip(c("IS2_RGTs/", kml_names(1387, dir = "IS2_RGTs/")))
  serve_zip(pth)
  testthat::local_mocked_bindings(download_file = function(url, destfile, ...) invisible(file.copy(pth, destfile)))
  testthat::expect_identical(vsi_kml_from_zip(ZIP_URL, download_zip = FALSE)$file, as.character(vsi_kml_from_zip(ZIP_URL, download_zip = TRUE)$file))
})


testthat::test_that("a file count other than the expected one is still an error", {
  for (n in c(1220, 1222, 1386, 1388)) {
    serve_zip(write_zip(kml_names(n)))
    testthat::expect_error(vsi_kml_from_zip(ZIP_URL), "1387 ground track")
  }
})


testthat::test_that("the list is equal to utils::unzip() for 1, 99, 100, 101 and more files", {
  for (n in c(1, 2, 99, 100, 101, 1000, 3000)) {
    out <- list_zip(kml_names(n), extra = as.raw(1:24))
    testthat::expect_length(out$result, n)
    testthat::expect_identical(out$result, out$reference)
  }
})


testthat::test_that("the list is complete for each position of the central directory relative to the first request", {
  files <- kml_names(50)
  dir_size <- attr(write_zip(files), "dir_size")

  for (shift in c(-100, -1, 0, 1, 100)) { # > 0: the directory starts before the first byte of the first request
    pth <- write_zip(files, pad = 1e5, comment = rep(as.raw(0x50), TAIL_SIZE - 22 - dir_size + shift))
    server <- serve_zip(pth)
    testthat::expect_identical(list_remote_zip(ZIP_URL), files)
    testthat::expect_identical(utils::unzip(pth, list = TRUE)$Name, files)
    testthat::expect_length(server$range, if (shift > 0) 2 else 1)
  }
})


testthat::test_that("the list is complete for .zip files smaller than, equal to and bigger than the first request", {
  files <- kml_names(3)
  base_size <- file.size(write_zip(files))
  for (size in c(base_size, TAIL_SIZE - 1, TAIL_SIZE, TAIL_SIZE + 1)) {
    pth <- write_zip(files, pad = size - base_size)
    testthat::expect_equal(file.size(pth), size)
    serve_zip(pth)
    testthat::expect_identical(list_remote_zip(ZIP_URL), files)
  }
})


testthat::test_that("the comment of the .zip file can be empty, of maximum length or include a signature", {
  files <- kml_names(5)
  signature <- as.raw(c(0x50, 0x4b, 5, 6))
  for (comment in list(raw(0), as.raw(1), rep(as.raw(0x41), 65535), c(signature, rep(as.raw(0x41), 40)), signature)) {
    serve_zip(write_zip(files, pad = 1e5, comment = comment)) # no reference: utils::unzip() can not open a file with a signature in the comment
    testthat::expect_identical(list_remote_zip(ZIP_URL), files)
  }
})


testthat::test_that("the list is equal to utils::unzip() for random names, sizes and comments", {
  withr::local_seed(1)
  for (i in 1:30) {
    files <- unique(replicate(sample(1:300, 1), paste0(paste(sample(c(letters, LETTERS, 0:9, "_", "-", " ", "/"), sample(1:60, 1), replace = TRUE), collapse = ""), ".kml")))
    out <- list_zip(files, pad = sample(0:2e5, 1), comment = as.raw(sample(0:255, sample(0:2000, 1), replace = TRUE)), extra = as.raw(sample(0:255, sample(0:40, 1))))
    testthat::expect_identical(out$result, files)
    testthat::expect_identical(out$result, out$reference)
  }
})


testthat::test_that("a server without range requests: a small file is used, a big one is an error that names 'download_zip'", {
  files <- sprintf("Arctic_repeat1_GT%d.kmz", 1:7)
  base_size <- file.size(write_zip(files))
  for (size in c(base_size, TAIL_SIZE)) {
    serve_zip(write_zip(files, pad = size - base_size), ranges = FALSE)
    testthat::expect_identical(vsi_kml_from_zip(ZIP_URL)$file, vsi_paths(files))
  }

  server <- serve_zip(write_zip(files, pad = TAIL_SIZE + 1 - base_size), ranges = FALSE)
  testthat::expect_error(vsi_kml_from_zip(ZIP_URL), "does not support HTTP range requests.*'download_zip' to TRUE")
  testthat::expect_length(server$sent, 0)
})


testthat::test_that("an unusable answer or archive is an error that names the reason and 'download_zip'", {
  expect_reason <- function(reason) testthat::expect_error(vsi_kml_from_zip(ZIP_URL), paste0(reason, ".*'download_zip' to TRUE"))
  files <- kml_names(1387)
  pth <- write_zip(files)

  for (status in c(403L, 404L, 416L, 503L)) {
    serve_zip(pth, status = status)
    expect_reason(paste("HTTP status", status))
  }
  serve_zip(pth, content_range = FALSE)
  expect_reason("position of the requested bytes")
  serve_zip(pth, cut = 1) # the second answer is one byte too short
  expect_reason("not complete")

  serve_zip(write_zip(files, end = list(n = 1388)))
  expect_reason("not complete")
  serve_zip(write_zip(files, end = list(n = 65535)))
  expect_reason("ZIP64")
  serve_zip(write_zip(files, end = list(first = 2^32 - 1)))
  expect_reason("ZIP64")
  serve_zip(write_zip(files, end = list(size = 2^32 - 1)))
  expect_reason("ZIP64")
  serve_zip(write_zip(character(0)))
  expect_reason("does not include any files")

  no_zip <- withr::local_tempfile()
  for (n in c(1, 21, 22, 1000)) {
    writeBin(rep(as.raw(0x50), n), no_zip)
    serve_zip(no_zip)
    expect_reason("not a valid .zip file")
  }

  testthat::local_mocked_bindings(GET = function(...) stop("Could not resolve host"), .package = "httr")
  expect_reason("Could not resolve host")
})
