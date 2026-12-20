# get_URL_data(): one request per query, a failed request gives NULL with a message.
# A small web server of base R runs in a second R process and writes the path of each request to a log file.

SERVER_CODE <- '
args <- commandArgs(trailingOnly = TRUE)
www <- args[1]
for (port in sample(20000:40000, 50)) {
  srv <- tryCatch(serverSocket(port), error = function(e) NULL, warning = function(w) NULL)
  if (!is.null(srv)) break
}
writeLines(as.character(port), file.path(www, "port.tmp"))
file.rename(file.path(www, "port.tmp"), file.path(www, "port"))
n <- list()
repeat {
  con <- socketAccept(srv, blocking = TRUE, open = "r+b", timeout = 120)
  try({
    request <- strsplit(readLines(con, 1), " ")[[1]][2]
    while (nzchar(readLines(con, 1))) {}
    cat(request, "\n", sep = "", file = file.path(www, "log"), append = TRUE)
    n[[request]] <- c(n[[request]], 1)
    path <- sub("[?].*", "", basename(request))
    value <- function(key) if (grepl(key, request)) as.integer(sub(paste0(".*", key, "=([0-9]+).*"), "\\\\1", request)) else NA
    status <- value("status")
    if (is.na(status)) status <- 200L
    if (!is.na(value("ok"))  && length(n[[request]]) > value("ok")) status <- 503L
    body <- if (status == 200L) readBin(file.path(www, path), "raw", 1e7) else charToRaw("busy")
    type <- if (path == "json") "application/json" else "application/octet-stream"
    writeBin(charToRaw(sprintf("HTTP/1.1 %d X\\r\\nContent-Type: %s\\r\\nContent-Length: %d\\r\\nConnection: close\\r\\n\\r\\n", status, type, length(body))), con)
    if (!is.na(value("cut"))) body <- body[seq_len(length(body) - value("cut"))]
    writeBin(body, con)
    flush(con)
  }, silent = TRUE)
  close(con)
  if (path == "stop") break
}
'

CSV_LINES <- c("segment_id_beg, longitude, beam", "1989300,144.05386352539062,gt1l", "1989305,144.0530548095703,gt1l")

# starts the server with the files 'csv', 'json', 'zip', 'null', 'header', 'page' and 'empty'
start_server <- function(env = parent.frame()) {
  testthat::skip_on_cran()
  www <- withr::local_tempdir(.local_envir = env)
  writeLines(CSV_LINES, file.path(www, "csv"))
  writeLines('{"output": [{"track": 1251}, {"track": 1252}]}', file.path(www, "json"))
  cat("null", file = file.path(www, "null")) # the csv response of OpenAltimetry if there is no data (no line end)
  writeLines(CSV_LINES[1], file.path(www, "header"))
  writeLines("<html>maintenance</html>", file.path(www, "page"))
  file.create(file.path(www, "empty"), file.path(www, "stop"), file.path(www, "log"))
  writeBin(zip_bytes("data.csv", charToRaw(paste0(CSV_LINES, "\n", collapse = ""))), file.path(www, "zip"))

  script <- file.path(www, "server.R")
  writeLines(SERVER_CODE, script)
  withr::local_envvar(no_proxy = "127.0.0.1", .local_envir = env)
  system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script), shQuote(www)), wait = FALSE, stdout = FALSE, stderr = FALSE)
  for (i in 1:200) if (file.exists(file.path(www, "port"))) break else Sys.sleep(0.05)
  testthat::skip_if_not(file.exists(file.path(www, "port")), "the local web server did not start")

  url <- paste0("http://127.0.0.1:", readLines(file.path(www, "port")), "/")
  withr::defer(try(httr::GET(paste0(url, "stop")), silent = TRUE), envir = env)
  list(url = url, file = function(x) file.path(www, x), requests = function() readLines(file.path(www, "log")))
}

# a .zip file with one stored entry
zip_bytes <- function(name, data) {
  le <- function(x, size) as.raw((x %/% 256^(seq_len(size) - 1)) %% 256)
  crc <- rev(as.raw(strtoi(substring(crc32(data), c(1, 3, 5, 7), c(2, 4, 6, 8)), 16L)))
  common <- c(le(10, 2), raw(6), le(33, 2), crc, le(length(data), 4), le(length(data), 4), le(nchar(name), 2))
  local_part <- c(as.raw(c(0x50, 0x4b, 3, 4)), common, raw(2), charToRaw(name), data)
  central <- c(as.raw(c(0x50, 0x4b, 1, 2)), le(10, 2), common, raw(16), charToRaw(name))
  c(local_part, central, as.raw(c(0x50, 0x4b, 5, 6)), raw(4), le(1, 2), le(1, 2), le(length(central), 4), le(length(local_part), 4), raw(2))
}

crc32 <- function(data) {
  crc <- rep(TRUE, 32)
  poly <- as.logical(intToBits(0x6DB88320L))
  poly[32] <- TRUE # 0xEDB88320
  for (byte in as.integer(data)) {
    crc <- xor(crc, c(as.logical(intToBits(byte))[1:8], rep(FALSE, 24)))
    for (k in 1:8) {
      low <- crc[1]
      crc <- c(crc[-1], FALSE)
      if (low) crc <- xor(crc, poly)
    }
  }
  crc <- !crc
  hex <- vapply(8:1, function(i) sum(crc[(4 * i - 3):(4 * i)] * c(1, 2, 4, 8)), numeric(1))
  paste(sprintf("%x", as.integer(hex)), collapse = "")
}

query <- function(url, outputFormat, ...) {
  msgs <- character(0)
  out <- withCallingHandlers(suppressWarnings(get_URL_data(URL = url, outputFormat = outputFormat, ...)), message = function(m) {
    msgs <<- c(msgs, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  list(out = out, messages = msgs)
}

zip_methods <- function() c("libcurl", if (nzchar(Sys.which("curl"))) "curl")


testthat::test_that("csv and json send one request and return the data", {
  server <- start_server()

  res <- query(paste0(server$url, "csv"), "csv")$out
  testthat::expect_s3_class(res, "data.table")
  testthat::expect_equal(as.data.frame(res), utils::read.csv(server$file("csv"), strip.white = TRUE))
  testthat::expect_identical(server$requests(), "/csv")

  res <- query(paste0(server$url, "json"), "json")$out
  testthat::expect_identical(res, list(output = list(list(track = 1251L), list(track = 1252L))))
  testthat::expect_identical(server$requests(), c("/csv", "/json"))
})


testthat::test_that("a csv response without rows or without a line end is the same as fread() of the file", {
  server <- start_server()
  for (x in c("null", "header", "empty")) {
    res <- query(paste0(server$url, x), "csv")$out
    testthat::expect_identical(res, suppressWarnings(data.table::fread(file = server$file(x), header = TRUE)), info = x)
    testthat::expect_identical(nrow(res), 0L, info = x)
  }
})


testthat::test_that("zip sends one request, with the 'download_method', and saves the complete file", {
  server <- start_server()
  for (method in zip_methods()) {
    before <- length(server$requests())
    pth <- withr::local_tempfile(fileext = ".zip")
    res <- query(paste0(server$url, "zip"), "zip", file_path_zip = pth, download_method = method)
    testthat::expect_identical(res$out, pth, info = method)
    testthat::expect_identical(unname(tools::md5sum(pth)), unname(tools::md5sum(server$file("zip"))), info = method)
    testthat::expect_length(server$requests(), before + 1)
  }
})


testthat::test_that("zip without 'file_path_zip' sends one request and returns the data", {
  testthat::skip_if(Sys.which("unzip") == "", "the 'unzip' program is not available")
  server <- start_server()
  withr::local_dir(withr::local_tempdir())
  res <- query(paste0(server$url, "zip"), "zip", download_method = "libcurl")$out
  testthat::expect_equal(as.data.frame(res), utils::read.csv(server$file("csv"), strip.white = TRUE))
  testthat::expect_identical(server$requests(), "/zip")
})


testthat::test_that("the result does not depend on a second request", {
  server <- start_server()
  testthat::expect_identical(nrow(query(paste0(server$url, "csv?ok=1"), "csv")$out), 2L)

  pth <- withr::local_tempfile(fileext = ".zip")
  query(paste0(server$url, "zip?ok=1"), "zip", file_path_zip = pth, download_method = zip_methods()[length(zip_methods())])
  testthat::expect_identical(unname(tools::md5sum(pth)), unname(tools::md5sum(server$file("zip"))))
})


testthat::test_that("a failed request gives NULL and a message for all output formats", {
  server <- start_server()
  closed <- "http://127.0.0.1:1/zip" # no server

  for (format in c("csv", "json")) {
    for (status in c(400, 404, 503)) {
      res <- query(paste0(server$url, format, "?status=", status), format)
      testthat::expect_null(res$out)
      testthat::expect_match(res$messages, paste("HTTP", status), fixed = TRUE)
    }
    for (url in c(closed, paste0(server$url, format, "?cut=1"))) { # no server, an incomplete response
      res <- query(url, format)
      testthat::expect_null(res$out)
      testthat::expect_match(res$messages, "request failed", fixed = TRUE)
    }
  }

  # a HTTP error, a page with the status 200, an empty and an incomplete response, no server
  urls <- c(paste0(server$url, c("zip?status=404", "zip?status=503", "page", "empty", "zip?cut=1", "zip?cut=100")), closed)
  for (method in zip_methods()) {
    for (url in urls) {
      folder <- withr::local_tempdir()
      pth <- file.path(folder, "out.zip")
      res <- query(url, "zip", file_path_zip = pth, download_method = method)
      testthat::expect_null(res$out, info = paste(method, url))
      testthat::expect_match(res$messages, "request failed", fixed = TRUE, info = paste(method, url))
      testthat::expect_length(list.files(folder, all.files = TRUE, no.. = TRUE), 0)

      res <- query(url, "zip", download_method = method) # no 'file_path_zip'
      testthat::expect_null(res$out, info = paste(method, url))
    }
  }
})


testthat::test_that("a failed request keeps an existing .zip file, a successful one replaces it", {
  server <- start_server()
  for (method in zip_methods()) {
    pth <- withr::local_tempfile(fileext = ".zip")
    writeLines("earlier download", pth)
    query(paste0(server$url, "zip?status=503"), "zip", file_path_zip = pth, download_method = method)
    testthat::expect_identical(readLines(pth), "earlier download", info = method)

    query(paste0(server$url, "zip"), "zip", file_path_zip = pth, download_method = method)
    testthat::expect_identical(unname(tools::md5sum(pth)), unname(tools::md5sum(server$file("zip"))), info = method)
  }
})


testthat::test_that("invalid parameters are an error before any request", {
  server <- start_server()
  testthat::expect_error(get_URL_data(paste0(server$url, "zip"), outputFormat = "zip", file_path_zip = "out.csv"), "must be '.zip'", fixed = TRUE)
  testthat::expect_error(get_URL_data(paste0(server$url, "csv"), outputFormat = "INVALID"), "Available output formats", fixed = TRUE)
  testthat::expect_identical(server$requests(), character(0))
})


# The method 'wininet' exists only on Windows: the 'libcurl' method with the deprecation warning of R >= 4.2.0 replaces it
ORIGINAL_DOWNLOAD_FILE <- download_file
mock_wininet <- function(text = "the 'wininet' method is deprecated for http:// and https:// URLs", env = parent.frame()) {
  testthat::local_mocked_bindings(download_file = function(url, destfile, download_method, verbose = FALSE) {
    stopifnot(download_method == "wininet")
    warning(text, call. = FALSE)
    ORIGINAL_DOWNLOAD_FILE(url = url, destfile = destfile, download_method = "libcurl", verbose = verbose)
  }, .package = "IceSat2R", .env = env)
}


testthat::test_that("the deprecation warning of the method 'wininet' is passed on and is not a failure", {
  server <- start_server()
  for (text in c("the 'wininet' method is deprecated for http:// and https:// URLs", "Die 'wininet' Methode ist veraltet")) {
    mock_wininet(text)
    pth <- withr::local_tempfile(fileext = ".zip")
    testthat::expect_warning(res <- get_URL_data(paste0(server$url, "zip"), "zip", file_path_zip = pth, download_method = "wininet"), text, fixed = TRUE)
    testthat::expect_identical(res, pth)
    testthat::expect_identical(unname(tools::md5sum(pth)), unname(tools::md5sum(server$file("zip"))))
  }
  testthat::expect_identical(server$requests(), c("/zip", "/zip"))

  testthat::skip_if(Sys.which("unzip") == "", "the 'unzip' program is not available")
  res <- query(paste0(server$url, "zip"), "zip", download_method = "wininet")$out
  testthat::expect_equal(as.data.frame(res), utils::read.csv(server$file("csv"), strip.white = TRUE))
})


testthat::test_that("a failed request with the method 'wininet' gives NULL and the reason of the failure", {
  server <- start_server()
  mock_wininet()
  # 'unzip' can list the files of an archive without its last byte, only the warning of the download shows that it is incomplete
  reasons <- c("zip?status=404" = "404", "zip?cut=1" = "request failed", "page" = "not a .zip archive", "empty" = "request failed")
  for (x in names(reasons)) {
    pth <- withr::local_tempfile(fileext = ".zip")
    writeLines("earlier download", pth)
    res <- query(paste0(server$url, x), "zip", file_path_zip = pth, download_method = "wininet")
    testthat::expect_null(res$out, info = x)
    testthat::expect_match(res$messages, reasons[[x]], fixed = TRUE, info = x)
    testthat::expect_no_match(res$messages, "wininet", fixed = TRUE, info = x)
    testthat::expect_identical(readLines(pth), "earlier download", info = x)
  }
})
