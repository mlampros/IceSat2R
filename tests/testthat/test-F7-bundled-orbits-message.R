# If the technical specs website can not be read, the orbits table of the package is used and a message says so. No test
# needs the internet: 'latest_orbits()' is mocked, or the address has no server.

BUNDLED <- data.table::fread(system.file("data_files", "technical_specs_urls.csv", package = "IceSat2R"))
LAST_DATE <- as.character(max(as.Date(BUNDLED$Date_to), na.rm = TRUE))

mock_website <- function(fun, env = parent.frame()) {
  testthat::local_mocked_bindings(latest_orbits = fun, .package = "IceSat2R", .env = env)
}

# the result and the messages of an expression
with_messages <- function(expr) {
  value <- NULL
  messages <- testthat::capture_messages(value <- expr)
  list(value = value, messages = messages)
}

testthat::test_that("the functions give one message with the reason and the last date of the bundled table", {
  mock_website(function(...) stop("HTTP error 503"))

  calls <- list(
    function() available_nominal_orbits(),
    function() available_nominal_orbits(orbit_area = "arctic"),
    function() available_RGTs(),
    function() available_RGTs(only_cycle_names = TRUE),
    function() revisit_time_RGTs(),
    function() revisit_time_RGTs(RGT_cycle = "RGT_cycle_1")
  )
  for (f in calls) {
    messages <- with_messages(f())$messages
    testthat::expect_length(messages, 1)
    testthat::expect_match(messages, "https://icesat-2.gsfc.nasa.gov/science/specs", fixed = TRUE)
    testthat::expect_match(messages, "HTTP error 503", fixed = TRUE)
    testthat::expect_match(messages, LAST_DATE, fixed = TRUE)
  }
})

testthat::test_that("verbose = TRUE gives the same single message", {
  mock_website(function(...) stop("HTTP error 503"))

  for (f in list(available_nominal_orbits, available_RGTs)) {
    quiet <- with_messages(f(verbose = FALSE))
    utils::capture.output(verbose <- with_messages(f(verbose = TRUE)))
    testthat::expect_length(verbose$messages, 1)
    testthat::expect_identical(verbose, quiet)
  }
})

testthat::test_that("an address without a server gives the message and the orbits of the bundled table", {
  url <- "http://127.0.0.1:1/none"
  withr::local_envvar(no_proxy = "127.0.0.1")

  nominal <- with_messages(available_nominal_orbits(technical_specs_url = url))
  rgts <- with_messages(available_RGTs(technical_specs_url = url))

  for (messages in list(nominal$messages, rgts$messages)) {
    testthat::expect_length(messages, 1)
    testthat::expect_match(messages, url, fixed = TRUE)
    testthat::expect_match(messages, LAST_DATE, fixed = TRUE)
  }
  testthat::expect_identical(unlist(nominal$value, use.names = FALSE), BUNDLED$Url[BUNDLED$Type == "Nominal"])
  testthat::expect_setequal(unlist(rgts$value$orbit_files), BUNDLED$Url[BUNDLED$Type == "Time_Specific"])
  testthat::expect_identical(as.character(max(do.call(c, unname(rgts$value$orbit_dates)))), LAST_DATE)
})

testthat::test_that("the text of the error is shown as it is", {
  reason <- "can't parse {x} '100%' \\n"
  mock_website(function(...) stop(reason))

  testthat::expect_match(with_messages(available_RGTs())$messages, reason, fixed = TRUE)
})

testthat::test_that("there is no message if the website can be read, and its orbits are returned", {
  website <- data.table::copy(BUNDLED)
  website$Url <- sub("page_files", "new_files", website$Url)
  mock_website(function(...) website)

  nominal <- with_messages(available_nominal_orbits())
  rgts <- with_messages(available_RGTs())
  revisit <- with_messages(revisit_time_RGTs())

  testthat::expect_length(c(nominal$messages, rgts$messages, revisit$messages), 0)
  testthat::expect_true(all(grepl("new_files", c(unlist(nominal$value), unlist(rgts$value$orbit_files), unlist(revisit$value$orbit_files)))))
})
