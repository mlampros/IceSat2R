# local_mocked_bindings(), which the offline tests use, was added in testthat 3.1.7. With an older version, which
# DESCRIPTION must therefore exclude, these tests stop with an error.

testthat::test_that("DESCRIPTION asks for a testthat version that has local_mocked_bindings()", {
  suggests <- utils::packageDescription("IceSat2R", fields = "Suggests")
  # 'R CMD build' can break the line inside an entry: "testthat (>=\n3.1.7)"
  suggests <- trimws(strsplit(gsub("[[:space:]]+", " ", suggests), ",")[[1]])
  entry <- grep("^testthat\\b", suggests, value = TRUE)
  testthat::expect_length(entry, 1)
  testthat::expect_match(entry, ">= *[0-9.]+")
  declared <- package_version(sub(".*>= *([0-9.]+).*", "\\1", entry))
  testthat::expect_true(declared >= "3.1.7")
})
