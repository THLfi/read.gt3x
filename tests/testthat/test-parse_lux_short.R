testthat::test_that("parseLuxBin zero-fills past the end of lux.bin", {
  # lux.bin holding 5 readings, but the sample count from info.txt asks for 12.
  # The per-reading read() used to leave its target untouched on failure, so
  # the last reading was repeated to the end of the vector.
  path <- tempfile(fileext = ".bin")
  on.exit(unlink(path), add = TRUE)
  writeBin(as.integer(c(100, 200, 300, 400, 500)), path, size = 2L)

  res <- read.gt3x:::parseLuxBin(path, max_samples = 12L,
                                 scale_factor = 1.25, max_value = 2500,
                                 verbose = FALSE)

  testthat::expect_length(res, 12L)
  testthat::expect_equal(res[1:5], c(125, 250, 375, 500, 625))
  testthat::expect_true(all(res[6:12] == 0))
})

testthat::test_that("parseLuxBin returns zeroes for an empty lux.bin", {
  # `lux` was uninitialized, so an empty file read an indeterminate value and
  # returned max_value for every entry rather than nothing.
  path <- tempfile(fileext = ".bin")
  on.exit(unlink(path), add = TRUE)
  file.create(path)

  res <- read.gt3x:::parseLuxBin(path, max_samples = 6L,
                                 scale_factor = 1.25, max_value = 2500,
                                 verbose = FALSE)

  testthat::expect_length(res, 6L)
  testthat::expect_true(all(res == 0))
})

testthat::test_that("parseLuxBin is unchanged when lux.bin is long enough", {
  path <- tempfile(fileext = ".bin")
  on.exit(unlink(path), add = TRUE)
  writeBin(as.integer(c(10, 19, 20, 100, 65535, 3000)), path, size = 2L)

  res <- read.gt3x:::parseLuxBin(path, max_samples = 6L,
                                 scale_factor = 1.25, max_value = 2500,
                                 verbose = FALSE)

  # below 20 and the 65535 sentinel read as 0; the rest scale and clamp
  testthat::expect_equal(res, c(0, 0, 25, 125, 0, 2500))
})
