testthat::test_that("get_features maps each bit to its own feature", {
  testthat::expect_null(get_features(NULL))
  testthat::expect_equal(get_features(0L), "none")
  testthat::expect_equal(get_features(1L), "heart rate monitor")
  testthat::expect_equal(get_features(32L), "no raw data")
  testthat::expect_equal(get_features(17L), "heart rate monitor,epoch data")
  testthat::expect_no_warning(get_features(63L))
})

testthat::test_that("get_features handles the full uint32 range", {
  # The parser hands `features` to R as a double holding a uint32. intToBits()
  # coerced it to integer, so anything above .Machine$integer.max became NA and
  # every feature was reported as "none".
  testthat::expect_no_warning(get_features(2147483653))
  testthat::expect_equal(get_features(2147483653),
                         "heart rate monitor,sleep mode")
  testthat::expect_no_warning(get_features(4294967015))
  testthat::expect_equal(get_features(4294967015),
                         paste("heart rate monitor", "data summary",
                               "sleep mode", "no raw data", sep = ","))
  # a value stored as a negative integer still yields its two's complement bits
  testthat::expect_equal(get_features(-1L), get_features(63L))
  # unusable input is reported as such rather than as "none"
  testthat::expect_true(is.na(get_features(NA)))
  testthat::expect_null(get_features(NULL))
})
