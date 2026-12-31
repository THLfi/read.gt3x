# Conformance tests against the published ActiGraph GT3X file format:
# https://github.com/actigraph/GT3X-File-Format
#
# These pin read.gt3x() to the format documentation -- in particular to the
# worked examples in LogRecords/Activity.md and LogRecords/Activity2.md -- so a
# future change to the parser cannot silently drift away from the standard.
# Helpers live in helper-gt3x-synthetic.R.

T0 <- 1500000000L

testthat::test_that("ACTIVITY (type 0) matches the spec's worked example", {
  # LogRecords/Activity.md, "Example": the byte stream
  #   00 60 08 EB D0 07 00 9E BF 00 70 08 EB F0
  # from a NEO device (scale factor 341) decodes to three samples whose
  # Y, X, Z values the spec tabulates both as Int16 and after scaling.
  payload <- as.raw(c(0x00, 0x60, 0x08, 0xEB, 0xD0, 0x07, 0x00, 0x9E, 0xBF,
                      0x00, 0x70, 0x08, 0xEB, 0xF0))
  path <- write_gt3x_dir(
    list(gt3x_record(0, T0, payload)),
    sample_rate = 3L, start_unix = T0, scale = 341.0, n_seconds = 1L,
    serial = "CLE2B21130054")

  res <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE,
                                    imputeZeroes = FALSE, verbose = FALSE))

  testthat::expect_equal(nrow(res), 3L)
  # spec table, "Rounding" column, re-ordered from Y,X,Z to X,Y,Z
  testthat::expect_equal(res$X, c(0.023, 0.026, 0.023))
  testthat::expect_equal(res$Y, c(0.018, 0.021, 0.021))
  testthat::expect_equal(res$Z, c(-0.947, -0.941, -0.941))

  # and the unscaled Int16 values from the spec's "Cast to Int16" column
  unscaled <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE, digits = 12L,
                                         imputeZeroes = FALSE, verbose = FALSE))
  testthat::expect_equal(unscaled$X * 341, c(8, 9, 8))
  testthat::expect_equal(unscaled$Y * 341, c(6, 7, 7))
  testthat::expect_equal(unscaled$Z * 341, c(-323, -321, -321))
})

testthat::test_that("ACTIVITY2 (type 26) matches the spec's worked example", {
  # LogRecords/Activity2.md, "Example": the first two samples of the payload
  # are 0x0000/0x0000/0x0000 and 0x0030/0xFFCC/0x0142, i.e. (0, 0, 0) and
  # (48, -52, 322). At a 256 LSB/g scale factor the spec gives 0.188, -0.203
  # and 1.258 for the second sample. (The spec's table misprints the Int16 as
  # 332; 0x0142 is 322, and only 322 reproduces its own 1.258.)
  payload <- pack_activity2(c(0, 0, 0, 48, -52, 322))
  testthat::expect_equal(as.integer(payload),
                         c(0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
                           0x30, 0x00, 0xCC, 0xFF, 0x42, 0x01))

  path <- write_gt3x_dir(
    list(gt3x_record(26, T0, payload)),
    sample_rate = 2L, start_unix = T0, scale = 256.0, n_seconds = 1L)

  res <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE,
                                    imputeZeroes = FALSE, verbose = FALSE))

  testthat::expect_equal(nrow(res), 2L)
  testthat::expect_equal(res$X, c(0.000, 0.188))
  testthat::expect_equal(res$Y, c(0.000, -0.203))
  testthat::expect_equal(res$Z, c(0.000, 1.258))
})

testthat::test_that("rounding is half away from zero, as the spec requires", {
  # The spec's reference implementation rounds with
  # Math.Round(value, 3, MidpointRounding.AwayFromZero). At a 256 LSB/g scale
  # every raw count congruent to 16 (mod 32) lands on an exact .0005 midpoint,
  # and for k = 16 (mod 64) half-to-even -- which is what both base R's round()
  # and numpy.round() do -- rounds the other way. read.gt3x scales first and
  # rounds the scaled integer, which gives the spec's answer.
  k <- c(16, 80, 144, 208, 272, 336)
  path <- write_gt3x_dir(
    list(gt3x_record(26, T0, pack_activity2(k))),
    sample_rate = 2L, start_unix = T0, scale = 256.0, n_seconds = 1L)

  res <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE,
                                    imputeZeroes = FALSE, verbose = FALSE))
  got <- c(res$X[1], res$Y[1], res$Z[1], res$X[2], res$Y[2], res$Z[2])

  away_from_zero <- c(0.063, 0.313, 0.563, 0.813, 1.063, 1.313)
  testthat::expect_equal(got, away_from_zero)

  # guard against anyone "simplifying" the parser into base R's rounding
  testthat::expect_false(isTRUE(all.equal(round(k / 256, 3), away_from_zero)))

  # cross-check the literals above against an independent implementation of
  # the mode the spec names. ncar::Round() is
  #   sign(x) * trunc(abs(x) * 10^n + 0.5) / 10^n
  # which is MidpointRounding.AwayFromZero.
  if (requireNamespace("ncar", quietly = TRUE)) {
    testthat::expect_equal(got, ncar::Round(k / 256, 3))
  }
})

testthat::test_that("negative values also round away from zero", {
  k <- c(-16, -80, -144, -208, -272, -336)
  path <- write_gt3x_dir(
    list(gt3x_record(26, T0, pack_activity2(k))),
    sample_rate = 2L, start_unix = T0, scale = 256.0, n_seconds = 1L)

  res <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE,
                                    imputeZeroes = FALSE, verbose = FALSE))
  got <- c(res$X[1], res$Y[1], res$Z[1], res$X[2], res$Y[2], res$Z[2])

  testthat::expect_equal(got, c(-0.063, -0.313, -0.563, -0.813, -1.063, -1.313))

  if (requireNamespace("ncar", quietly = TRUE)) {
    testthat::expect_equal(got, ncar::Round(k / 256, 3))
    # half-to-even would pull these toward zero
    testthat::expect_false(isTRUE(all.equal(round(k / 256, 3), got)))
  }
})

testthat::test_that("the spec's worked examples survive an independent rounder", {
  # Belt and braces for the two worked examples: rather than trusting the
  # decimal columns transcribed from the documentation, recompute them from
  # the spec's own Int16 column with MidpointRounding.AwayFromZero. ncar::Round
  # is that mode; base R's round() is not.
  testthat::skip_if_not_installed("ncar")

  # LogRecords/Activity.md, NEO device, 341 LSB/g, in the table's Y,X,Z order
  activity_int16 <- c(6, 8, -323, 7, 9, -321, 7, 8, -321)
  testthat::expect_equal(
    ncar::Round(activity_int16 / 341, 3),
    c(0.018, 0.023, -0.947, 0.021, 0.026, -0.941, 0.021, 0.023, -0.941))

  # LogRecords/Activity2.md, 256 LSB/g, X,Y,Z. The table prints the Int16 for
  # 0x42 0x01 as 332, but little-endian 0x0142 is 322, and only 322 gives the
  # 1.258 printed beside it -- see the upstream report in pygt3x-comparison.md.
  activity2_int16 <- c(0, 0, 0, 48, -52, 322)
  testthat::expect_equal(
    ncar::Round(activity2_int16 / 256, 3),
    c(0.000, 0.000, 0.000, 0.188, -0.203, 1.258))
  testthat::expect_false(
    isTRUE(all.equal(ncar::Round(332 / 256, 3), 1.258)))
})

testthat::test_that("stray zero bytes between records are skipped", {
  # README, "Extra bytes with 0's between valid records": a few zero bytes can
  # appear between valid records without the data being corrupt, and should be
  # skipped. read.gt3x scans for the 0x1E separator, so it resynchronises.
  padding <- as.raw(c(0, 0, 0))
  recs <- list(
    gt3x_record(26, T0,      pack_activity2(c(0, 0, 0, 48, -52, 322))), padding,
    gt3x_record(26, T0 + 1L, pack_activity2(c(1, 2, 3, 4, 5, 6))),      padding,
    gt3x_record(26, T0 + 2L, pack_activity2(c(-1, -2, -3, -4, -5, -6))))
  padded <- write_gt3x_dir(recs, sample_rate = 2L, start_unix = T0,
                           scale = 256.0, n_seconds = 3L)
  clean <- write_gt3x_dir(recs[c(1, 3, 5)], sample_rate = 2L, start_unix = T0,
                          scale = 256.0, n_seconds = 3L)

  a <- suppressWarnings(read.gt3x(padded, asDataFrame = TRUE,
                                  imputeZeroes = FALSE, verbose = FALSE))
  b <- suppressWarnings(read.gt3x(clean, asDataFrame = TRUE,
                                  imputeZeroes = FALSE, verbose = FALSE))

  testthat::expect_equal(nrow(a), 6L)
  testthat::expect_equal(a, b)
})

testthat::test_that("an odd sample count leaves the trailing nibble unused", {
  # Activity.md, "Special Conditions" #2: with an odd number of samples the
  # last nibble of the payload is not used. Three samples occupy 13.5 bytes,
  # so the record carries 14 and the final nibble is padding.
  vals <- c(6, 8, -323, 7, 9, -321, 7, 8, -321)   # Y, X, Z per sample
  payload <- pack_activity1(vals)
  testthat::expect_equal(length(payload), 14L)

  path <- write_gt3x_dir(
    list(gt3x_record(0, T0, payload)),
    sample_rate = 3L, start_unix = T0, scale = 341.0, n_seconds = 1L,
    serial = "CLE2B21130054")

  res <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE, digits = 12L,
                                    imputeZeroes = FALSE, verbose = FALSE))

  testthat::expect_equal(nrow(res), 3L)
  testthat::expect_equal(res$Y * 341, c(6, 7, 7))
  testthat::expect_equal(res$X * 341, c(8, 9, 8))
  testthat::expect_equal(res$Z * 341, c(-323, -321, -321))
})

testthat::test_that("timestamps follow the record header and the sample rate", {
  # The record header carries the second in Unix time; samples within a record
  # are spaced 1/sample_rate apart.
  recs <- list(gt3x_record(26, T0,      pack_activity2(rep(0, 12))),
               gt3x_record(26, T0 + 1L, pack_activity2(rep(0, 12))))
  path <- write_gt3x_dir(recs, sample_rate = 4L, start_unix = T0,
                         scale = 256.0, n_seconds = 2L)

  res <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE,
                                    imputeZeroes = FALSE, verbose = FALSE))

  testthat::expect_equal(nrow(res), 8L)
  testthat::expect_equal(as.numeric(res$time), T0 + rep(0:1, each = 4) +
                           rep(c(0, 0.25, 0.5, 0.75), 2))
})

testthat::test_that("a record with a bad checksum does not desynchronise the stream", {
  # read.gt3x does not verify the checksum (see pygt3x-comparison.md), but it
  # must still consume the byte, so a corrupted checksum must not shift the
  # records that follow.
  recs <- list(
    gt3x_record(26, T0,      pack_activity2(c(0, 0, 0, 48, -52, 322))),
    gt3x_record(26, T0 + 1L, pack_activity2(c(9, 9, 9, 9, 9, 9)),
                bad_checksum = TRUE),
    gt3x_record(26, T0 + 2L, pack_activity2(c(1, 2, 3, 4, 5, 6))))
  path <- write_gt3x_dir(recs, sample_rate = 2L, start_unix = T0,
                         scale = 256.0, n_seconds = 3L)

  res <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE,
                                    imputeZeroes = FALSE, verbose = FALSE))

  testthat::expect_equal(nrow(res), 6L)
  # the record after the corrupted one is still decoded correctly
  testthat::expect_equal(res$X[5:6], c(0.004, 0.016))   # 1/256, 4/256 to 3 dp
  testthat::expect_equal(as.numeric(res$time[5]), T0 + 2)
})

testthat::test_that("flag_idle_sleep cannot tell a dropped record from idle sleep", {
  # read.gt3x does not read the EVENT (type 3) records that mark idle sleep
  # mode -- README.md, log record type 3: payload 0x08 on entry and 0x09 on
  # exit. flag_idle_sleep instead reports rows whose three axes are all zero,
  # which is every imputed row, whatever caused the gap.
  #
  # This test pins that behaviour so a future change that does read the EVENT
  # records has to update it deliberately. The file below contains NO idle
  # sleep event at all: second 1 is simply absent, as when a record is dropped
  # or fails to parse.
  recs <- list(
    gt3x_record(26, T0,      pack_activity2(c(10, 20, 300, 11, 21, 301))),
    gt3x_record(26, T0 + 2L, pack_activity2(c(12, 22, 302, 13, 23, 303))))
  path <- write_gt3x_dir(recs, sample_rate = 2L, start_unix = T0,
                         scale = 256.0, n_seconds = 3L)

  imputed <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE,
                                        imputeZeroes = TRUE,
                                        flag_idle_sleep = TRUE, verbose = FALSE))
  testthat::expect_equal(nrow(imputed), 6L)
  # the dropped second is reported as idle sleep even though nothing in the
  # file says the device slept
  testthat::expect_equal(which(imputed$idle), c(3L, 4L))

  # and without imputation there is nothing to flag: the gap is silent, the
  # timestamps simply jump
  dropped <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE,
                                        imputeZeroes = FALSE,
                                        flag_idle_sleep = TRUE, verbose = FALSE))
  testthat::expect_equal(nrow(dropped), 4L)
  testthat::expect_true(all(!dropped$idle))
  testthat::expect_equal(as.numeric(dropped$time) - T0, c(0, 0.5, 2, 2.5))
})

testthat::test_that("imputed idle sleep rows are zeros, not the last sample", {
  # ActiLife and pygt3x hold the last sample before sleep onset through the
  # gap; read.gt3x writes zeros. Neither is wrong by the standard -- the
  # format documentation says nothing about what a reader should put in the
  # gap -- but the two give different numbers, so pin ours.
  recs <- list(
    gt3x_record(26, T0,      pack_activity2(c(10, 20, 300, 11, 21, 301))),
    gt3x_record(26, T0 + 2L, pack_activity2(c(12, 22, 302, 13, 23, 303))))
  path <- write_gt3x_dir(recs, sample_rate = 2L, start_unix = T0,
                         scale = 256.0, n_seconds = 3L)

  res <- suppressWarnings(read.gt3x(path, asDataFrame = TRUE,
                                    imputeZeroes = TRUE, verbose = FALSE))
  testthat::expect_equal(res$X[3:4], c(0, 0))
  testthat::expect_equal(res$Y[3:4], c(0, 0))
  testthat::expect_equal(res$Z[3:4], c(0, 0))
  # the sample before the gap, which a last-value fill would have repeated
  testthat::expect_equal(res$Z[2], 1.176)
})
