# Builders for synthetic .gt3x data, used by the spec-conformance tests.
#
# These construct log records exactly as the ActiGraph GT3X file format
# documents them (https://github.com/actigraph/GT3X-File-Format), so the tests
# can pin read.gt3x() to the published format rather than to its own output.
# read.gt3x() accepts an unzipped directory holding log.bin and info.txt, so
# nothing here needs a zip utility.

TICKS_AT_UNIX_EPOCH <- 621355968000000000

unix_to_ticks <- function(x) {
  format(TICKS_AT_UNIX_EPOCH + as.numeric(x) * 1e7, scientific = FALSE)
}

# One log record: separator (0x1E), type, 4-byte little-endian Unix timestamp,
# 2-byte little-endian payload size, payload, then the 1-byte checksum, which
# the spec defines as the 1's complement XOR of the header and the payload.
gt3x_record <- function(type, timestamp, payload = raw(0), bad_checksum = FALSE) {
  stopifnot(is.raw(payload))
  size <- length(payload)
  header <- c(
    as.raw(0x1E), as.raw(type),
    packBits(intToBits(as.integer(timestamp))[1:32], "raw"),
    as.raw(c(bitwAnd(size, 255L), bitwShiftR(size, 8L)))
  )
  body <- c(header, payload)
  checksum <- as.raw(0L)
  for (b in body) checksum <- xor(checksum, b)
  checksum <- as.raw(bitwAnd(bitwNot(as.integer(checksum)), 255L))
  if (bad_checksum) checksum <- as.raw(bitwXor(as.integer(checksum), 0xFF))
  c(body, checksum)
}

# ACTIVITY (type 0) packs each sample as three 12-bit two's complement values
# in Y, X, Z order, most significant nibble first.
pack_activity1 <- function(values) {
  bits <- unlist(lapply(values, function(v) {
    rev(as.integer(intToBits(bitwAnd(as.integer(v), 0xFFF))[1:12]))
  }))
  if (length(bits) %% 8 != 0) {
    bits <- c(bits, rep(0L, 8L - length(bits) %% 8L))
  }
  as.raw(colSums(matrix(bits, nrow = 8) * (2^(7:0))))
}

# ACTIVITY2 (type 26) stores little-endian signed shorts in X, Y, Z order.
pack_activity2 <- function(values) {
  con <- rawConnection(raw(0), "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.integer(values), con, size = 2L, endian = "little")
  rawConnectionValue(con)
}

# Write info.txt and log.bin into a fresh directory and return its path.
write_gt3x_dir <- function(records, sample_rate, start_unix, scale,
                           n_seconds = 2L, serial = "TAS1H30182785",
                           firmware = "1.7.2") {
  path <- file.path(tempdir(), paste0(
    "synth_gt3x_", paste(sample(c(letters, 0:9), 12, TRUE), collapse = "")))
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  writeLines(c(
    paste0("Serial Number: ", serial),
    "Device Type: Link",
    paste0("Firmware: ", firmware),
    "Battery Voltage: 4.18",
    paste0("Sample Rate: ", sample_rate),
    paste0("Start Date: ", unix_to_ticks(start_unix)),
    paste0("Stop Date: ", unix_to_ticks(start_unix + n_seconds)),
    paste0("Last Sample Time: ", unix_to_ticks(start_unix + n_seconds)),
    "TimeZone: -04:00:00",
    paste0("Download Date: ", unix_to_ticks(start_unix + n_seconds)),
    "Board Revision: 8",
    "Unexpected Resets: 0",
    paste0("Acceleration Scale: ", format(scale, nsmall = 1)),
    "Acceleration Min: -8.0",
    "Acceleration Max: 8.0",
    "Subject Name: synthetic"
  ), file.path(path, "info.txt"))
  writeBin(do.call(c, records), file.path(path, "log.bin"))
  path
}
