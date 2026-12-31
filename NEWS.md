# read.gt3x 1.5.0

* Sped up the C++ parser by roughly 3.5-4.5x, with bit-identical output. On an
  8.7M-sample file `parseGT3X()` drops from 1.50s to 0.33s without imputation
  and from 1.82s to 0.51s with it; the bundled sample file drops from 15ms to
  5ms. Profiling attributed about 45% of parse time to `std::filebuf` and 27%
  to zero-filling the output. Four changes, none of which adds a dependency:
    - Log records are read through a buffered window and decoded in place,
      rather than with one `istream::read()` per 2-byte sample channel, one
      `istream::get()` per 12-bit nibble pair, and a `seekg()` per skipped
      record. `seekg()` flushes `std::filebuf`'s get area, so every skipped
      record threw away the read-ahead buffer and forced a fresh syscall.
    - Scaling and rounding are folded into the decode loop. They were a second
      pass over the whole matrix, re-reading hundreds of MB that had just been
      written.
    - The output matrix and time index are no longer zero-filled at
      allocation. Every row below `total_records` is written by a parser or by
      the imputation, which now zeroes the gaps it fills, and no row above it
      is ever returned. For a 100-day allocation this avoids about a gigabyte
      of `memset`.
    - The per-sample `1.0 / sample_rate` division is hoisted out of the
      timestamp loop. The remaining arithmetic is unchanged, so timestamps are
      bit-for-bit what they were.
* Sped up the `missingness` attribute, which was built by assigning into an
  `Rcpp::IntegerVector` by name. Rcpp resolves a string index with a linear
  scan of the names attribute and reallocates the vector for each new key, so
  a file with many gaps cost quadratic time and copying. The entries are now
  collected in C++ and converted to a named vector once, in the same order.
* Fixed `parseLuxBin()` reading an uninitialized variable when `lux.bin` holds
  fewer readings than were asked for. The per-reading `read()` left its target
  untouched on failure, so a short `lux.bin` repeated its last reading to the
  end of the vector, and an empty one read an indeterminate value (undefined
  behaviour) that in practice came back as `max_value` for every entry. The
  remaining entries are now zero.
* A log record that runs past the end of a truncated file is zero-padded
  before decoding, instead of leaving the decoders to read whatever the stream
  last held.
* Fixed `get_features()` reporting `"none"` for any value above
  `.Machine$integer.max`. The parser hands `features` to R as a double holding
  a `uint32`, and `intToBits()` coerces to integer, so such a value became `NA`
  (with a coercion warning) and every feature was dropped. The bits are now
  read with floor division, which covers the whole `uint32` range. Unusable
  input now returns `NA_character_` rather than `"none"`.
* Fixed two uninitialized reads in the C++ parser. `features` and
  `param_start_time` were only assigned when the file's PARAMETERS record
  carried key 2 and key 12; a file missing either read an indeterminate value
  (undefined behaviour), and for `param_start_time` that value went straight
  into `expected_payload_start`. They now fall back to no features and to the
  header start time.
* Fixed a further `int` overflow: the trailing missingness total was summed
  with `sum()` over an `IntegerVector`, which returns `int` and can exceed
  `INT_MAX` for long recordings. It is now accumulated in 64-bit.
* Removed the unused `activityAsDataFrame()` C++ routine. Its only caller had
  been commented out, it was not exported, and it had no test coverage, but it
  was still compiled and registered as a native routine.
* Fixed undefined behaviour in the GT3X parser's imputation path. The gap
  between an activity record's payload timestamp and the expected one was
  computed as `(int)(payload_start - expected_payload_start)`. Both operands
  are `uint32_t`, so a timestamp running *backwards* wrapped to a large
  positive difference instead of a negative one, and the subsequent
  `payload_timediff * sample_rate` overflowed `int` (signed overflow, which
  UBSAN flags). The difference is now computed in signed 64-bit, so a
  backwards timestamp is recognised and warned about rather than silently
  skipped, and the implied number of imputed samples is checked in 64-bit
  against the space actually left in the output matrix.
* Fixed the same unsigned-subtraction bug in `createTimeStamp()`, where
  `(double_t)(payload_start - start_time)` was evaluated in unsigned `uint32_t`
  arithmetic before the cast to `double`, so a record timestamped before
  `start_time` produced a timestamp around 4.29e9 instead of a negative
  offset. Each operand is now cast before subtracting.
* Added a `bad_time_records` attribute to the object returned by
  `read.gt3x()`, listing activity records whose payload timestamp cannot be
  reconciled with the header start time, with the rows each one fills. The
  returned data and its dimensions are unchanged; this is additive metadata,
  so `nrow(attr(x, "bad_time_records")) > 0` can be checked without affecting
  anything downstream. For the `bad.gt3x` test fixture it identifies rows 1-7,
  whose timestamps sit 86.5 years past the start of the recording.
* The parser warnings for these cases now report `payload_start`,
  `expected_payload_start`, `payload_timediff`, `sample_rate` and the
  remaining capacity, instead of only a post-overflow `n_missing`.

# read.gt3x 1.4.1

* Registered the native routines by symbol: `useDynLib()` now uses
  `.registration = TRUE` and `R_forceSymbols(dll, TRUE)` is called from
  package initialization (`src/init.cpp`). This fixes the R-devel
  'native routine registration' check NOTE
  ("Please ensure forceSymbols = TRUE in 'read.gt3x.so'").

# read.gt3x 1.4.0

* Fixed `get_features()` using 5 feature bits for 6 feature names, which
  recycled the logical index (so the heart rate monitor bit also reported
  "no raw data") and warns on R >= 4.7.0.

# read.gt3x 1.3.0

* Fixed CRAN checks by removing test-time network dependencies.
* Added tests for `fill_zeros()` and `fill_zeroes()`.
* Updated package metadata for CRAN submission.
* Option of `digits` to read in the number of digits for acceleration.

# read.gt3x 1.2.1

* Added filling in zeroes function.
* Added ability to give non-rounded data back in `read.gt3x`.

# read.gt3x 1.2.0

* Added batch-reading functionality, see #40

# read.gt3x 1.1.1

* Added extraction of features.
* Added `extract_gt3x_info` for allowing of passing of connections for info text files.


# read.gt3x 1.0.2

* Added timeout for `gt3x_datapath` downloading.
* Released to CRAN

# read.gt3x 1.0.1

* Exported `datetime2ticks` and `ticks2datetime`.
* Changed options export with `readGT3X`.
* Released to CRAN.

# read.gt3x 1.0.0

* Released to CRAN on 2021-01-07.
* dev note: release SHA commit f23eda5

# read.gt3x 0.4.2

* Memory issues with Windows cloud systems is solved for now.

# read.gt3x 0.4.1

* Fixing the time stamp problem with 30 Hz.


# read.gt3x 0.2.0

* Added a `NEWS.md` file to track changes to the package.
* Checked and ensured that imputation worked in specific cases.
* Reads in old (NHANES) and newer versions of `gt3x` files.
* First CRAN release candidate.
