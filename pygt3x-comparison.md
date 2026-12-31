# read.gt3x vs. pygt3x, measured against the GT3X file format

Comparison of `read.gt3x` (this package, 1.5.0) with ActiGraph's own Python
reader [`pygt3x`](https://github.com/actigraph/pygt3x) 0.7.1 (commit `c40eaa9`,
2025-04-29), judged where possible against the published
[GT3X-File-Format](https://github.com/actigraph/GT3X-File-Format) specification
(commit `d4aa795`).

**Headline: where both readers accept a record, their numbers agree exactly.**
Every difference below is a policy choice about *which* records to accept and
how to fill gaps, or a bug in one reader — not a disagreement about how to
decode a sample.

## Agreement on real files

| file | samples compared | agreement |
|---|---:|---|
| bundled `TAS1H30182785_2019-09-17.gt3x` | 33,000 recorded | **33,000 / 33,000 exact**, timestamps identical |
| NHANES `GT3X+ (01 day).gt3x` | 2,699,958 | **all exact** once pygt3x's float32 is accounted for |
| `bad.gt3x` (corrupt, 7 unexpected resets) | 8,431,230 shared timestamps | **100.0000% identical** |

For `bad.gt3x`, pygt3x has *no* timestamps that `read.gt3x` lacks; `read.gt3x`
returns 238,297 samples (7,944 whole seconds) that pygt3x drops, and all of
them fall outside pygt3x's own time span — they are the corrupt-timestamp
records.

## Where the two differ

### 1. Rounding mode — `read.gt3x` follows the spec, numpy does not

The spec's reference implementation rounds with
`Math.Round(value, 3, MidpointRounding.AwayFromZero)`. `read.gt3x` scales
first and rounds the scaled integer, which reproduces that exactly.

At the 256 LSB/g scale used by MOS and TAS devices, every raw count
congruent to 16 (mod 32) lands on an exact `.0005` midpoint, and for
`k = 16 (mod 64)` half-to-even rounds the other way:

| raw | exact | spec (away from zero) | `numpy.round` / base R `round()` |
|---:|---:|---:|---:|
| 16 | 0.0625 | **0.063** | 0.062 |
| 80 | 0.3125 | **0.313** | 0.312 |
| 144 | 0.5625 | **0.563** | 0.562 |

This is latent rather than live: pygt3x does not round `.gt3x` data at all, so
it only bites a user who rounds pygt3x's output themselves. It *is* live in
pygt3x's NHANES path, which does `np.round(..., 3)` — though with that
format's 341 LSB/g scale no exact midpoint is reachable, so no NHANES value
actually differs.

Locked in by `test-spec-conformance.R`.

### 2. Idle sleep mode — the largest practical difference

When the device enters idle sleep mode it stops recording. The two readers
fill the gap differently:

- **pygt3x** repeats the last observed sample and flags it `IdleSleepMode = True`.
- **read.gt3x** writes zeros (`imputeZeroes = TRUE`) or omits the gap entirely
  (`imputeZeroes = FALSE`). It does not read the EVENT records (`0x08` enter,
  `0x09` leave) that delimit idle sleep mode at all.

This is not a corner case. On the package's own bundled sample file, **182,200
of pygt3x's 215,200 rows (85%) are idle-sleep fill**; on `bad.gt3x` it is
21.5M of 29.9M (72%).

Neither choice is obviously right — zeros are honest about "no data", repeated
values are a defensible hold — but a user comparing the two readers will see
large differences, and `read.gt3x` currently gives no way to tell an imputed
zero in an idle-sleep window apart from a genuine zero reading. *Suggested
follow-up: parse the `0x08`/`0x09` EVENT records and expose the idle-sleep
intervals as an attribute, mirroring `bad_time_records`.*

### 3. Checksums are not verified

The spec defines a 1-byte checksum per record (1's complement XOR of header
and payload). pygt3x verifies it and skips records that fail. `read.gt3x`
reads the byte and discards it.

On `bad.gt3x`, pygt3x rejects **78 records** that `read.gt3x` accepts.

`read.gt3x` does stay in sync across a corrupted checksum — pinned by a test —
so this is about data quality, not parser stability. *Suggested follow-up:
compute the checksum and report the failures as an attribute (not an error);
dropping records by default would change existing output.*

### 4. USB docking records are treated as missing data

Activity.md and Activity2.md both say a record with a **1-byte payload** is a
USB connection event, not an accelerometer reading, and "can be ignored".

- **pygt3x** skips them (for `Activity` and `Activity3`; it misses `Activity2`).
- **read.gt3x** computes `sample_size = 0` and falls into its "Activity with
  Sample Size of 0" branch, recording a whole second of missingness and, with
  `imputeZeroes = TRUE`, inserting `sample_rate` zero samples.

Measured on a synthetic 2 Hz file with one 1-byte record: `read.gt3x` returns
6 rows with imputation (2 of them fabricated), pygt3x returns 4.
*Suggested follow-up: skip 1-byte ACTIVITY/ACTIVITY2 payloads outright.*

### 5. Scale factor source

The spec says "If a LOG_PARAMETER record is present, then the ACCEL_SCALE
value should be used." `read.gt3x` decodes that parameter but discards it,
using `info.txt`'s `Acceleration Scale` instead. pygt3x also uses `info.txt`,
except for NHANES where it hardcodes 341 and ignores `info.txt` entirely.
Both readers therefore deviate from the spec in the same direction; worth a
note, low priority.

### 6. A cryptic error on NEO/MRA devices with new-format files

A file whose serial prefix is `NEO` or `MRA` and whose firmware is <= 2.5.0 is
routed to the NHANES branch, which then looks for `activity.bin`. If the file
actually holds `log.bin`, `file.size()` returns `NA` and the user gets
`Error in if (est_n_samples > samples): missing value where TRUE/FALSE needed`.
*Suggested follow-up: check for `activity.bin` and raise a message naming the
problem.*

## Bugs found in pygt3x (reported here for completeness)

These are pygt3x's, not this package's, and are listed because they explain
most of the row-count differences above.

1. **Crashes on any odd sample count in an ACTIVITY record.**
   `unpack_bitpack_acceleration` handles payload lengths `% 3 == 0` and
   `% 3 == 1`, but an odd sample count always gives `% 3 == 2`:
   ```
   ValueError: cannot reshape array of size 14 into shape (4,3)
   ```
   This is raised by **the spec's own worked example** in Activity.md, whose
   14-byte payload pygt3x cannot read. `read.gt3x` decodes it and reproduces
   the spec's table exactly. (The `% 3 == 1` branch appears to be unreachable
   for well-formed payloads.)

2. **Stray zero bytes between records break it.** The spec says a few zero
   bytes may appear between valid records and should be skipped. pygt3x reads
   a fixed 8-byte header with no separator scan, so it desynchronises: on a
   3-record synthetic file with 3 zero bytes between records it returned
   **2 rows instead of 6**. `read.gt3x` scans for the `0x1E` separator and
   returns all 6, byte-identical to the unpadded file.

3. **NHANES timestamps are wrong.** `read_nhanes_payload` computes
   `start_date / 1e9` where `start_date` is raw .NET ticks. For the test file
   this gives `634763912.4` instead of the correct Unix time `1340794440`
   (2012-06-27 10:54:00) — off by both the tick scale (1e7, not 1e9) and the
   1970 epoch offset. `read.gt3x` is correct.

4. **NHANES emits one fabricated trailing sample.** Its zero padding produces
   2,699,959 samples from a file that holds 2,699,958; the last one is built
   from the padding.

5. **Output is downcast to float32.** `to_pandas()` applies
   `pd.to_numeric(..., downcast="float")`, so values carry ~7 significant
   digits. `read.gt3x` returns double precision. This is the only reason the
   NHANES comparison needed a tolerance.

6. **`read_activity2_payload` truncation is off by one.**
   `payload_bytes[: -(len % 6) + 1]` empties the payload when `len % 6 == 1`
   and leaves an odd byte count when `len % 6 == 2`.

## On digits

pygt3x returns unrounded (though float32) values for `.gt3x` files, so it can
look like it carries more precision. `read.gt3x` exposes the same thing via
`digits`: at `digits = 12` its output matches pygt3x's unrounded values
exactly on every clean case tested. The default `digits = 3` is what the spec
prescribes.

## Tests added

`tests/testthat/test-spec-conformance.R` (27 assertions) pins `read.gt3x` to
the specification rather than to its own past output:

- the Activity.md worked example, as Int16 and scaled
- the Activity2.md worked example
- half-away-from-zero rounding, positive and negative, with an explicit guard
  against anyone replacing it with base R's `round()`
- stray zero bytes between records
- an odd sample count leaving the trailing nibble unused
- timestamps following the record header and sample rate
- a corrupted checksum not desynchronising the stream

The helper `tests/testthat/helper-gt3x-synthetic.R` builds `.gt3x` directories
record by record, so these need no network and no zip utility.

## Note on the spec itself

The Activity2.md example table lists the Int16 value of `0x42 0x01` as **332**;
it is **322**, and only 322 reproduces the 1.258 the same row gives. Worth an
upstream issue against GT3X-File-Format.
