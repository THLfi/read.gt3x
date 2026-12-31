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

When the device enters idle sleep mode (ISM) it stops recording. The format
documentation (README.md, log record type 3) says the device writes an EVENT
record with payload `0x08` on entry and `0x09` on exit. It says nothing about
what a reader should put in the resulting gap.

The two readers fill it differently:

- **pygt3x** reads those EVENT records, holds the last sample observed before
  sleep onset through the whole window, and reports an `IdleSleepMode` column.
- **read.gt3x** does not read the EVENT records at all. It writes zeros
  (`imputeZeroes = TRUE`) or omits the gap (`imputeZeroes = FALSE`), and
  `flag_idle_sleep = TRUE` reports rows whose three axes are *all zero*.

This is not a corner case. On the package's own bundled sample file,
**182,200 of pygt3x's 215,200 rows (85%) are idle-sleep fill**; on
`bad.gt3x` it is 21.5M of 29.9M (72%).

#### What was measured

Bundled file `TAS1H30182785_2019-09-17.gt3x`, read.gt3x with
`imputeZeroes = TRUE, flag_idle_sleep = TRUE` against pygt3x's
`IdleSleepMode`, joined on timestamp:

| | pygt3x `False` | pygt3x `True` |
|---|---:|---:|
| **read.gt3x `idle = FALSE`** | 33,000 | 0 |
| **read.gt3x `idle = TRUE`** | 0 | 182,200 |

**The two masks agree on 215,200 of 215,200 shared timestamps (100.0000%).**
read.gt3x carries a further 25,300 rows past the end of pygt3x's span, all of
them flagged idle; pygt3x has no timestamp read.gt3x lacks. Not one of the
33,000 genuinely recorded samples in this file has all three axes zero, so the
heuristic produces no false positives here.

The *values* in those windows, however, share nothing:

| | read.gt3x | pygt3x |
|---|---|---|
| rows that are exactly `(0, 0, 0)` | 182,200 / 182,200 | 0 / 182,200 |
| vector magnitude | 0 | min 0.974, median 1.016, max 1.024 |
| distinct XYZ triples | 1 | 5 (one per sleep episode) |

On the 33,000 recorded rows the two readers differ by at most 5.0e-04, which
is just the `digits = 3` rounding.

#### Is it actually an issue?

**Partly — but not where the 85% headline points.** The detection is right on
this file; the problems are provenance, the fill values, and availability.

**(a) Provenance — the real defect.** `flag_idle_sleep` infers idle sleep from
the output it just produced rather than reading what the file says. It
therefore marks *any* imputed gap as idle sleep, whatever caused it. A
synthetic file containing no idle-sleep event anywhere, with a single dropped
second, is reported as idle sleep:

```
                 time     X     Y     Z  idle
1 2019-01-01 00:00:00 0.039 0.078 1.172 FALSE
2 2019-01-01 00:00:00 0.043 0.082 1.176 FALSE
3 2019-01-01 00:00:01 0.000 0.000 0.000  TRUE   <- dropped record, not sleep
4 2019-01-01 00:00:01 0.000 0.000 0.000  TRUE   <- dropped record, not sleep
5 2019-01-01 00:00:02 0.047 0.086 1.180 FALSE
6 2019-01-01 00:00:02 0.051 0.090 1.184 FALSE
```

The two causes mean opposite things — a sleeping device is working as
configured, a dropped record is data loss — and they are conflated exactly
on the damaged files where the distinction matters most. On `bad.gt3x`, which
has 78 records pygt3x rejects on checksum and 7 records with unreconcilable
timestamps, every corruption-induced gap is currently indistinguishable from
sleep.

The 100% agreement above is therefore a statement about a clean file, not a
guarantee. It holds because that file's only gaps *are* sleep.

**(b) Fill values.** Zeros and a last-value hold are both defensible, and the
standard endorses neither, so this is not a conformance failure. It is still a
reproducibility problem: anyone moving between the two readers, or comparing
either to ActiLife, sees different numbers over most of the recording. The
practical effect is concentrated in methods that use the magnitude or
orientation of the raw vector rather than its variability — auto-calibration
routines, which see a physically impossible 0 g rather than a plausible 1 g,
and angle-based sleep/posture algorithms, for which a zero vector has no
defined orientation. Methods keyed on variance (count-based non-wear, for
instance) see zero variance either way and should be unaffected. *That last
paragraph is reasoning from how the fills differ, not measurement — the
downstream effect was not quantified here.*

**(c) Availability.** The flag only exists when `imputeZeroes = TRUE`. With
`imputeZeroes = FALSE` nothing is flagged and the gap is silent: the timestamps
simply jump, with no record that anything was missing.

#### Verdict

Worth fixing, and the fix is small: read the `0x08`/`0x09` EVENT records and
report the intervals they delimit, rather than inferring them. That would
separate sleep from data loss, work with `imputeZeroes = FALSE`, and leave the
choice of fill to the user. Changing the fill itself to match ActiLife is a
louder change and should be opt-in if it happens at all; the current zeros are
at least honest about being imputed.

*Suggested follow-up: parse the `0x08`/`0x09` EVENT records and expose the
idle-sleep intervals as an attribute, mirroring `bad_time_records`. Keep
`flag_idle_sleep` working as it does today for backward compatibility, but
derive it from the events when they are present.*

The current behaviour is now pinned by two tests
(`flag_idle_sleep cannot tell a dropped record from idle sleep` and
`imputed idle sleep rows are zeros, not the last sample`) so that a change to
it has to be deliberate.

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

Past about seven significant digits the comparison reverses: pygt3x's
`to_pandas()` casts to float32, so `read.gt3x` at a high `digits` carries more
precision than pygt3x does, not less.

For anyone reproducing the spec's rounding in R, `ncar::Round()` is
`sign(x) * trunc(abs(x) * 10^n + 0.5) / 10^n`, which is exactly
`MidpointRounding.AwayFromZero`. Base R's `round()` is half-to-even and gives
a different answer on every exact midpoint.

## Tests added

`tests/testthat/test-spec-conformance.R` (42 assertions) pins `read.gt3x` to
the specification rather than to its own past output:

- the Activity.md worked example, as Int16 and scaled
- the Activity2.md worked example
- half-away-from-zero rounding, positive and negative, with an explicit guard
  against anyone replacing it with base R's `round()`
- the same rounding cross-checked against `ncar::Round()`, an independent
  implementation of `MidpointRounding.AwayFromZero`, so the expected decimals
  are recomputed rather than transcribed from the documentation by hand
  (`ncar` is in `Suggests`; those checks are skipped when it is absent)
- stray zero bytes between records
- an odd sample count leaving the trailing nibble unused
- timestamps following the record header and sample rate
- a corrupted checksum not desynchronising the stream
- the two idle-sleep behaviours described above

The helper `tests/testthat/helper-gt3x-synthetic.R` builds `.gt3x` directories
record by record, so these need no network and no zip utility.

## Note on the spec itself

The Activity2.md example table lists the Int16 value of `0x42 0x01` as **332**;
it is **322**, and only 322 reproduces the 1.258 the same row gives.

Filed upstream as [actigraph/GT3X-File-Format#30](https://github.com/actigraph/GT3X-File-Format/pull/30).

## Reported upstream

- [actigraph/GT3X-File-Format#30](https://github.com/actigraph/GT3X-File-Format/pull/30)
  — the Activity2 Int16 typo above.
- [actigraph/pygt3x#57](https://github.com/actigraph/pygt3x/issues/57)
  — `ValueError` on every odd sample count, including on the spec's own
  Activity.md worked example, with a suggested one-line fix.
