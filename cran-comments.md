## Submission

This is release 1.5.0 of read.gt3x.

### Native routine registration

The version on CRAN (1.2.0) was flagged on the
r-devel-linux-x86_64-fedora-clang and r-devel-linux-x86_64-fedora-gcc
flavors:

```
Check: native routine registration
Result: NOTE
  Please ensure forceSymbols = TRUE in 'read.gt3x.so'.
```

`useDynLib()` now uses `.registration = TRUE`, and `R_forceSymbols(dll, TRUE)`
is called from package initialization, so the native routines are found by
registered symbol only. Checked against R-devel, where the check that produced
the NOTE now reports:

```
* checking native routine registration ... OK
Status: OK
```

### Undefined behaviour in the C++ parser

The GT3X parser computed the gap between an activity record's payload
timestamp and the expected one as
`(int)(payload_start - expected_payload_start)`. Both operands are `uint32_t`,
so the subtraction was unsigned: a payload timestamp running backwards wrapped
to a large positive difference instead of a negative one, and the subsequent
`payload_timediff * sample_rate` overflowed `int`. That signed overflow is
undefined behaviour and is reported by UBSAN. The differences are now computed
in signed 64-bit and the implied sample count is range-checked before use.

The release also includes the accumulated changes since 1.2.0; see NEWS.md.

## Maintainer name and email change

The maintainer is the same person; only the name and email address have
changed:

old: Tuomo Nieminen <tuomo.a.nieminen@gmail.com>
new: Tuomo Susi <tuomo.a.susi@gmail.com>

The reason for the change is that my last name has changed from Nieminen to
Susi and my primary email has changed accordingly.

This was requested by email beforehand (subject "author email change in
read.gt3x R pkg"), and Uwe Ligges replied asking us to submit a new version
with an increased version number and updated maintainer information after the
CRAN break. This submission does that: the DESCRIPTION lists Tuomo Susi
<tuomo.a.susi@gmail.com> as maintainer, and the version is increased.

## R CMD check results

0 errors | 0 warnings | 0 notes

Checked on R-devel, R release and R oldrel on Linux, macOS and Windows, and on
Windows with R 4.1.

(The only NOTE seen locally is "unable to verify current time", from the local
machine's clock, not from the package.)

## revdepcheck results

We checked 5 reverse dependencies, comparing R CMD check results across CRAN
and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 0 packages
