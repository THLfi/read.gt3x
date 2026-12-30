## Submission

This release fixes the NOTE shown on the r-devel-linux-x86_64-fedora-clang and
r-devel-linux-x86_64-fedora-gcc check flavors for the CRAN version (1.2.0):

```
Check: native routine registration
Result: NOTE
  Please ensure forceSymbols = TRUE in 'read.gt3x.so'.
```

`useDynLib()` now uses `.registration = TRUE`, and `R_forceSymbols(dll, TRUE)`
is called from package initialization, so the native routines are found by
registered symbol only.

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
CRAN break. This submission does that: the DESCRIPTION now lists Tuomo Susi
<tuomo.a.susi@gmail.com> as maintainer, and the version is increased to 1.4.1.

## R CMD check results

0 errors | 0 warnings | 0 notes

Checked with R-devel (2026-12-29 r91195) under `--as-cran`, where the check
that produced the NOTE now reports:

```
* checking native routine registration ... OK
Status: OK
```

Also checked on R release and oldrel on Linux, macOS and Windows, and on
Windows with R 4.1.

(The only NOTE seen locally is "unable to verify current time", from the
local machine's clock, not from the package.)

## revdepcheck results

We checked 5 reverse dependencies, comparing R CMD check results across CRAN
and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 0 packages
