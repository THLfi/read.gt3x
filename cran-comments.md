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

## Maintainer email change

old: tuomo.a.nieminen@gmail.com
new: tuomo.a.susi@gmail.com

The reason for the change is that my last name has changed from Nieminen to
Susi and my primary email has changed accordingly.

## R CMD check results

0 errors | 0 warnings | 0 notes

(The only local NOTE is "unable to verify current time", from the check
machine's clock, not from the package.)

## revdepcheck results

We checked 3 reverse dependencies, comparing R CMD check results across CRAN
and dev versions of this package.

 * We saw 0 new problems
 * We failed to check 1 package (agcounts, which fails to install for reasons
   unrelated to this package, both with the CRAN and the dev version)
