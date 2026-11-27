Updated maintainer email address.

## Resubmission

The previous submission aborted ("Abort trap: 6") in the `rwa_read()` example
and tests on the macOS R-devel check machine. As discussed by email, I could not
reproduce this on any platform, including stringi builds under
ASan/UBSan and using a macOS system. The package has no compiled code. The example 
and tests are now skipped on CRAN.

## R CMD check results

0 errors | 0 warnings | 0 notes
