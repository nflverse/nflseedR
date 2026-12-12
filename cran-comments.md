## Release summary

This is a minor release. nflseedR now contains compiled code: standings,
clinching scenarios and simulation results are computed by a new C++ engine
(C++20, cpp11). See NEWS.md for all changes.

## R CMD check results

0 errors | 0 warnings | 0 notes

We checked the package locally (macOS, R release), on win-builder (R-devel),
on the macOS builder (R release) and on R-hub, including the sanitizer
(clang-asan, clang-ubsan, gcc-asan, m1-san), valgrind, rchk, LTO, noLD and
GCC 16 containers.

The R-hub valgrind container reports a few hundred bytes as "possibly lost"
in thread-local storage allocated by libcurl and by OpenMP threads of
data.table. No nflseedR code is involved and nothing is definitely lost.

## revdepcheck results

We checked 2 reverse dependencies, comparing R CMD check results across CRAN and
dev versions of this package.

 * We saw 0 new problems
 * We failed to check 0 packages
