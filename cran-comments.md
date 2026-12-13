## Update of a package on CRAN

This is an update of GNRS from 0.3.4 to 0.4.0. The version on CRAN has no check
problems.

## Test environments

* Local: Windows 11 x64, R 4.4.1. R CMD check --as-cran, and the same with
  `_R_CHECK_DEPENDS_ONLY_=true`.
* GitHub Actions:
  * macOS Tahoe 26.7 (aarch64), R 4.6.2
  * Windows Server 2022 x64, R 4.6.2
  * Ubuntu 26.04, R-devel, R 4.6.2 and R 4.5.3

## R CMD check results

0 errors | 0 warnings | 0 notes on every GitHub Actions platform.

Locally there is one note, "unable to verify current time", which comes from
the local network and not from the package.

## What is new in this version

Until now the package only sent names to the web service. This version adds
functions that resolve names offline against a copy of the reference data kept
on the user's machine: `GNRS_local()`, `GNRS_local_build()`,
`GNRS_local_status()`, `GNRS_local_citations()` and `GNRS_local_remove()`.

Points that may matter for the review:

* **Nothing is downloaded unless the user asks.** The reference data is
  fetched by `GNRS_local_build()`. `GNRS_local()` does not start a download in
  a non-interactive session; it reports what is missing and returns `NULL`. In
  an interactive session it states the size and asks first.
* **Files are written only to the user cache directory**,
  `tools::R_user_dir("GNRS", "cache")`, or to a directory the user names.
  The default build keeps about 10 MB there; downloaded archives are deleted
  once the needed rows are extracted. `GNRS_local_status()` reports what is
  stored and its size, and `GNRS_local_remove()` deletes it. On first use
  `GNRS_local()` also writes, with no download, tables assembled from files
  shipped with the package (under 1 MB) and, when the suggested packages sf,
  countrycode and cshapes are installed, a copy of the historical country
  boundaries read from the cshapes package (about 19 MB). Without those
  packages it says so and resolves current divisions only.
* **Examples, tests and vignettes neither download reference data nor write
  to the user cache.** The examples of the new functions are in `\dontrun{}`,
  except `GNRS_local_status()`, which only reads. The tests build a small
  synthetic reference in `tempdir()`. The new vignette runs no code.
* **Internet access fails gracefully.** The functions that call the web
  service return `NULL` with a message when it cannot be reached. Their tests
  replay recorded responses (vcr) and need no network. The vignette that calls
  the service was rendered with the service made unreachable, and it builds.
* **Suggested packages are used conditionally.** sf, RSQLite, DBI, cshapes and
  countrycode are needed only for optional components and are checked with
  `requireNamespace()`. The package passes R CMD check with
  `_R_CHECK_DEPENDS_ONLY_=true`: tests that need a suggested package,
  including vcr, skip themselves when it is not installed.
* **Third-party data.** The optional components read GADM, GeoNames and
  CShapes, which the user downloads from their publishers. Nothing derived
  from CShapes (CC BY-NC-SA 4.0) or GADM is shipped. The tables in
  `inst/extdata` are the package's own curation plus names from GeoNames
  (CC BY 4.0); `inst/extdata/SOURCES.md` lists the sources.
* **Size.** The source tarball is 2.2 MB, most of it the recorded web-service
  responses used by the tests.

## Reverse dependencies

There are none on CRAN.
