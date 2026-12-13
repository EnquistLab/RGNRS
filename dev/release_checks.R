# Pre-release checklist for GNRS. Source the sections one at a time from the
# package root. This folder is in .Rbuildignore and never ships.
#
# The GitHub Actions workflow (.github/workflows/R-CMD-check.yaml) already runs
# R CMD check on Linux/macOS/Windows for every push, so the steps here are the
# ones CRAN asks for beyond that: the --as-cran incoming checks, the API-down
# checks, URL and spelling checks, tarball size, the offline engine against
# the web service, and the remote CRAN-like builders.

# 1. Bookkeeping ------------------------------------------------------------
# Bump Version in DESCRIPTION, add an entry to NEWS (plain text, in the layout
# of the existing entries), and rewrite cran-comments.md: its Test
# environments should list the runs below once they pass.
# usethis::use_version("patch")        # or "minor" / "major"
# usethis::use_release_issue()         # tickable checklist as a GitHub issue

# 2. Regenerate docs --------------------------------------------------------
devtools::document()

# The tables in inst/extdata (former countries, alternative divisions) are
# written by data-raw/history_crosswalk.R and data-raw/altdiv.R. Rerun those
# only when their sources or the curation change; each says at its top which
# environment variables point it at the source downloads.

# 3. Local checks -----------------------------------------------------------
devtools::test()

# devtools::check() documents first, which section 2 already did, so skip it.
chk <- devtools::check(document = FALSE, cran = TRUE, incoming = TRUE, remote = TRUE)
stopifnot(length(chk$errors) == 0, length(chk$warnings) == 0)
# "unable to verify current time" is the local network, not the package.
# The offline tests build a small synthetic reference in tempdir(), and the
# history tests need the cshapes, countrycode and sf packages (all Suggests):
# without them those tests skip, so check that they ran.

# CRAN also checks with only the required packages installed. Everything in
# Suggests must then be optional: tests that replay recorded API responses
# skip without vcr, and the offline history tests skip without cshapes,
# countrycode or sf. The R-hub "nosuggests" run in section 6 repeats this.
chk0 <- devtools::check(document = FALSE, cran = TRUE,
                        env_vars = c("_R_CHECK_DEPENDS_ONLY_" = "true"))
stopifnot(length(chk0$errors) == 0, length(chk0$warnings) == 0)
#
# If the call dies instead of returning ("System command 'Rcmd.exe' failed", or
# the session vanishing with no R-level error), look at what else is running
# before suspecting the package: another memory-hungry R job on this machine
# gets R processes killed with nothing for tryCatch to catch. The remote
# builders in section 6 and the GitHub Actions runs are unaffected.

# URLs in Rd files, README, vignettes and DESCRIPTION.
urlchecker::url_check()

# Spelling. inst/WORDLIST holds the accepted terms (GADM, GeoNames, CShapes,
# place names...), so this should report nothing. For anything it does
# report: fix real typos, then accept what remains. The text is American
# English (no Language field in DESCRIPTION, so en-US).
spelling::spell_check_package()
# spelling::update_wordlist()          # accept the current list

# Tarball size. CRAN asks for source packages under 10 MB and prefers far
# less. Nearly all of this one is the vcr cassettes in tests/fixtures, the
# recorded replies of the web service that let the API tests run offline:
# 28 MB on disk, 2.2 MB in the tarball on 2026-12-12.
tb <- devtools::build(path = tempdir(), quiet = TRUE)
cat(basename(tb), round(file.size(tb) / 1024), "KB\n")
stopifnot(file.size(tb) < 5 * 1024^2)

# 4. With the API down ------------------------------------------------------
# CRAN policy: functions that use the internet must fail gracefully (a
# message, no error or warning) when the resource is unavailable. These tests
# send every exported API function to a host that is not the GNRS.
devtools::test(filter = "error_handling")

# vignettes/GNRS.Rmd calls the API and is rebuilt during CRAN's checks. Render
# it with the API unreachable: it must build, showing messages, not stop.
# (vignettes/GNRS_offline.Rmd runs no code: its chunks are eval = FALSE.)
devtools::load_all()
testthat::with_mocked_bindings(
  rmarkdown::render("vignettes/GNRS.Rmd", output_dir = tempdir(), quiet = TRUE),
  check_internet = function() TRUE,
  POST = function(...) stop("Could not resolve host: gnrsapi.xyz"),
  .package = "GNRS")

# 5. The offline engine against the web service ------------------------------
# GNRS_local() claims to return the service's political divisions. Two tests
# compare it with replies recorded from the service, and they need the real
# reference data, so they skip in every automated run. Run them before a
# release against a fresh build of the two default components (about 220 MB
# of downloads, a few minutes). The cache must NOT have the "gadm" component:
# with it, divisions the service lacks can match and the answers are not
# expected to be the same, so the tests skip.
release_cache <- file.path(tempdir(), "gnrs-release-cache")
old <- options(GNRS.cache_dir = release_cache)
GNRS::GNRS_local_build(dir = release_cache)
devtools::test(filter = "local-validation")   # both tests should run and pass
options(old)
unlink(release_cache, recursive = TRUE)
# If the service's database version has changed since the replies were
# recorded (GNRS_version(); tests/fixtures/local_validation_*.yml), delete
# those two cassettes and rerun to record fresh ones. The other cassettes are
# re-recorded the same way when the API's replies change.

# The optional components are not covered by the two tests above. If the GADM
# layer, the coordinates or the history tables changed in this release,
# rebuild them once and look at the counts GNRS_local_build() reports:
# GNRS::GNRS_local_build(c("points", "gadm", "cshapes", "history", "altdiv"))
# Against GADM 4.1 on 2026-12-12 the layer linked 254 countries, 3,592 states
# and 45,573 counties and added 9, 69 and 1,626 (dev_notes/02-validation.md).

# 6. Remote builders (results arrive by email / GitHub) ---------------------
devtools::check_win_devel()            # CRAN's Windows R-devel builder
devtools::check_win_release()
devtools::check_win_oldrelease()
# R-hub v2 runs in this repo's own GitHub Actions (.github/workflows/rhub.yaml)
# and needs the RHUB_TOKEN secret set on the repository; rhub::rhub_doctor()
# checks the setup. The platforms below are the CRAN-flavoured set for a
# pure-R package: the three OS runners, current and patched R, the
# alternative-BLAS Fedora build, no-Suggests, and \donttest examples. The
# no-Suggests run matters here: sf, RSQLite, cshapes and countrycode are all
# optional, and the package must check cleanly without them. The call
# dispatches the workflow and prints the run URL; the package must be
# committed and pushed first, since the run checks what is on GitHub.
rhub::rhub_check(platforms = c("linux", "windows", "macos",
                               "ubuntu-release", "ubuntu-next", "atlas",
                               "nosuggests", "donttest"))

# 7. Submit -----------------------------------------------------------------
# devtools::release()                  # interactive checklist, then uploads
# After acceptance: usethis::use_github_release(); usethis::use_dev_version()
