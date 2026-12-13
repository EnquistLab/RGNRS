
# api urls

url <- "https://gnrsapi.xyz/gnrs_api.php" # public stable version
#url <- "http://vegbiendev.nceas.ucsb.edu:8875/gnrs_api.php" # public development production
#url <- "http://vegbiendev.nceas.ucsb.edu:9875/gnrs_api.php" #bleeding edge development

#Bad URLs for testing

#url <- "www.google.com"
#url <- "www.hisstank.com"

# vcr is in Suggests: without it (as in CRAN's no-Suggests checks) the tests that
# replay recorded API responses skip themselves
if (requireNamespace("vcr", quietly = TRUE)) {
  library("vcr") # *Required* as vcr is set up on loading

  invisible(vcr::vcr_configure(
    dir = vcr::vcr_test_path("fixtures")
  ))

  vcr::check_cassette_names()
}
