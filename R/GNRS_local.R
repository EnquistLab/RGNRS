#' Standardize political division names without an internet connection
#'
#' Resolves country, state/province and county/parish names against a locally
#' cached copy of the GNRS reference data, using the same matching cascade as
#' the web service.  Run \code{GNRS_local_build()} once to download and prepare
#' the data; afterwards this function needs no internet connection, no round
#' trips to the server, and has no limit on the number of rows.
#'
#' @param political_division_dataframe A properly formatted data.frame with the
#'   columns \code{user_id}, \code{country}, \code{state_province} and
#'   \code{county_parish}; see \code{GNRS_template()}.  The same input as
#'   \code{GNRS()}.
#' @param threshold Fuzzy-match threshold, between 0 and 1: the similarity a
#'   reference name must reach for a fuzzy match to be accepted.  Defaults to
#'   0.5, the web service's default.
#' @param alternate_names Use the GeoNames alternate names?  Defaults to TRUE,
#'   which is what the web service does; it needs the \code{"geonames"}
#'   component to have been built.  With FALSE, matching is confined to the
#'   standard names and codes, which is quicker to set up but misses names in
#'   other languages, abbreviations and many spelling variants.
#' @param dir Cache directory. Defaults to the standard user cache location.
#' @param build_missing Should a component that has not been built yet be
#'   downloaded and built now?  Defaults to \code{interactive()}, which reports
#'   the size and asks first.  In a script it is therefore FALSE and nothing is
#'   downloaded silently: the function reports what is missing and the call that
#'   would fix it.  Set it to TRUE to allow an unattended build.
#' @param quiet Suppress progress messages?
#' @param history Historical political divisions: \code{"all"} (the default;
#'   also matches former countries such as the USSR, Yugoslavia or
#'   Czechoslovakia, flagging such matches, so a record named with a political
#'   division that was ever accurate resolves), \code{"current"} (today's
#'   divisions only, as the web service does), or \code{"at_date"} (as "all",
#'   but a former country is accepted only if it existed at the record's date,
#'   taken from an optional \code{date} column of years or ISO dates; a name
#'   marked as former, such as "Former USSR", is accepted for any later date,
#'   and a state or county that resolves within a successor is kept and flagged
#'   whatever the date).  Needs the \code{"history"} component, built from
#'   tables shipped with the package plus the CShapes historical boundaries,
#'   which are read from the \code{cshapes} package when it is installed and
#'   otherwise downloaded from the publisher (about 60 MB) when
#'   \code{build_missing} allows building; with \code{history = "current"}
#'   nothing beyond the ordinary components is needed.  When the component
#'   cannot be prepared (a package not installed, a download declined), the
#'   call says so and resolves current divisions only.
#' @param tolerance_years With \code{history = "at_date"}, how many years
#'   either side of a former country's existence a record date may fall.  A
#'   single non-negative number.
#' @return A data.frame with the same columns as \code{GNRS()}, one row per
#'   input row in input order.  With \code{history} other than "current",
#'   further columns: \code{entity_key} (the identifier of the country
#'   matched, and the one to store: the ISO 3166-1 code of a current country,
#'   the ISO 3166-3 code or a key of this package's for a former one, the
#'   three-letter GADM code for a territory that has no ISO code; it does not
#'   change between versions of the package, whereas \code{country_id} and
#'   \code{geonameid} are GeoNames identifiers and are empty for a former
#'   country GeoNames does not list), \code{is_historical},
#'   \code{entity_valid_from}, \code{entity_valid_to}, \code{successors} (the
#'   current countries descending from a matched former country),
#'   \code{subnational_resolved_in} and \code{subnational_status} (a state or
#'   county given under a former country is looked up within its successors;
#'   "unverifiable" if none contains it), and \code{date_check}.  Whatever
#'   \code{history} is, four further columns report a state or county that is
#'   an alternative or superseded division rather than one the service knows
#'   (a Swedish landskap, a Watsonian vice-county, a Norwegian county
#'   created by the reforms of 2018 and 2020): \code{alt_division} (its key),
#'   \code{alt_division_system}, \code{alt_division_level} and
#'   \code{alt_division_extent_known} (whether the GADM units it covers are
#'   recorded, so that a coordinate could be checked against it); "" or NA
#'   for a row that resolved ordinarily.  Scores are numeric rather than the
#'   character strings the web service returns; identifiers are character, as
#'   the web service returns them; empty values are "".
#' @note \strong{This is a new implementation and should be treated as beta.}
#'   It is a port of the SQL the web service runs, resolving against the
#'   service's own reference tables, so identifiers, standard names and codes
#'   agree with the service's.  Measured against the web service on the
#'   package's validation sets it returns the same resolved political
#'   divisions for the large majority of rows; \code{vignette("GNRS_offline")}
#'   reports the figures and explains the differences.  Beyond those sets it
#'   has not been tested broadly, nor independently reviewed, so for work where
#'   the answer matters check a sample against \code{GNRS()} and please report
#'   what disagrees.
#' @note Results are not guaranteed to be identical to \code{GNRS()}.  The
#'   alternate names are downloaded from GeoNames directly and are newer than
#'   the service's copy, so a name may match locally that the service misses,
#'   or vice versa; where the service would choose arbitrarily among equally
#'   good matches, this function chooses the lowest identifier; and the
#'   service caches earlier answers, which this function does not.  With the
#'   default \code{history = "all"}, a former country resolves where the
#'   service returns no match; use \code{history = "current"} for results
#'   comparable with the service's.  See the vignette for the full list.
#' @note The web service's own defaults apply: alternate names are used and the
#'   fuzzy threshold is 0.5.
#' @seealso \code{\link{GNRS_local_build}}, \code{\link{GNRS_local_status}},
#'   \code{\link{GNRS_local_citations}}, \code{\link{GNRS}} for the web service.
#' @export
#' @examples \dontrun{
#' # One-off setup
#' GNRS_local_build()
#'
#' results <- GNRS_local(gnrs_testfile)
#'
#' template <- GNRS_template(nrow = 2)
#' template$country <- c("United Stapes", "Mexico")
#' template$state_province <- c("Arizona", "Sinalo")
#' GNRS_local(template)
#'
#' # Former countries, accepted only for records made while they existed
#' old <- GNRS_template(nrow = 2)
#' old$country <- "USSR"
#' old$date <- c("1985", "2005")
#' GNRS_local(old, history = "at_date")
#'
#' # Today's divisions only, as the web service resolves
#' GNRS_local(old, history = "current")
#' }
GNRS_local <- function(political_division_dataframe,
                       threshold = 0.5,
                       alternate_names = TRUE,
                       dir = gnrs_cache_dir(),
                       build_missing = interactive(),
                       quiet = FALSE,
                       history = c("all", "current", "at_date"),
                       tolerance_years = 1) {
  history <- match.arg(history)
  if (!inherits(political_division_dataframe, "data.frame")) {
    stop("political_division_dataframe should be a data.frame", call. = FALSE)
  }
  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold) ||
    threshold < 0 || threshold > 1) {
    stop("threshold should be a single number between 0 and 1", call. = FALSE)
  }
  if (!is.logical(alternate_names) || length(alternate_names) != 1L || is.na(alternate_names)) {
    stop("alternate_names should be TRUE or FALSE", call. = FALSE)
  }
  if (!is.numeric(tolerance_years) || length(tolerance_years) != 1L ||
    !is.finite(tolerance_years) || tolerance_years < 0) {
    stop("tolerance_years should be a single non-negative number", call. = FALSE)
  }

  input <- gnrs_check_input(political_division_dataframe)

  dates <- if (history == "at_date") {
    if (!"date" %in% names(political_division_dataframe)) {
      message("history = \"at_date\" but no date column: former countries are matched without a date check.")
      NULL
    } else {
      gnrs_parse_record_date(political_division_dataframe$date)
    }
  } else {
    NULL
  }

  # Alternative and superseded sub-national divisions (Swedish landskap, Watsonian
  # vice-counties, Norwegian counties after the 2018 and 2020 reforms): shipped
  # curation, nothing downloaded, so it is built on first use.
  if (!gnrs_is_built("altdiv", dir)) {
    if (!quiet) message("Building the alternative-division component (no download) ...")
    gnrs_build_altdiv(dir = dir, quiet = TRUE)
  }

  sources <- if (alternate_names) c("gnrs", "geonames") else "gnrs"
  if (!gnrs_require_sources(sources, dir = dir, build_missing = build_missing, quiet = quiet)) {
    return(invisible(NULL))
  }
  # The history component is assembled from the curation shipped with the package and
  # the user's own copy of CShapes (nothing derived from CShapes ships: it is CC BY-NC-SA
  # 4.0 and the package is MIT). With the cshapes package installed that downloads
  # nothing, so it happens on first use as it always did; without it CShapes has to be
  # downloaded, which follows build_missing like every other download.
  # When it cannot be prepared (a package missing, or a download declined), the
  # call goes on with current divisions only, and says so, rather than returning
  # nothing: the default build prepares the ordinary components only.
  if (history != "current" && !gnrs_is_built("history", dir)) {
    ready <- FALSE
    need <- c("sf", "countrycode")[!vapply(c("sf", "countrycode"), requireNamespace, logical(1), quietly = TRUE)]
    if (length(need)) {
      message("history = \"", history, "\" needs the ", paste(need, collapse = " and "),
              " package", if (length(need) > 1) "s" else "", ", which ",
              if (length(need) > 1) "are" else "is", " not installed.")
    } else if (!gnrs_is_built("cshapes", dir) && !requireNamespace("cshapes", quietly = TRUE) &&
               !gnrs_require_sources("cshapes", dir = dir, build_missing = build_missing, quiet = quiet)) {
      message("The CShapes data that history = \"", history, "\" needs was not built.")
    } else {
      if (!gnrs_is_built("cshapes", dir)) {
        if (!quiet) message("Building the CShapes component from the cshapes package (no download) ...")
        gnrs_build_cshapes(dir = dir, quiet = TRUE)
      }
      if (!quiet) message("Building the history component (no download) ...")
      gnrs_build_history(dir = dir, quiet = TRUE)
      ready <- TRUE
    }
    if (!ready) {
      message("Resolving against current political divisions only (history = \"current\").")
      history <- "current"
    }
  }
  if (!alternate_names && gnrs_is_built("geonames", dir)) {
    # Built but not wanted: the name table on disk includes the GeoNames
    # names, so they are set aside when loading
    bb <- gnrs_backbone(dir, quiet = quiet)
    bb <- gnrs_without_alternate_names(bb)
  } else {
    bb <- gnrs_backbone(dir, quiet = quiet)
  }
  # The assignment helpers read the backbone from the session cache, so a
  # backbone with the alternate names set aside must be what they see
  old <- gnrs_env$backbone
  gnrs_env$backbone <- bb
  on.exit(gnrs_env$backbone <- old, add = TRUE)

  # Resolution depends only on the three submitted names, so each distinct
  # combination is resolved once
  key <- paste(input$country, input$state_province, input$county_parish, sep = "\r")
  distinct <- !duplicated(key)
  u <- data.frame(
    country_verbatim = input$country[distinct],
    state_province_verbatim = input$state_province[distinct],
    county_parish_verbatim = input$county_parish[distinct],
    stringsAsFactors = FALSE
  )

  if (!quiet && nrow(u) > 0) {
    message("Resolving ", nrow(u), " distinct political division", if (nrow(u) == 1) "" else "s", " ...")
  }
  m <- match(key, key[distinct])
  if (history == "current") {
    resolved <- gnrs_resolve(u, bb, threshold = threshold)
    return(gnrs_build_output(resolved[m, , drop = FALSE], input, threshold))
  }

  r <- gnrs_resolve_history(u, m, dates, bb, dir = dir, threshold = threshold,
                            history = history, tolerance_years = tolerance_years,
                            alternate_names = alternate_names)
  out <- gnrs_build_output(r, input, threshold)
  chr <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
  out$entity_key <- chr(r$entity_key)
  out$is_historical <- r$is_historical
  out$entity_valid_from <- chr(r$entity_valid_from)
  out$entity_valid_to <- chr(r$entity_valid_to)
  out$successors <- chr(r$successors)
  out$subnational_resolved_in <- chr(r$subnational_resolved_in)
  out$subnational_status <- chr(r$subnational_status)
  out$date_check <- chr(r$date_check)
  out
}
