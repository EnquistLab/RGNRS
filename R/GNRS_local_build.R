#' Build the local GNRS reference data
#'
#' Downloads the reference data the Geographic Name Resolution Service resolves
#' against and prepares it for offline use.  This needs to be done once;
#' afterwards \code{GNRS_local()} works with no internet connection.  The data
#' is kept in the standard user cache directory, and can be removed again with
#' \code{GNRS_local_remove()}.
#'
#' Two components are fetched by default, and five more can be added.
#' \code{"gnrs"} is the web service's own
#' reference tables of countries, states/provinces and counties/parishes,
#' fetched through its API in a few small requests: every political division it
#' knows, with the identifiers, standard names, codes and GADM identifiers it
#' returns.  Because the local copy is the service's own reference, local results
#' carry the same identifiers as results from the web service.
#' \code{"geonames"} is the alternate-names file from GeoNames, about 195 MB,
#' from which the service takes the names in other languages, abbreviations and
#' historical names its alternate-name matching uses; the API does not serve
#' these, so they are fetched from the publisher and only the rows for the
#' reference political divisions are kept, a few megabytes.  Without it,
#' matching is confined to standard names and codes, so it is built by default.
#'
#' \code{"gadm"} lays the current release of GADM over the service's tables.
#' The service's reference was built from GADM 3.6 in 2020 and grows more out
#' of date as time passes; this component fetches the current GADM divisions
#' from the publisher (the world GeoPackage, about 1.4 GB, of which only the
#' names and codes of levels 0 to 2 are kept; reading it needs the RSQLite
#' package), links each to the service's
#' division it corresponds to, by GADM identifier, HASC code or name, and adds
#' those with no counterpart as new divisions.  Linked divisions keep the
#' service's identifiers, so results remain joinable with the service's; new
#' ones are numbered above every existing identifier, as the service's own
#' build numbers its GADM additions, and are local to your build.  The
#' \code{gid_0}, \code{gid_1} and \code{gid_2} columns then refer to the
#' GADM version built, and GADM's names and alternate names take part in
#' matching.  It is not built by default because it changes what a result
#' means: build it when you want current GADM identifiers or coverage of
#' divisions the service lacks, and remove it again with
#' \code{GNRS_local_remove(sources = "gadm")}.
#'
#' \code{"points"} is GeoNames' own latitude and longitude for every reference
#' division, taken from its full gazetteer (about 400 MB, of which under a
#' megabyte is kept).  It serves one purpose: when it has been built and the
#' sf package is installed, the \code{"gadm"} build checks every link it
#' makes against the geometry, measuring the distance from the division's
#' point to the polygon it was linked to, and withdraws a link that rests on
#' an identifier or a code alone when the point lies more than 25 km away.
#' A link whose names agree outright is kept whatever the point says, since
#' GeoNames places its points near an edge often enough.  Build it before
#' \code{"gadm"} (the order is arranged whatever order is given).
#'
#' \code{"cshapes"} and \code{"history"} serve the historical modes of
#' \code{GNRS_local()}.  The first is CShapes 2.0, the boundaries of every
#' independent state and dependency from 1886 to 2019, read from the
#' \code{cshapes} package when it is installed and otherwise downloaded from
#' its publisher (about 60 MB; CC BY-NC-SA 4.0, so nothing derived from it
#' ships with the package).  The second assembles the historical entities,
#' their names, codes and lineage from tables shipped with the package and
#' from CShapes, and prunes its names against the current name table, so it
#' is built last and rebuilt whenever a component it draws on is rebuilt.
#' Asking for \code{"history"} builds \code{"cshapes"} if it is missing.
#'
#' Each component is recorded with its version, so that results obtained locally
#' can be cited as precisely as results from the web service.  Use
#' \code{GNRS_local_status()} to see what has been built.
#'
#' @param sources Character vector of components to build: \code{"gnrs"},
#'   \code{"geonames"} (the two defaults), \code{"points"}, \code{"gadm"},
#'   and, for \code{GNRS_local()}'s historical modes, \code{"cshapes"} (the
#'   CShapes 2.0 boundaries of former countries, from the \code{cshapes}
#'   package when it is installed, otherwise a 60 MB download) and
#'   \code{"altdiv"} (alternative and superseded sub-national divisions, from
#'   curation shipped with the package: nothing is downloaded, and
#'   \code{GNRS_local()} builds it on first use) and
#'   \code{"history"} (the historical entities, names and lineage, assembled
#'   from tables shipped with the package and from CShapes, which it builds if
#'   it is missing).  The other components are layered on or filtered to the
#'   service's tables, so \code{"gnrs"} is built first if it is missing
#'   whatever is asked for.
#' @param dir Cache directory. Defaults to the standard user cache location.
#' @param overwrite Re-download and rebuild even if the data is already present?
#' @param keep_archive Keep the downloaded GeoNames and GADM archives after
#'   building?  They are not needed for matching and are far larger than what
#'   is kept from them, so they are deleted by default.  Keep them if you
#'   expect to rebuild.
#' @param url URL of the GNRS API, from which the reference tables are fetched.
#' @param quiet Suppress progress messages?
#' @return The output of \code{GNRS_local_status()}, invisibly.
#' @note The reference tables come from the web service, whose data is in turn
#'   built from GADM, GeoNames and Natural Earth; the alternate names come from
#'   GeoNames.  Please cite them alongside the GNRS;
#'   \code{GNRS_local_citations()} assembles the citations.
#' @seealso \code{\link{GNRS_local}}, \code{\link{GNRS_local_status}}
#' @export
#' @examples \dontrun{
#' # One-off setup; needs an internet connection and a few minutes
#' GNRS_local_build()
#'
#' # The reference tables alone: quick, but no alternate names
#' GNRS_local_build("gnrs")
#'
#' # Add the current GADM release on top of the service's tables
#' GNRS_local_build("gadm")
#'
#' # See what is available offline
#' GNRS_local_status()
#' }
GNRS_local_build <- function(sources = c("gnrs", "geonames"),
                             dir = gnrs_cache_dir(create = TRUE),
                             overwrite = FALSE,
                             keep_archive = FALSE,
                             url = "https://gnrsapi.xyz/gnrs_api.php",
                             quiet = FALSE) {
  registry <- gnrs_builtin_registry()
  unknown <- setdiff(sources, names(registry))
  if (length(unknown) > 0) {
    message(
      "Unknown source(s): ", paste(unknown, collapse = ", "),
      ". Options are: ", paste(names(registry), collapse = ", ")
    )
    return(invisible(NULL))
  }

  # CShapes and the alternative divisions stand alone; everything else is
  # layered on or filtered to the service's tables
  dependent <- setdiff(sources, c("cshapes", "altdiv"))
  if (length(dependent) && !"gnrs" %in% sources && !gnrs_is_built("gnrs", dir)) {
    if (!quiet) {
      message("The other components are layered on the service's reference tables, so 'gnrs' is built first.")
    }
    sources <- c("gnrs", sources)
  }
  # The reference tables come first whatever order was given, then the
  # alternate names and the coordinates, then the GADM layer, whose linking
  # uses the alternate names and the coordinates when it has them
  # The history component checks its names against the assembled name table, so it
  # is built last; CShapes geometry is independent of the other components
  history_wanted <- "history" %in% sources
  cshapes_wanted <- "cshapes" %in% sources
  altdiv_wanted <- "altdiv" %in% sources
  sources <- intersect(c("gnrs", "geonames", "points", "gadm"), sources)

  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  }

  # the history component prunes its names against the assembled name table,
  # so it is rebuilt when any component that table draws on was rebuilt here
  dependency_rebuilt <- FALSE
  for (source in sources) {
    if (gnrs_is_built(source, dir) && !overwrite) {
      if (!quiet) message("Source '", source, "' is already built; skipping.")
      if (source == "geonames") {
        gnrs_tidy_archive(dir = dir, keep_archive = keep_archive, quiet = quiet)
      }
      if (source == "gadm") {
        gnrs_tidy_gadm_archive(dir = dir, keep_archive = keep_archive, quiet = quiet)
      }
      if (source == "points") {
        gnrs_tidy_points_archive(dir = dir, keep_archive = keep_archive, quiet = quiet)
      }
      reference <- gnrs_reference_path(c("country", "state_province", "county_parish"), dir)
      if (source %in% c("gnrs", "gadm") && !all(file.exists(reference))) {
        gnrs_finalize_reference(dir = dir, quiet = quiet)
      }
      next
    }

    dependency_rebuilt <- TRUE
    if (source == "gnrs") {
      gnrs_build_reference(dir = dir, url = url, quiet = quiet)
    } else if (source == "gadm") {
      gnrs_build_gadm(dir = dir, overwrite = overwrite, keep_archive = keep_archive, quiet = quiet)
    } else if (source == "points") {
      gnrs_build_points(dir = dir, overwrite = overwrite, keep_archive = keep_archive, quiet = quiet)
    } else {
      gnrs_build_altnames(dir = dir, overwrite = overwrite, keep_archive = keep_archive, quiet = quiet)
    }
    # The reference tables are derived from the snapshot and the GADM layer,
    # whose linking reads the alternate names, so they are rederived after
    # any of the three
    if (source %in% c("gnrs", "gadm") || gnrs_is_built("gadm", dir)) {
      gnrs_finalize_reference(dir = dir, quiet = quiet)
    }
    if (!quiet) message("Built '", source, "'.")
  }

  # The name table draws on every component, so it is reassembled after any
  # build
  if (gnrs_is_built("gnrs", dir)) {
    gnrs_assemble_names(dir = dir, quiet = quiet)
  }
  # the history component is derived from CShapes at build time, so it needs CShapes
  # built even when only "history" was asked for (without rebuilding an existing copy)
  cshapes_rebuilt <- FALSE
  if ((cshapes_wanted && (overwrite || !gnrs_is_built("cshapes", dir))) ||
      (history_wanted && !gnrs_is_built("cshapes", dir))) {
    gnrs_build_cshapes(dir = dir, quiet = quiet)
    cshapes_rebuilt <- TRUE
  }
  # a history component already built is derived from the CShapes and the
  # name table that were just replaced, so it is rebuilt with them
  if ((history_wanted && (overwrite || !gnrs_is_built("history", dir))) ||
      ((cshapes_rebuilt || dependency_rebuilt) && gnrs_is_built("history", dir))) {
    if (!quiet) message("Building the history component ...")
    gnrs_build_history(dir = dir, quiet = quiet)
  }
  # Alternative and superseded sub-national divisions: shipped curation, nothing
  # downloaded and nothing derived from another component, so it stands alone.
  if (altdiv_wanted && (overwrite || !gnrs_is_built("altdiv", dir))) {
    if (!quiet) message("Building the alternative-division component ...")
    gnrs_build_altdiv(dir = dir, quiet = quiet)
  }
  gnrs_forget_backbone()

  status <- suppressMessages(GNRS_local_status(dir))
  if (!quiet && any(status$built)) {
    message(
      "\nLocal reference data ready. Please cite the sources listed by ",
      "GNRS_local_citations()."
    )
  }
  invisible(status)
}
