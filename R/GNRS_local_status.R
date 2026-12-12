#' Report on the locally cached GNRS reference data
#'
#' Shows each component of the local reference data, whether it has been built
#' for offline use, and for those that have, which version it is and how much
#' space it occupies.  A local result can be cited using the versions reported
#' here; \code{GNRS_local_citations()} assembles the citations.
#'
#' Components that have not been built are listed too, with \code{built} FALSE
#' and \code{download_mb} giving what fetching them would cost, so that this is
#' the one place to look to answer both "what did I resolve against" and "what
#' else could I use".  Build them with \code{GNRS_local_build()}.
#'
#' @param dir Cache directory.  Defaults to the standard user cache location.
#' @return A data.frame with one row per component.  \code{version} and
#'   \code{downloaded} describe what is installed and are NA for a component
#'   that has not been built.  For \code{"gnrs"} the version is the web
#'   service's database version and build date, so a local result can be
#'   compared with the service's results of the same vintage.  \code{size_mb}
#'   is what the component occupies on disk now; \code{download_mb} is what
#'   fetching it costs.
#' @seealso \code{\link{GNRS_local_build}}, \code{\link{GNRS_local_citations}}
#' @export
#' @examples {
#'   status <- GNRS_local_status()
#' }
GNRS_local_status <- function(dir = gnrs_cache_dir()) {
  registry <- gnrs_builtin_registry()
  sources <- names(registry)

  built <- vapply(sources, function(s) gnrs_is_built(s, dir), logical(1))

  provenance <- lapply(sources, function(s) {
    path <- gnrs_provenance_path(s, dir)
    if (file.exists(path)) readRDS(path) else NULL
  })
  names(provenance) <- sources

  from_record <- function(field, empty) {
    vapply(sources, function(s) {
      record <- provenance[[s]]
      if (!built[[s]] || is.null(record)) {
        return(empty)
      }
      value <- record[[field]]
      if (is.null(value) || length(value) == 0) empty else as.character(value)[1]
    }, empty)
  }

  size_mb <- vapply(
    sources,
    function(s) round(sum(file.size(gnrs_source_files(s, dir))) / 1024^2, 1),
    numeric(1)
  )

  out <- data.frame(
    source = sources,
    full_name = vapply(registry, function(x) x$full_name, character(1)),
    built = unname(built),
    version = unname(from_record("version", NA_character_)),
    downloaded = unname(from_record("downloaded", NA_character_)),
    size_mb = unname(size_mb),
    download_mb = vapply(registry, function(x) as.numeric(x$download_mb), numeric(1)),
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  absent <- out$source[!out$built]
  if (length(absent) == length(sources)) {
    message(
      "No local reference data built yet in:\n  ", dir,
      "\nRun GNRS_local_build() to set it up."
    )
  } else if (length(absent) > 0) {
    message(
      "Not built: ", paste(absent, collapse = ", "),
      ". Add with GNRS_local_build(", gnrs_source_arg(absent), ")."
    )
  }

  out
}
