#' Delete the locally cached GNRS reference data
#'
#' Removes the downloaded reference data and everything derived from it, or
#' just one component of it.  The data can be downloaded again at any time
#' with \code{GNRS_local_build()}.
#'
#' @param dir Cache directory.  Defaults to the standard user cache location.
#' @param sources NULL, the default, removes everything.  Otherwise the
#'   components to remove, for instance \code{"gadm"} to go back to resolving
#'   against the service's own GADM identifiers; the reference tables are
#'   rederived from what remains, and a built \code{"history"} component is
#'   rebuilt against them, or removed along with \code{"cshapes"}, which it
#'   is derived from.
#' @param ask Ask for confirmation before deleting? Defaults to TRUE in an
#'   interactive session.
#' @return TRUE if anything was removed, FALSE otherwise, invisibly.
#' @export
#' @examples \dontrun{
#' GNRS_local_remove()
#'
#' # Drop the GADM layer only
#' GNRS_local_remove(sources = "gadm")
#' }
GNRS_local_remove <- function(dir = gnrs_cache_dir(), sources = NULL, ask = interactive()) {
  if (!dir.exists(dir)) {
    message("Nothing to remove; no cache directory at:
  ", dir)
    return(invisible(FALSE))
  }

  if (!is.null(sources)) {
    unknown <- setdiff(sources, names(gnrs_builtin_registry()))
    if (length(unknown) > 0) {
      message("Unknown source(s): ", paste(unknown, collapse = ", "))
      return(invisible(FALSE))
    }
    if ("gnrs" %in% sources) {
      # Everything else is derived from or filtered by the snapshot
      sources <- NULL
    }
  }

  files <- if (is.null(sources)) {
    list.files(dir, recursive = TRUE, full.names = TRUE)
  } else {
    unlist(lapply(sources, gnrs_source_files, dir = dir), use.names = FALSE)
  }
  size_mb <- round(sum(file.size(files), na.rm = TRUE) / 1024^2, 1)
  what <- if (is.null(sources)) "the local GNRS reference data" else paste(sources, collapse = ", ")

  if (ask) {
    answer <- readline(paste0("Delete ", what, " (", size_mb, " MB) in
  ", dir, "
? [y/N] "))
    if (!tolower(trimws(answer)) %in% c("y", "yes")) {
      message("Nothing removed.")
      return(invisible(FALSE))
    }
  }

  if (is.null(sources)) {
    unlink(dir, recursive = TRUE)
  } else {
    unlink(files)
    for (s in sources) unlink(gnrs_provenance_path(s, dir))
    if ("gadm" %in% sources) unlink(gnrs_gadm_archive_path(dir))
    # the history component is derived from CShapes and pruned against the
    # name table: it goes with CShapes, and is rebuilt when a name source goes
    if ("cshapes" %in% sources && !"history" %in% sources) {
      unlink(gnrs_source_files("history", dir))
      unlink(gnrs_provenance_path("history", dir))
    }
    if (gnrs_is_built("gnrs", dir)) {
      gnrs_finalize_reference(dir, quiet = TRUE)
      gnrs_assemble_names(dir, quiet = TRUE)
      if (any(c("gadm", "geonames") %in% sources) && gnrs_is_built("history", dir) && gnrs_is_built("cshapes", dir)) {
        gnrs_build_history(dir = dir, quiet = TRUE)
      }
    }
  }
  gnrs_forget_backbone()
  message("Removed ", size_mb, " MB from ", dir)
  invisible(TRUE)
}
