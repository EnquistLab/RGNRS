#' Directory holding the local GNRS reference data
#'
#' The reference data is downloaded on demand rather than shipped with the
#' package, and is kept in the standard user cache directory so that it
#' survives package updates and can be removed with \code{GNRS_local_remove()}.
#'
#' @param create Should the directory be created if it does not exist?
#' @return Path to the cache directory.
#' @keywords internal
#' @noRd
gnrs_cache_dir <- function(create = FALSE) {
  dir <- getOption("GNRS.cache_dir", tools::R_user_dir("GNRS", which = "cache"))
  if (create && !dir.exists(dir)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  }
  dir
}

#' Data sources a local build can fetch
#'
#' Internal.  Three components can make up the local reference data; the first
#' two are built by default.
#'
#' \code{"gnrs"} is the web service's own reference tables, fetched through its
#' API: every country, state/province and county/parish it knows, with the
#' identifiers, standard names, codes and GADM identifiers it returns.  Using
#' the service's own tables rather than rebuilding them from GADM and GeoNames
#' means local results carry the same identifiers as results from the web
#' service, and can be joined to them.
#'
#' \code{"geonames"} is the alternate-names file published by GeoNames, from
#' which the service takes the names in other languages, abbreviations and
#' historical names that its alternate-name matching steps use.  The API does
#' not serve these, so they are fetched from the publisher.
#'
#' \code{"gadm"} is the current GADM release, fetched from GADM and laid over
#' the service's tables so that its identifiers and divisions are current.
#'
#' @return A named list of source definitions.
#' @keywords internal
#' @noRd
gnrs_builtin_registry <- function() {
  list(
    gnrs = list(
      source = "gnrs",
      full_name = "GNRS reference political divisions",
      publisher = "Botanical Information and Ecology Network",
      url = "https://gnrsapi.xyz/gnrs_api.php",
      license = "GPL-3 (software); GADM and GeoNames terms apply to the data",
      citation = paste(
        "Boyle B. L., Maitner B. S., Barbosa G. G. C., Sajja R. K., Feng X.,",
        "Merow C., Newman E. A., Park D. S., Roehrdanz P. R. & Enquist B. J.",
        "(2022). Geographic name resolution service: A tool for the",
        "standardization and indexing of world political division names,",
        "with applications to species distribution modeling. PLOS ONE 17(11):",
        "e0268162. https://doi.org/10.1371/journal.pone.0268162"
      ),
      # Approximate, for the message shown before a download is started: the
      # three API responses together, and the parquet files they become
      download_mb = 25,
      disk_mb = 6
    ),
    gadm = list(
      source = "gadm",
      full_name = "GADM administrative areas",
      publisher = "GADM",
      version = "4.1",
      url = "https://geodata.ucdavis.edu/gadm/gadm4.1/gadm_410-gpkg.zip",
      license = "Free for academic and other non-commercial use; redistribution and commercial use need permission (gadm.org/license.html)",
      citation = "GADM (2022). Database of Global Administrative Areas, version 4.1. https://gadm.org/",
      # The world GeoPackage; only the attributes of levels 0 to 2 are kept,
      # a few megabytes.  Extracting it needs about twice its size free.
      download_mb = 1400,
      disk_mb = 5
    ),
    geonames = list(
      source = "geonames",
      full_name = "GeoNames alternate names",
      publisher = "GeoNames",
      url = "https://download.geonames.org/export/dump/alternateNamesV2.zip",
      license = "CC BY 4.0",
      citation = "GeoNames (geonames.org). Alternate names. https://www.geonames.org/",
      # The archive is about 195 MB; only the rows for the reference political
      # divisions are kept, which is a few megabytes
      download_mb = 195,
      disk_mb = 8
    ),
    history = list(
      source = "history",
      full_name = "Historical political divisions (entities, names, lineage)",
      publisher = "Botanical Information and Ecology Network",
      url = "shipped with the package",
      license = "Curated tables: package licence; names from GeoNames (CC BY 4.0), CShapes 2.0 (CC BY-NC-SA 4.0), Unicode CLDR, ISO 3166-3 (Debian iso-codes)",
      citation = paste(
        "Historical country entities, names and lineage compiled for GNRS from CShapes 2.0",
        "(Schvitz et al. 2022, Journal of Conflict Resolution 66: 144-161), GeoNames, Unicode CLDR",
        "and ISO 3166-3."
      ),
      # Built from tables shipped with the package; nothing is downloaded
      download_mb = 0,
      disk_mb = 1
    ),
    altdiv = list(
      source = "altdiv",
      full_name = "Alternative and superseded sub-national divisions",
      publisher = "Botanical Information and Ecology Network",
      url = "shipped with the package",
      license = "Curated tables: package licence",
      citation = paste(
        "Alternative and superseded sub-national divisions compiled for GNRS:",
        "Swedish landskap, lappmarker and lan name forms; Watsonian vice-counties of",
        "Britain and Ireland; Norwegian counties of the 2018 and 2020 reforms."
      ),
      # Built from tables shipped with the package; nothing is downloaded
      download_mb = 0,
      disk_mb = 1
    ),
    cshapes = list(
      source = "cshapes",
      full_name = "CShapes 2.0 historical state boundaries",
      publisher = "International Conflict Research, ETH Zurich",
      version = "2.0",
      url = "https://icr.ethz.ch/data/cshapes/CShapes-2.0.geojson",
      license = "CC BY-NC-SA 4.0",
      citation = paste(
        "Schvitz G., Girardin L., Ruegger S., Weidmann N. B., Cederman L.-E. & Gleditsch K. S.",
        "(2022). Mapping the International System, 1886-2019: The CShapes 2.0 Dataset.",
        "Journal of Conflict Resolution 66(1): 144-161."
      ),
      # Read from the cshapes package when installed; otherwise the GeoJSON
      download_mb = 60,
      disk_mb = 25
    ),
    points = list(
      source = "points",
      full_name = "GeoNames coordinates",
      publisher = "GeoNames",
      url = "https://download.geonames.org/export/dump/allCountries.zip",
      license = "CC BY 4.0",
      citation = "GeoNames (geonames.org). All countries. https://www.geonames.org/",
      # The whole GeoNames gazetteer, about 400 MB; only the latitude and
      # longitude of the reference political divisions are kept, under a
      # megabyte.  Used to check the GADM links against the geometry.
      download_mb = 400,
      disk_mb = 1
    )
  )
}

#' Paths of the files a built source consists of
#'
#' Internal.  Everything a source writes is prefixed with its name.  The
#' \code{.gz.parquet} suffix records the codec, so the files are self-describing
#' to anything else that reads them.
#'
#' The snapshot fetched from the API is kept as it came, and the reference
#' tables the resolver reads are derived from it, with the GADM layer applied
#' where one has been built.  That is what lets either component be rebuilt
#' or removed on its own.
#' @keywords internal
#' @noRd
gnrs_snapshot_path <- function(table, dir = gnrs_cache_dir()) {
  file.path(dir, paste0("gnrs-api-", table, ".gz.parquet"))
}

#' @keywords internal
#' @noRd
gnrs_reference_path <- function(table, dir = gnrs_cache_dir()) {
  file.path(dir, paste0("gnrs-", table, ".gz.parquet"))
}

#' Names the GADM layer contributes, written when the reference is derived
#' @keywords internal
#' @noRd
gnrs_gadm_names_path <- function(dir = gnrs_cache_dir()) {
  file.path(dir, "gnrs-gadm-names.gz.parquet")
}

#' @keywords internal
#' @noRd
gnrs_altnames_path <- function(dir = gnrs_cache_dir()) {
  file.path(dir, "geonames-altnames.gz.parquet")
}

#' The coordinates of the reference divisions, from GeoNames
#' @keywords internal
#' @noRd
gnrs_points_path <- function(dir = gnrs_cache_dir()) {
  file.path(dir, "points-coordinates.gz.parquet")
}

#' Distances from each division's point to the GADM polygon it was linked
#' to, measured while the GeoPackage was on disk
#' @keywords internal
#' @noRd
gnrs_gadm_distances_path <- function(dir = gnrs_cache_dir()) {
  file.path(dir, "gadm-distances.gz.parquet")
}

#' Path of the assembled name table
#'
#' Internal.  The upstream name tables (\code{country_name},
#' \code{state_province_name}, \code{county_parish_name}) are derived from the
#' reference tables and the GeoNames alternate names together, so they are
#' rebuilt whenever either component is built and stored as one file.
#' @keywords internal
#' @noRd
gnrs_names_path <- function(dir = gnrs_cache_dir()) {
  file.path(dir, "gnrs-names.gz.parquet")
}

#' @keywords internal
#' @noRd
gnrs_provenance_path <- function(source, dir = gnrs_cache_dir()) {
  file.path(dir, paste0(source, "-provenance.rds"))
}

#' Has a source been built?
#'
#' Internal.  Built means the tables the resolver reads exist, not that a
#' download completed: an interrupted build can leave one without the other.
#' @keywords internal
#' @noRd
gnrs_is_built <- function(source, dir = gnrs_cache_dir()) {
  switch(source,
    gnrs = all(file.exists(gnrs_snapshot_path(
      c("country", "state_province", "county_parish"), dir
    ))),
    # the GVS package shares this cache and has written a table of the same
    # name with fewer columns: only one this package can use counts
    gadm = gnrs_gadm_table_ok(gnrs_gadm_path(dir)),
    geonames = file.exists(gnrs_altnames_path(dir)),
    points = file.exists(gnrs_points_path(dir)),
    # every table the resolver reads, so an interrupted build is rebuilt
    history = all(file.exists(gnrs_history_path(c("entities", "names", "lineage", "periods"), dir))),
    cshapes = file.exists(gnrs_cshapes_versions_path(dir)) && file.exists(gnrs_cshapes_geom_path(dir)),
    altdiv = all(file.exists(gnrs_altdiv_path(c("units", "names", "extent"), dir))),
    FALSE
  )
}

#' Files a source occupies in the cache
#' @keywords internal
#' @noRd
gnrs_source_files <- function(source, dir = gnrs_cache_dir()) {
  if (!dir.exists(dir)) {
    return(character(0))
  }
  files <- list.files(dir, pattern = paste0("^", source, "-"), full.names = TRUE)
  dirs <- files[dir.exists(files)]
  c(files[!dir.exists(files)], list.files(dirs, full.names = TRUE, recursive = TRUE))
}

#' How a set of source names would be written in a call
#' @keywords internal
#' @noRd
gnrs_source_arg <- function(sources) {
  quoted <- paste0('"', sources, '"')
  if (length(quoted) == 1) quoted else paste0("c(", paste(quoted, collapse = ", "), ")")
}

#' Default value for NULL
#' @keywords internal
#' @noRd
`%||%` <- function(x, y) if (is.null(x)) y else x
