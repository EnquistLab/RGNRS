#' Citation for the GNRS method itself
#' @keywords internal
#' @noRd
gnrs_method_citation <- function() {
  paste(
    "Boyle B. L., Maitner B. S., Barbosa G. G. C., Sajja R. K., Feng X.,",
    "Merow C., Newman E. A., Park D. S., Roehrdanz P. R. & Enquist B. J.",
    "(2022). Geographic name resolution service: A tool for the",
    "standardization and indexing of world political division names, with",
    "applications to species distribution modeling. PLOS ONE 17(11):",
    "e0268162. https://doi.org/10.1371/journal.pone.0268162"
  )
}

#' Citation for this package
#'
#' Internal.  Uses the package's own citation where it is installed, and falls
#' back to building one from the description, so this works under
#' \code{devtools::load_all()} and in a checkout as well as from a library.
#' @keywords internal
#' @noRd
gnrs_package_citation <- function() {
  built <- suppressWarnings(tryCatch(
    {
      cit <- utils::citation("GNRS")
      trimws(paste(format(cit[1], style = "text"), collapse = " "))
    },
    error = function(e) NULL
  ))
  if (!is.null(built) && nzchar(built)) {
    return(gsub("[[:space:]]+", " ", built))
  }
  version <- suppressWarnings(tryCatch(
    as.character(utils::packageVersion("GNRS")),
    error = function(e) "development version"
  ))
  paste0(
    "Maitner B. & Boyle B. (", format(Sys.Date(), "%Y"), "). GNRS: Access the ",
    "Geographic Name Resolution Service. R package version ", version,
    ". https://github.com/EnquistLab/RGNRS"
  )
}

#' Render the citation table as BibTeX
#' @keywords internal
#' @noRd
gnrs_citations_bibtex <- function(out) {
  keys <- c(
    method = "boyle2022gnrs", software = "gnrs_r_package"
  )
  entries <- character(0)
  for (i in seq_len(nrow(out))) {
    what <- out$what[i]
    if (what == "method") {
      entries <- c(entries, paste0(
        "@article{", keys[["method"]], ",\n",
        "  author = {Boyle, Bradley L. and Maitner, Brian S. and Barbosa, George G. C. and ",
        "Sajja, Rohith K. and Feng, Xiao and Merow, Cory and Newman, Erica A. and ",
        "Park, Daniel S. and Roehrdanz, Patrick R. and Enquist, Brian J.},\n",
        "  title = {Geographic name resolution service: A tool for the standardization ",
        "and indexing of world political division names, with applications to species ",
        "distribution modeling},\n",
        "  journal = {PLOS ONE},\n  year = {2022},\n  volume = {17},\n  number = {11},\n",
        "  pages = {e0268162},\n  doi = {10.1371/journal.pone.0268162}\n}"
      ))
    } else if (what == "software") {
      entries <- c(entries, paste0(
        "@misc{", keys[["software"]], ",\n",
        "  title = {GNRS: Access the Geographic Name Resolution Service},\n",
        "  author = {Maitner, Brian and Boyle, Brad},\n",
        "  year = {", format(Sys.Date(), "%Y"), "},\n",
        "  note = {R package},\n",
        "  url = {https://github.com/EnquistLab/RGNRS}\n}"
      ))
    } else {
      key <- gsub("[^A-Za-z0-9]", "", paste0(out$name[i], out$version[i]))
      entries <- c(entries, paste0(
        "@misc{", key, ",\n",
        "  title = {", out$name[i], "},\n",
        "  note = {", out$citation[i], "}\n}"
      ))
    }
  }
  paste(entries, collapse = "\n\n")
}
