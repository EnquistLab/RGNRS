#' Check the submitted data.frame and put it in a standard form
#'
#' Internal.  The same checks as \code{GNRS()}: a data.frame with the four
#' template columns, and identifiers that are either all missing (in which case
#' they are numbered) or unique.  Missing names become "".
#'
#' @return A data.frame of \code{user_id}, \code{country}, \code{state_province},
#'   \code{county_parish}, all character.
#' @keywords internal
#' @noRd
gnrs_check_input <- function(df) {
  wanted <- c("user_id", "country", "state_province", "county_parish")
  present <- wanted %in% names(df)
  if (!all(present[-1])) {
    stop(
      "political_division_dataframe should have the columns country, ",
      "state_province and county_parish (see GNRS_template()); missing: ",
      paste(wanted[-1][!present[-1]], collapse = ", "),
      call. = FALSE
    )
  }
  if (!"user_id" %in% names(df)) {
    df$user_id <- NA
  }
  n <- nrow(df)
  ids <- df$user_id
  if (n > 0 && all(is.na(ids))) {
    ids <- seq_len(n)
  }
  ids <- as.character(ids)
  if (any(duplicated(ids))) {
    stop("user_id should be either null or populated by unique values", call. = FALSE)
  }

  as_name <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    enc2utf8(x)
  }
  data.frame(
    user_id = ids,
    country = as_name(df$country),
    state_province = as_name(df$state_province),
    county_parish = as_name(df$county_parish),
    stringsAsFactors = FALSE
  )
}

#' Assemble the output in the web service's layout
#'
#' Internal.  The columns, their order and their empty-value conventions are
#' those of the web service's response, so that code written for
#' \code{GNRS()} reads the result.
#' @keywords internal
#' @noRd
gnrs_build_output <- function(r, input, threshold) {
  chr <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    x
  }
  poldiv_full <- paste(
    trimws(input$country), trimws(input$state_province), trimws(input$county_parish),
    sep = "@"
  )
  out <- data.frame(
    poldiv_full = poldiv_full,
    country_verbatim = input$country,
    state_province_verbatim = input$state_province,
    state_province_verbatim_alt = chr(r$state_province_verbatim_alt),
    county_parish_verbatim = input$county_parish,
    county_parish_verbatim_alt = chr(r$county_parish_verbatim_alt),
    country = chr(r$country),
    state_province = chr(r$state_province),
    county_parish = chr(r$county_parish),
    country_id = chr(r$country_id),
    state_province_id = chr(r$state_province_id),
    county_parish_id = chr(r$county_parish_id),
    country_iso = chr(r$country_iso),
    state_province_iso = chr(r$state_province_iso),
    county_parish_iso = chr(r$county_parish_iso),
    geonameid = chr(r$geonameid),
    gid_0 = chr(r$gid_0),
    gid_1 = chr(r$gid_1),
    gid_2 = chr(r$gid_2),
    match_method_country = chr(r$match_method_country),
    match_method_state_province = chr(r$match_method_state_province),
    match_method_county_parish = chr(r$match_method_county_parish),
    match_score_country = r$match_score_country,
    match_score_state_province = r$match_score_state_province,
    match_score_county_parish = r$match_score_county_parish,
    threshold_fuzzy = rep(threshold, nrow(r)),
    overall_score = r$overall_score,
    poldiv_submitted = chr(r$poldiv_submitted),
    poldiv_matched = chr(r$poldiv_matched),
    match_status = chr(r$match_status),
    user_id = input$user_id,
    stringsAsFactors = FALSE
  )
  # A declared division belonging to another division system, recognised as itself
  # rather than forced onto the nearest GADM unit. Appended after the service's own
  # columns, as the history component's are: extent_known says whether the GADM units
  # it covers are known, and so whether a coordinate can be checked against it.
  out$alt_division <- chr(r$alt_division)
  out$alt_division_system <- chr(r$alt_division_system)
  out$alt_division_level <- chr(r$alt_division_level)
  out$alt_division_extent_known <- r$alt_division_extent_known
  rownames(out) <- NULL
  out
}
