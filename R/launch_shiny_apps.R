#' Launch the metadata Shiny app
#'
#' @param server_run Logical; if `TRUE`, runs the app in server mode (for
#'   hosting on a Shiny server).
#' @export
launch_metadata_app <- function(server_run = FALSE) {
  rlang::check_installed(
    c("bslib", "data.tree", "DT", "htmlwidgets", "httr", "leaflet", "rcrossref", "rhandsontable",
      "sass", "sf", "shiny", "shinyjs", "shinyTree", "shinyvalidate"),
    version = c("0.9.0", rep(NA, 13)),
    reason = "required to run the metadata Shiny app"
  )
  checkmate::assert_flag(server_run)
  options(rxs2tria.shinymeta.server_run = server_run)

  app_dir <- system.file("shiny_meta", package = "rxs2tria")
  if (app_dir == "") {
    cli::cli_abort("Could not find the Shiny app directory. Try reinstalling the package.")
  }
  shiny::runApp(app_dir)
}


#' Launch the ring flags Shiny app
#'
#' The app asks for the input data on start: the objects given in `data`,
#' `meta` and `profile`, files, or the example data. Only one window of the
#' app can hold data.
#'
#' The app returns the edited data when it is quit with "Quit app" or by
#' closing the browser tab. Assign the result to keep it, or use `.Last.value`
#' straight after the app quits. Saving to file in the app keeps the edits if the
#' app or the R session stops otherwise.
#'
#' @returns Invisibly, a list of the data loaded last: `data`, a [QWAdata]
#'   object with the rings with the ring flags and, if passed in `data`, the
#'   cells (else `NULL`); `meta`, the [QWAimages] or [QWAmetadata] object as
#'   loaded, with the `comment_handled` column if image comments were
#'   reviewed (`NULL` if none loaded); `profile`, the [QWAprofile] as loaded
#'   (or `NULL`). `NULL` if no data was loaded. Update the rings in R with
#'   `QWA_data$rings <- out$data$rings`.
#' @param data Optional [QWAdata] object with rings, to open the app with
#'   (the cells, if present, are not shown, only kept to save them).
#' @param meta Optional [QWAimages] or [QWAmetadata] object of the images
#'   (filters, image files, image comments). Requires `data`.
#' @param profile Optional sector [QWAprofile]. Requires `data`.
#' @param dir Folder to save to; defaults to the working directory.
#' @export
launch_flags_app <- function(data = NULL, meta = NULL, profile = NULL, dir = NULL) {
  if (is.null(data) && (!is.null(meta) || !is.null(profile))) {
    cli::cli_abort("{.arg meta} and {.arg profile} require {.arg data}.")
  }
  if (!is.null(data)) {
    validate_QWAdata(data)
    if (is.null(data$rings)) cli::cli_abort("{.arg data} has no rings.")
  }
  checkmate::assert_multi_class(meta, c("QWAimages", "QWAmetadata"), null.ok = TRUE)
  if (inherits(meta, "QWAmetadata")) validate_QWAmetadata(meta)
  if (inherits(meta, "QWAimages")) validate_QWAimages(meta)
  if (!is.null(profile)) {
    validate_QWAprofile(profile)
    if (attr(profile, "profile_type") != "sector") {
      cli::cli_abort("The flags app shows sector profiles only, {.arg profile} is a band profile.")
    }
  }
  if (!is.null(dir)) checkmate::assert_directory_exists(dir)

  rlang::check_installed(
    c("bslib", "collapse", "htmlwidgets", "plotly", "reactable",
      "rhandsontable", "sass", "shiny", "shinyFiles", "shinyjs", "shinyvalidate"),
    version = c("0.9.0", rep(NA, 10)),
    reason = "required to run the flags Shiny app"
  )
  app_dir <- system.file("shiny_flags", package = "rxs2tria")
  if (app_dir == "") {
    cli::cli_abort("Could not find the Shiny app directory. Try reinstalling the package.")
  }
  # flags_input = NULL removes the input of a previous launch
  shiny::shinyOptions(
    launch_wd = getwd(), launch_dir = dir,
    flags_input = if (!is.null(data)) list(data = data, meta = meta, profile = profile),
    flags_call = if (!is.null(data)) deparse1(match.call())
  )
  invisible(shiny::runApp(app_dir))
}
