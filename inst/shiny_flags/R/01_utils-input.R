# create the modal for input source selection; with launch data (cf.
# launch_flags_app()), its option comes first
input_source_modal <- function(ns, launch_input = NULL){
  shiny::modalDialog(
    title = "Select input source",
    shiny::tagList(
      shiny::tags$p(shiny::icon("circle-info"), shiny::tags$em(
        "Only one window of the app can hold data. To work in the browser instead
         of the viewer, open a browser window of the app and load the data there."
      )),
      shiny::radioButtons(
        ns("load_type"),
        label = NULL,
        choices = c(
          if (!is.null(launch_input)) c("Load data passed from R session" = "launch"),
          "Load data from files" = "folder",
          "Load example data" = "example")
      ),
      shiny::hr(),
      shiny::uiOutput(ns("load_details_ui")) # dynamic
    ),
    footer = shiny::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton(ns("confirm_input"), "Proceed", class = "btn-secondary")
    )
  )
}

# create modal with confirm inputs overwrite warning
input_warning_modal <- function(ns) {
  shiny::modalDialog(
    title = "Warning",
    "This action overwrites any existing inputs provided in the app,
     including any unsaved edits. Are you sure you want to proceed?",
    footer = shiny::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton(ns("confirm_overwrite"), "Proceed", class = "btn-secondary")
    )
  )
}

# create the call of launch_flags_app() / folder choice / example data
# (dynamic part of load_details_ui)
build_launch_info <- function(launch_call) {
  shiny::tagList(
    shiny::tags$p("Data will be loaded according to your launch call:"),
    shiny::tags$code(launch_call))
}
build_folder_inputs <- function(ns) {
  shiny::tagList(
    folder_row(ns("folder"), ns("folder_path"), "Select folder with the QWA files"),
    shiny::uiOutput(ns("folder_files_ui"))
  )
}

# folder field with the chosen path (cf. folder_path_ui()) and a folder
# picker button (shinyFiles, cf. shinyDirChoose() in flags_server()), for the
# load and save modals
folder_row <- function(btn_id, path_id, title) {
  shiny::tagList(
    shiny::tags$label("Folder", class = "control-label"),
    shiny::div(
      class = "input-group mb-3",
      shiny::div(class = "form-control text-truncate",
                 shiny::uiOutput(path_id, inline = TRUE)),
      shinyFiles::shinyDirButton(btn_id, "Choose folder", title,
                                 icon = shiny::icon("folder-open"))
    )
  )
}

# chosen path in the folder field, cut at the start if too long (cf.
# inst/shiny_theme/theme.scss), the full path on hover
folder_path_ui <- function(path) {
  if (is.null(path)) return("No folder chosen")
  bslib::tooltip(
    shiny::div(class = "path-start-ellipsis", shiny::tags$bdi(dir = "ltr", path)),
    path
  )
}
build_example_inputs <- function(ns) {
  shiny::tags$p(
    "Using example dataset attached to package",
    shiny::tags$code("rxs2tria")
  )
}

#' Read the source objects from files
#' @param path_rings Path to the rings file
#' @param path_meta Path to the images metadata file: a QWAmetadata
#'   `.json(.gz)` or a QWAimages `.csv(.gz)` file, or `NULL`
#' @param path_prf Path to the sector profile file, or `NULL`
#' @return A list of the source objects: `data` (QWAdata with rings), `meta`
#'   (QWAmetadata or QWAimages) and `profile` (QWAprofile), `NULL` if absent,
#'   and `files`, the paths of the files read
read_input_files <- function(path_rings, path_meta = NULL, path_prf = NULL) {
  if (!shiny::isTruthy(path_rings)) {
    stop("Choose a folder with a rings file (..._QWArings.csv(.gz)).", call. = FALSE)
  }
  meta <- NULL
  if (shiny::isTruthy(path_meta)) {
    meta <- if (grepl("\\.json(\\.gz)?$", path_meta, ignore.case = TRUE)) {
      rxs2tria::read_QWAmetadata(path_meta)
    } else {
      rxs2tria::read_QWAimages(path_meta)
    }
  }
  list(
    data = rxs2tria::read_QWAdata(file_rings = path_rings),
    meta = meta,
    profile = if (shiny::isTruthy(path_prf)) rxs2tria::read_QWAprofile(path_prf),
    files = purrr::keep(list(rings = path_rings, meta = path_meta, profile = path_prf),
                        shiny::isTruthy)
  )
}

# preselected files of a folder (cf. rxs2tria:::find_qwa_files()): of the
# dataset prefixes with rings, the one with the most file types (then the
# newest), or the given one (key, "" for no prefix); its newest file per type,
# a QWAmetadata before a QWAimages file (NA if none)
preselect_files <- function(qwa_files, key = NULL) {
  files <- qwa_files |>
    dplyr::mutate(
      key = dplyr::coalesce(.data$prefix, ""),
      kind = dplyr::if_else(.data$type %in% c("metadata", "images"), "meta", .data$type)
    ) |>
    dplyr::filter(.data$kind %in% c("rings", "meta", "profile"))
  if (is.null(key) && any(files$kind == "rings")) {
    best <- files |>
      dplyr::group_by(.data$key) |>
      dplyr::filter(any(.data$kind == "rings")) |>
      dplyr::summarise(n_kinds = dplyr::n_distinct(.data$kind), newest = max(.data$mtime)) |>
      dplyr::arrange(dplyr::desc(.data$n_kinds), dplyr::desc(.data$newest))
    key <- best$key[1]
  }
  sel <- files |>
    dplyr::filter(.data$key %in% .env$key) |>
    dplyr::arrange(.data$type != "metadata", dplyr::desc(.data$mtime))
  purrr::map(c(rings = "rings", meta = "meta", profile = "profile"),
             \(k) sel$file[sel$kind == k][1])
}

#' Get the working data frames of the app from the source objects
#'
#' The column types come from the package constructors (schemas).
#' @param src List of the source objects (cf. `read_input_files()`)
#' @return A named list with three data frames: prf_data, rings_data,
#' rxsmeta_data
prepare_input <- function(src, specs = input_specs){
  if (is.null(src$profile)) {
    prf_data_in <- NULL
  } else {
    if (attr(src$profile, "profile_type") != "sector") {
      stop("The flags app shows sector profiles only, the profile is a band profile.",
           call. = FALSE)
    }
    # remove any of the count columns (except sector_n),
    # keep only required and measurements (assumed numeric)
    prf_data_in <- src$profile |>
      tibble::as_tibble() |>
      dplyr::select(dplyr::all_of(names(specs$prf_data$req_cols)),
                    dplyr::where(is.numeric) & !dplyr::ends_with("_N"))
  }

  # missing required columns are reported in validate_input_dfs()
  rings_data_in <- tibble::as_tibble(src$data$rings)

  if (is.null(src$meta)) {
    rxsmeta_data_in <- NULL
  } else {
    rxsmeta_data_in <- if (inherits(src$meta, "QWAmetadata")) src$meta$images else src$meta
    if (nrow(rxsmeta_data_in) == 0) {
      stop("The images metadata has no images.", call. = FALSE)
    }
    rxsmeta_data_in <- tibble::as_tibble(rxsmeta_data_in)
    # no species filter without species codes
    if ("species_code" %in% names(rxsmeta_data_in) && all(is.na(rxsmeta_data_in$species_code))) {
      rxsmeta_data_in$species_code <- NULL
    }
  }

  return(
    setNames(
      list(prf_data_in, rings_data_in, rxsmeta_data_in),
      c("prf_data", "rings_data", "rxsmeta_data")
    )
  )
}

# check input dfs and throw error if not all checks passed
validate_input_dfs <- function(prf_data_in, rings_data_in,
                               specs = input_specs){
  missing_cols <- setdiff(names(specs$rings_data$req_cols), names(rings_data_in))
  if (length(missing_cols) > 0) {
    hint <- if (any(missing_cols %in% auto_flags)) {
      " Run rxs2tria::complete_QWAdata() on the full data (cells and rings) to set the automatic ring flags."
    }
    stop("Missing required column(s) in the rings data: ", toString(missing_cols),
         ".", hint, call. = FALSE)
  }

  # automatic ring flags (rxs2tria::complete_QWAdata()) set for all rings, and
  # consistent duplicate flags (keys and types are checked by the package
  # constructors)
  if (nrow(rings_data_in) == 0) stop("The rings data has no rows.", call. = FALSE)
  rxs2tria:::check_flags_na(rings_data_in, strict = TRUE)
  rxs2tria:::check_duplicate_flags(rings_data_in, strict = TRUE)

  n_meas_cols <- rings_data_in |>
    dplyr::select(dplyr::where(is.numeric), -year) |> ncol()

  if (!is.null(prf_data_in)) {
    # ensure at least one measurement column with some data
    checkmate::assert_data_frame(
      prf_data_in |> dplyr::select(-names(specs$prf_data$req_cols)),
      min.cols = 1, all.missing = FALSE
    )

    n_meas_cols_prf <- prf_data_in |>
      dplyr::select(dplyr::where(is.numeric), -year, -sector_n) |> ncol()
    n_meas_cols <- n_meas_cols + n_meas_cols_prf

    # profile rings (image_label, year) must be a subset of the rings data
    rxs2tria:::check_rows_in_rings(
      prf_data_in, rings_data_in, "a profile", strict = TRUE,
      hint = "Recalculate the profiles from the data."
    )
  }

  checkmate::assert_true(n_meas_cols > 0)

  invisible(TRUE)
}

# check rxsmeta df against rings data: all rings images in the metadata (else
# abort), images of the metadata without rings ignored (warning); unique and
# complete labels are checked by the package constructors
validate_rxsmeta_df <- function(rxsmeta_data_in, rings_data_in) {
  if (is.null(rxsmeta_data_in)) return(NULL)

  rxs2tria:::check_images_in_meta(
    unique(rings_data_in$image_label), rxsmeta_data_in, "rings", strict = TRUE,
    hint = "Choose matching images metadata, or load without (None)."
  )
  # the species filter needs a code for every image
  if ("species_code" %in% names(rxsmeta_data_in) && anyNA(rxsmeta_data_in$species_code)) {
    stop("The images metadata has images without species_code.", call. = FALSE)
  }

  extra <- setdiff(rxsmeta_data_in$image_label, rings_data_in$image_label)
  if (length(extra) > 0) {
    warning(length(extra), " image(s) in images metadata without rings data are ignored: ",
            paste0(toString(utils::head(extra, 5)), if (length(extra) > 5) ", ..."),
            call. = FALSE)
  }

  rxsmeta_data_in
}

# collection of helpers to derive rings_data_org from input rings_data:
# initialize or coerce logical flag columns (NA → FALSE)
init_flag_columns <- function(df, flag_cols = all_flags) {
  new_flags <- setdiff(flag_cols, names(df))
  df[new_flags] <- FALSE

  df |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(flag_cols),
      \(x) tidyr::replace_na(as.logical(x), FALSE)
    ))
}

# initialize or coerce comments/affected_tissue columns to character
init_char_columns <- function(df) {
  new_cols <- setdiff(c("affected_tissue","comment"), names(df))
  df[new_cols] <- NA_character_

  df <- df |>
    dplyr::mutate(
      comment = as.character(comment),
      affected_tissue = tolower(as.character(affected_tissue))
    )

  invalid_tissue <- (
    !is.na(df$affected_tissue) &
      !df$affected_tissue %in% c("all","ew","lw",""))
  if (any(invalid_tissue)) {
    shiny::showNotification(
      "Affected tissue values not in ['ew','lw','all'] converted to NA",
      type = "warning"
    )
    df$affected_tissue[invalid_tissue] <- NA_character_
  }

  df
}

# order rings data by woodpiece, image with the minimum year
arrange_rings <- function(df) {
  df |>
    dplyr::group_by(woodpiece_label) |>
    dplyr::mutate(.min_year_wp = min(year)) |>
    dplyr::group_by(woodpiece_label, image_label) |>
    dplyr::mutate(.min_year_img = min(year)) |>
    dplyr::ungroup() |>
    dplyr::arrange(.min_year_wp, woodpiece_label, .min_year_img, image_label, year) |>
    dplyr::select(-".min_year_wp", -".min_year_img")
}

# prepare edited flags data frame for output: the input rings data (rows,
# order, columns not in the editor) updated with the edits, plus the flag
# columns not in the input; empty flag columns are dropped on writing to file
prepare_rings_out <- function(df_edited, rings_data){
  id_cols <- c("woodpiece_label", "slide_label", "image_label", "year")
  df_same <- df_edited |> dplyr::select(dplyr::any_of(names(rings_data)))
  df_new <- df_edited |> dplyr::select(
    dplyr::all_of(id_cols),
    dplyr::all_of(setdiff(names(df_edited), names(rings_data))))
  rings_data |>
    dplyr::rows_update(df_same, by = id_cols) |>
    dplyr::left_join(df_new, by = id_cols)
}

# OUTPUTS 
# create modal to save the data: folder, dataset name and one row per
# component (cf. save_row(), rendered in save_rows_ui)
save_modal <- function(ns, ds_name) {
  shiny::modalDialog(
    title = "Save as",
    folder_row(ns("save_folder"), ns("save_folder_path"), "Select the folder to save to"),
    shiny::textInput(ns("save_dsname"), "Dataset name (file name prefix)",
                     value = ds_name, width = "100%"),
    shiny::uiOutput(ns("save_rows_ui")),
    footer = shiny::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton(ns("save_confirm"), "Save", class = "btn-secondary")
    )
  )
}

# row of the save modal: checkbox (fixed for the rings), file name and status
# d: save_defaults() entry of the component
save_row <- function(ns, comp, label, d) {
  check <- shiny::checkboxInput(ns(paste0("save_", comp)), label, value = d$tick)
  if (comp == "rings") check <- shinyjs::disabled(check)
  bslib::layout_columns(
    col_widths = c(4, 8),
    check,
    shiny::div(
      shiny::textInput(ns(paste0("save_file_", comp)), NULL, value = d$file, width = "100%"),
      shiny::uiOutput(ns(paste0("save_status_", comp)))
    )
  )
}

# default file name and tick per component of the save modal: the loaded name
# if loaded from the save folder and the dataset name is the prefilled one,
# else from the dataset name (cf. rxs2tria:::qwa_file_path()); ticked if the
# file does not exist yet (rings always; meta also if comment_handled changed)
save_defaults <- function(src, dir, ds_name, use_loaded, meta_changed) {
  meta_type <- if (inherits(src$meta, "QWAmetadata")) "metadata" else "images"
  specs <- list(
    rings = list(type = "rings", ext = "csv.gz"),
    cells = if (!is.null(src$data$cells)) list(type = "cells", ext = "csv.gz"),
    meta = if (!is.null(src$meta)) {
      list(type = meta_type, ext = if (meta_type == "metadata") "json" else "csv")
    },
    profile = if (!is.null(src$profile)) {
      list(type = "profile", ext = "csv.gz",
           variant = paste0("sector", max(src$profile$sector_n)))
    }
  )
  ds <- if (nzchar(ds_name)) ds_name
  purrr::imap(purrr::compact(specs), function(s, comp) {
    loaded <- src$files[[comp]]
    in_dir <- !is.null(loaded) && fs::path_abs(fs::path_dir(loaded)) == fs::path_abs(dir)
    file <- if (use_loaded && in_dir) {
      fs::path_file(loaded)
    } else {
      fs::path_file(rxs2tria:::qwa_file_path(".", s$type, s$ext, ds, s$variant))
    }
    list(
      file = file,
      tick = comp == "rings" || !fs::file_exists(fs::path(dir, file)) ||
        (comp == "meta" && meta_changed)
    )
  })
}

# dataset name prefilled in the save modal: the prefix of the loaded rings
# file, else the dataset name of the metadata (characters not allowed in file
# names replaced), else none
prefill_ds_name <- function(src) {
  prefix <- if (!is.null(src$files$rings)) {
    rxs2tria:::parse_qwa_file_name(src$files$rings)$prefix
  }
  if (shiny::isTruthy(prefix)) return(prefix)
  ds_name <- if (inherits(src$meta, "QWAmetadata")) src$meta$dataset$ds_name
  if (shiny::isTruthy(ds_name)) gsub('[/\\\\:*?"<>|]', "_", ds_name) else ""
}

# note in the save modal on the cells file of the dataset in the save folder,
# if the cells are not loaded in the app (data loaded from files)
save_cells_info <- function(dir, ds_name) {
  cells <- rxs2tria:::find_qwa_files(dir)
  cells <- cells[cells$type == "cells", ]
  own <- dplyr::coalesce(cells$prefix, "") == ds_name
  expected <- paste0(if (nzchar(ds_name)) paste0(ds_name, "_"), "QWAcells.csv(.gz)")
  if (any(own)) {
    return(shiny::tags$p(
      class = "small", shiny::icon("circle-check"),
      "Cells (not loaded in the app) found in this folder:",
      shiny::tags$code(fs::path_file(cells$file[own][1]))
    ))
  }
  shiny::tags$p(
    class = "small", shiny::icon("triangle-exclamation"),
    "Cells are not loaded in the app, and there is no", shiny::tags$code(expected),
    "file in this folder. After quitting, update the rings in R",
    shiny::tags$code("QWA_data$rings <- out$data$rings"),
    "and save them with the cells", shiny::tags$code("write_QWAdata()"), ".",
    if (nrow(cells) > 0) {
      shiny::tagList("Cells files of other datasets here:",
                     shiny::tags$code(toString(fs::path_file(cells$file))))
    }
  )
}

# create modal to confirm closing the app with unsaved changes
close_modal <- function(ns) {
  shiny::modalDialog(
    title = "Quit app",
    "There are unsaved changes. Only saving writes them to file. Quitting also
     returns the edited data as the result of launch_flags_app().",
    footer = shiny::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton(ns("close_nosave"), "Quit without saving", class = "btn-outline-secondary"),
      shiny::actionButton(ns("close_save"), "Save and quit", class = "btn-secondary")
    )
  )
}

# modal shown when loading data or closing the app in a window while another
# window of the app holds data
other_window_modal <- function(action = c("load", "close")) {
  action <- match.arg(action)
  shiny::modalDialog(
    title = "Data loaded in another window",
    switch(action,
      load = "Data is already loaded in another window of this app, and only
              one window can hold data. Continue in that window. Closing this 
              tab will not quit the app.",
      close = "Data is loaded in another window of this app. Quit the app from
               that window. Closing this window does not affect the other one."
    ),
    easyClose = TRUE,
    footer = shiny::modalButton("OK")
  )
}

# create modal to confirm/adjust an rwl export, prepopulated with the
# auto-computed scaling factor and default file name
export_rwl_modal <- function(ns, default_scaling, default_fname) {
  launch_wd <- shiny::getShinyOption("launch_wd", default = getwd())
  wd_hint <- shiny::tags$span(
    shiny::tags$i(glue::glue("(Current directory: {launch_wd})")),
    style = "font-size: 0.8em; margin-top: -12px; margin-bottom: 16px; display: block;"
  )
  shiny::modalDialog(
    title = "Export rwl",
    shiny::p(
      "Exports the currently selected parameter (and sector) to an ",
      shiny::tags$code(".rwl"), " file."
    ),
    shiny::tags$ul(
      shiny::tags$li("Respects the current woodpiece filtering and detrending settings."),
      shiny::tags$li("Duplicate and excluded rings are removed based on the latest edits."),
      shiny::tags$li("The suggested scaling converts ring widths (µm) to mm; other ",
        "parameters (or detrended series) are scaled by a power of ten to make ",
        "optimal use of the 5 available digits at ", shiny::tags$code("prec = 0.001"), "."),
      shiny::tags$li("If possible, woodpiece labels are replaced by short IDs derived from",
        " the QWA images metadata. Otherwise, a ",
        shiny::tags$code("_mapping.txt"), " file is saved alongside the rwl."),
      shiny::tags$li(
        "Internally uses ", shiny::tags$code("extract_rwl()"), ", ",
        shiny::tags$code("rename_for_tucson()"), ", ",
        shiny::tags$code("scale_for_tucson()"), " and ",
        shiny::tags$code("dplR::write.tucson()"), "; see their docs for details."
      )
    ),
    bslib::layout_column_wrap(
      width = 1/2,
      shiny::checkboxInput(ns("modal_rwl_autoscale"), paste0("Use suggested scaling: ", default_scaling), value = TRUE),
      shinyjs::hidden(
        shiny::textInput(ns("modal_rwl_scaling"), "Custom scaling factor",
          value = as.character(default_scaling))
      )
    ),
    shiny::textInput(ns("modal_rwl_fname"), "Rwl file path",
      value = default_fname, width = "100%"),
    wd_hint,
    footer = shiny::tagList(
      shiny::modalButton("Cancel"), # TODO: download button?
      shiny::actionButton(ns("export_rwl_confirm"), "Confirm and export", class = "btn-secondary")
    )
  )
}

# edited data for saving to file and returning on close: the source objects
# (cf. src in flags_server()) with the edited rings (cf. prepare_rings_out())
# and, if comments were handled, comment_handled in the images metadata
# (QWAmetadata or QWAimages, as loaded)
# handled: images_edited() data frame with image_label and comment_handled
# (or NULL)
prepare_flags_out <- function(src, df, df_in, handled = NULL) {
  meta <- src$meta
  if (!is.null(meta) && !is.null(handled)) {
    imgs <- if (inherits(meta, "QWAmetadata")) meta$images else meta
    if (!"comment_handled" %in% names(imgs)) imgs$comment_handled <- NA
    imgs <- rxs2tria:::new_QWAimages(
      dplyr::rows_update(imgs, handled[c("image_label", "comment_handled")],
                         by = "image_label", unmatched = "ignore"),
      attr(imgs, "roxas_version"))
    if (inherits(meta, "QWAmetadata")) meta$images <- imgs else meta <- imgs
  }
  list(
    data = rxs2tria:::new_QWAdata(cells = src$data$cells, rings = prepare_rings_out(df, df_in)),
    meta = meta,
    profile = src$profile
  )
}

# edited data returned to R on close (cf. launch_flags_app()): empty flag
# columns dropped as write_QWAdata() does for the file
prepare_flags_return <- function(out) {
  out$data$rings <- rxs2tria:::prepare_write(out$data$rings, "rings")
  out
}

# helper function to safely write the edited data to file
# out: prepare_flags_out() result; paths: named list of the files to write
# (rings, cells, meta, profile; relative to the launch directory), components
# without a path are not written; compressed if the file ends in .gz
# returns TRUE on success, NULL on error
save_flags_out <- function(out, paths) {
  safe_block({
    launch_wd <- shiny::getShinyOption("launch_wd", default = getwd())
    paths <- purrr::map(purrr::compact(paths), \(p) fs::path_abs(p, start = launch_wd))
    is_gz <- \(p) fs::path_ext(p) == "gz"
    if (!is.null(paths$rings)) {
      rxs2tria::write_QWAdata(rxs2tria:::new_QWAdata(rings = out$data$rings),
                              file_rings = paths$rings, compress = is_gz(paths$rings),
                              overwrite = TRUE)
    }
    if (!is.null(paths$cells)) {
      shiny::withProgress(message = "Writing cells…", {
        rxs2tria::write_QWAdata(rxs2tria:::new_QWAdata(cells = out$data$cells),
                                file_cells = paths$cells, compress = is_gz(paths$cells),
                                overwrite = TRUE)
      })
    }
    if (!is.null(paths$meta)) {
      if (inherits(out$meta, "QWAmetadata")) {
        rxs2tria::write_QWAmetadata(out$meta, paths$meta, compress = is_gz(paths$meta))
      } else {
        rxs2tria::write_QWAimages(out$meta, paths$meta, compress = is_gz(paths$meta))
      }
    }
    if (!is.null(paths$profile)) {
      rxs2tria::write_QWAprofile(out$profile, paths$profile, compress = is_gz(paths$profile))
    }
    shiny::showNotification(
      paste0("Saved to: ", toString(fs::path_file(unlist(paths)))),
      type = "message"
    )
    TRUE
  },
  err_title = "Error saving data",
  err_message = "",
  propagate_err = FALSE
  )
}

