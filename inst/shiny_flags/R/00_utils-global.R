# APP STATE -----------
# shared by all sessions (browser windows) of an app run, cf. the closing logic
# in flags_server.R: data_session is the token of the only session allowed to
# hold data; n_open and n_started count the open and ever started sessions (a
# page reload starts a new session); running is FALSE once this app run
# stopped, so that a pending stop cannot hit an app launched shortly after in
# the same R session
app_state <- new.env()
app_state$data_session <- NULL
app_state$n_open <- 0L
app_state$n_started <- 0L
app_state$running <- TRUE
shiny::onStop(function() app_state$running <- FALSE)

# COLORS ------------------
# chrome palette, shared with TRIAhub (see DESIGN.md)
prim_col <- "#006168"
sec_col <- "#C42847"
tert_col <- "#EE8434"
dark_col <- "#000022"
light_col <- "#f0f2f2"
prim_col_grad <- c("#00393D", "#1c9f87", "#ebf7f7")
sec_col_grad <- c("#55111F", "#EA99AA", "#FCEEF1")
tert_col_grad <- c("#391B05", "#F4AD7B", "#F9DCC8")

focus_ring <- sprintf("0 0 0 2px %s, 0 0 0 4px %s", light_col, prim_col)

# data colours for plots and the flags table; never taken from the chrome ramps
data_slate_grad <- c("#324a85", "#99a5c2", "#ccd2e0", "#e6e9f0")

# create palette for plots
#base_palette <- RColorBrewer::brewer.pal(8, "Dark2")
#base_palette <- scales::pal_hue()(9)
#base_palette <- c("#338585", "#324a85","#853270")
base_palette <- c("#1B9E77FF", "#D95F02FF", "#7570B3FF", "#E7298AFF", "#66A61EFF", "#338585", "#324a85","#853270", "#A6761DFF", "#666666FF")
# dark2 with added lighter base colors

# helper function to extend palette to desired length,
# reordering for better contrast if desired
extend_palette <- function(palette, n, contrasting = TRUE) {
  if (n > length(palette)) {
    full_palette <- grDevices::colorRampPalette(palette)(n)
  } else {
    full_palette <- palette[1:n]
  }

  if (contrasting) {
    k <- n %/% length(palette) + 1
    indices <- integer(0)
    for (j in 1:k) {
      indices <- c(indices, seq(from = j, to = n, by = k))
    }
    full_palette <- full_palette[indices]
  }

  full_palette
}

sample_depth_color <- data_slate_grad[1]
coverage_colorscale <- list(c(0, "#FED976"), c(1, prim_col))
marker_in_plot_color <- "#e60000"
marker_not_in_plot_color <- "#ff0099"

hot_header_color <- data_slate_grad[1]
default_bg_color <- data_slate_grad[3]
hot_color_dupl <- "#99C2C2"
hot_color_excl <- data_slate_grad[2]
hot_color_iss1 <- data_slate_grad[3]
hot_color_iss2 <- data_slate_grad[4]

sel_row_color <- "#ed4c4c"
chosen_dupl_color <- "#66A3A3"
warn_inv_color <- "#FFC0CB"

# BSLIB THEME ------------------
# helper function to create the theme
add_gradient_vars <- function(theme, prefix, gradient) {
  vars <- stats::setNames(
    as.list(gradient),
    paste0(prefix, "-", seq_along(gradient))
  )

  # Build the full argument list: theme first, then the variables
  args <- c(list(theme), vars)
  do.call(bslib::bs_add_variables, args)
}
create_theme <- function(
  prim_col, sec_col, tert_col,
  prim_col_grad, sec_col_grad, tert_col_grad
) {
  theme <- bslib::bs_theme(
    version = 5,
    primary   = prim_col,
    secondary = sec_col,
    info      = tert_col,
    dark      = dark_col,
    light     = light_col,
    font_scale = 0.8,
    # the shiny preset fixes button and input text at 15px, unscaled;
    # match the body text (font-size-base, 0.8rem with font_scale = 0.8)
    "input-btn-font-size" = "0.8rem",
    preset = "shiny"
  ) |>
  bslib::bs_add_variables(
    "body-bg"          = light_col,
    "body-color"       = dark_col,
    # focus: 2px ring with a 2px gap, inherited by inputs, selects,
    # selectize and sliders
    "focus-ring-color"             = prim_col,
    "focus-ring-box-shadow"        = focus_ring,
    "form-select-focus-box-shadow" = focus_ring,
    "input-focus-border-color"     = prim_col_grad[2],
    "data-slate"                   = hot_header_color,
    "data-invalid"                 = warn_inv_color
  ) |>
  add_gradient_vars("prim-col-grad", prim_col_grad) |>
  add_gradient_vars("sec-col-grad", sec_col_grad) |>
  add_gradient_vars("tert-col-grad", tert_col_grad) |>
  bslib::bs_add_rules(
    list(
      sass::sass_file("www/css/custom-theme.scss")   # ← the big CSS block lives here
    )
  )

  theme
}

theme <- create_theme(
  prim_col, sec_col, tert_col,
  prim_col_grad, sec_col_grad, tert_col_grad
)


# GLOBAL VARS ------------
discrete_features <- c(
  "Blue ring" = "blue_ring",
  "Frost ring" = "frost_ring",
  "Light ring" = "light_ring",
  "Intra-annual density fluctuations" = "iadf",
  "Traumatic resin ducts" = "traum_resin_ducts",
  "Trabeculae" = "trabeculae",
  "Blue cells" = "blue_cells",
  "Red cells" = "red_cells",
  "Other features" = "other_discrete"
)

disqual_issues <- c(
  "Radially incomplete ring" = "incomplete_ring",
  "Wedging/missing ring" = "missing_ring",
  "Crossdating" = "x_dating",
  "Compression wood" = "compression_wood",
  "Orientation" = "orientation"
)

technical_issues <- c(
  "Out of focus" = "out_of_focus",
  "Crack(s)" = "cracks",
  "Paraffin" = "paraffin",
  "Compressed cells" = "compressed_cells",
  "Overlapping cells" = "overlapping_cells",
  "Broken cells" = "broken_cells",
  "Tangentially incomplete" = "tang_incomplete",
  "Irregular/unequal thickness" = "irreg_thickness",
  "Air bubble(s)" = "air_bubbles"
)

other_issues <- c(
  "Tyloses" = "tyloses",
  "Decay" = "decay",
  "Other issues" = "other_disqual"
)

# flag column groups in the columns modal
flag_col_groups <- list(
  sel_cols_issues = list(label = "Compromising issues",
                         choices = c(disqual_issues, technical_issues, other_issues)),
  sel_cols_features = list(label = "Discrete features", choices = discrete_features)
)

all_flags <- unname(c(discrete_features, disqual_issues,
                      technical_issues, other_issues))

# image files to open: labels, types per roxas version (fallback order),
# filename patterns after org_img_name (cf. resource_types.csv);
# "original" is $fname_image
image_types <- c(
  annotated = "Annotated", annotated_twin = "Annotated twin",
  annotated_cells = "Annotated cells", original = "Original"
)
image_types_rv <- list(
  roxas = c("annotated", "annotated_twin", "annotated_cells", "original"),
  roxas_ai = c("annotated", "original")
)
image_type_patterns <- c(
  annotated = "_annotated\\.(jpe?g|png)$",
  annotated_twin = "_annotated_twin\\.jpe?g$",
  annotated_cells = "_annotated_cells\\.jpe?g$"
)

# first existing image file of the given types, in order;
# returns list(file, type) or NULL
find_image_file <- function(base_path, org_img_name, image_path, types) {
  name_esc <- stringr::str_escape(org_img_name)
  for (type in types) {
    file <- if (type == "original") {
      image_path[!is.na(image_path) & file.exists(image_path)]
    } else {
      list.files(base_path, full.names = TRUE, ignore.case = TRUE,
                 pattern = paste0("^", name_esc, image_type_patterns[[type]]))
    }
    if (length(file) > 0) return(list(file = file[1], type = type))
  }
  NULL
}

# number of rings flagged TRUE per flag column; columns not in df count as 0
count_flagged <- function(df, flags = all_flags) {
  present <- intersect(flags, names(df))
  n <- stats::setNames(integer(length(flags)), flags)
  n[present] <- vapply(df[present], \(x) sum(x, na.rm = TRUE), integer(1))
  n
}

# automatic ring flags, set by rxs2tria::complete_QWAdata()
auto_flags <- rxs2tria:::schema_cols("rings", "flag")

input_specs <- list(
  prf_data = list(
    req_cols = c(image_label = "c", year = "i", sector_n = "i")
    # opt_cols: any numeric are considered as measurements for the plot
    # (except for counts -> see below)
  ),
  rings_data = list(
    req_cols = c(woodpiece_label = "c", slide_label = "c", image_label = "c",
                 year = "i", setNames(rep("l", length(auto_flags)), auto_flags)),
    opt_cols = c(
      # any of the quality flag columns (e.g. if data was previously edited in app)
      setNames(rep("l", length(all_flags)), all_flags),
      affected_tissue = "c", comment = "c")
    # plus any numeric columns to considered as measurements -> see below
  )
)

# GENERAL HELPERS ------------------
label_with_tt <- function(label_text, tooltip_text,
                           icon_name = "info-circle", icon_lib = "font-awesome",
                           tooltip_title = NULL){
  shiny::span(
    label_text,
    bslib::tooltip(
      shiny::icon(icon_name, lib = icon_lib),
      title = tooltip_title,
      tooltip_text
    )
  )
}

# small button for the workbench card headers (see .btn-bench in
# custom-theme.scss), icon-only unless a label is given; the tooltip also
# serves as accessible name
bench_button <- function(id, icon, tooltip, label = NULL) {
  bslib::tooltip(
    shiny::actionButton(
      id, label,
      icon = shiny::icon(icon),
      class = "btn-sm btn-bench",
      `aria-label` = tooltip
    ),
    tooltip,
    placement = "bottom" # not beside, where it would cover the next button
  )
}

# wrapper for an error message
show_error_modal <- function(title, message) {
  if (shiny::isRunning()) {
    shiny::showModal(shiny::modalDialog(
      title = title,
      # keep the line breaks of the message (cli bullets and hints)
      shiny::div(message, style = "white-space: pre-line;"),
      easyClose = TRUE,
      footer = NULL
    ))
  } else {
    message(sprintf("[ERROR] %s: %s", title, message))
  }
}

# wrapper for a warning notification
show_warning_notification <- function(message) {
  if (shiny::isRunning()) {
    # keep the line breaks of the message (cli bullets and hints)
    shiny::showNotification(shiny::div(message, style = "white-space: pre-line;"),
                            type = "warning")
  } else {
    message(sprintf("[WARNING] %s", message))
  }
}

# log a caught condition to the console (history of the app's errors and
# warnings, with cli formatting)
log_condition <- function(type, title, cnd) {
  message(format(Sys.time(), "%H:%M:%S"), " [flags app] ", type, ": ", title, "\n",
          conditionMessage(cnd))
}

# Safely try to run a given expression without crashing the app
# run the expr in the given block
# and catch errors and warnings, showing them in a modal dialog or notification
# in case of a warning, the rest of the block is still executed
# in case of an error, the block is exited, returning NULL, and the error is shown in a modal dialog
# if propagate_err = FALSE, the parent context will not receive an error and execution continues with the NULL return from the current block
# modal dialog is shown only if the error is not already a modal_shown class, so only for the lowest level
safe_block <- function(expr,
                       err_title = "Error", err_message = "An error occurred:",
                       propagate_err = TRUE,
                       warn_message = "A warning occurred:") {
  tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) {
        log_condition("Warning", warn_message, w)
        # full message: for cli warnings, w$message is only the first line
        show_warning_notification(paste(warn_message, cli::ansi_strip(conditionMessage(w))))
        rlang::cnd_muffle(w) # muffle warnings so they don't propagate up
      }
    ),
    error = function(e) {
      if (!inherits(e, "modal_shown")) {
        log_condition("Error", err_title, e)
        # full message: for cli errors, e$message is only the first line
        show_error_modal(err_title, paste(err_message, cli::ansi_strip(conditionMessage(e))))
        e <- structure(e, class = c("modal_shown", class(e)))
      }
      if (propagate_err) {
        stop(e)  # re-throw error in parent context
      }
      return(NULL)
    }
  )
}


