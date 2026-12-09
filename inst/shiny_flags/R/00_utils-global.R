# SHARED HELPERS ------------------
# R/app_helpers.R in the package
safe_block <- rxs2tria:::safe_block
other_has_data <- rxs2tria:::other_has_data
track_app_session <- rxs2tria:::track_app_session
observe_hot_edits <- rxs2tria:::observe_hot_edits
input_warning_modal <- rxs2tria:::input_warning_modal
close_modal <- rxs2tria:::close_modal
quit_modal <- rxs2tria:::quit_modal
other_window_modal <- rxs2tria:::other_window_modal
folder_row <- rxs2tria:::folder_row
folder_path_ui <- rxs2tria:::folder_path_ui

# shared by all sessions (browser windows) of this app run
app_state <- rxs2tria:::new_app_state()

# COLORS ------------------
# chrome palette and theme: R/app_theme.R in the package
# here, only define what we need by name and what is specific to the flags app
prim_col <- rxs2tria:::app_palette$prim_col

# data colours for plots and the flags table
data_slate_grad <- rxs2tria:::app_palette$data_slate_grad

# for the measuemerments plot we might need a lot of contrasting colors
# -> create custom length palette for plots
base_palette <- c("#1B9E77FF", "#D95F02FF", "#7570B3FF", "#E7298AFF", "#66A61EFF", "#338585", "#324a85","#853270", "#A6761DFF", "#666666FF")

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
warn_inv_color <- rxs2tria:::app_palette$data_invalid

# GLOBAL VARS ------------------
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

# GENERAL HELPERS ------------------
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
# inst/shiny_theme/theme.scss), icon-only unless a label is given; the tooltip also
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


