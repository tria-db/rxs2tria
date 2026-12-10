# Palette and bslib theme of the Shiny apps (inst/shiny_flags, inst/shiny_meta),
# see DESIGN.md. Both apps use the same theme, so the CSS the browser caches
# for one app is also correct for the other.

# chrome palette, shared with TRIAhub, and the data colours used in the SCSS
app_palette <- list(
  prim_col = "#006168",
  sec_col = "#C42847",
  tert_col = "#EE8434",
  dark_col = "#000022",
  light_col = "#f0f2f2",
  prim_col_grad = c("#00393D", "#1c9f87", "#ebf7f7"),
  sec_col_grad = c("#55111F", "#EA99AA", "#FCEEF1"),
  tert_col_grad = c("#391B05", "#F4AD7B", "#F9DCC8"),
  data_slate_grad = c("#324a85", "#99a5c2", "#ccd2e0", "#e6e9f0"),
  data_invalid = "#FFC0CB"
)

add_gradient_vars <- function(theme, prefix, gradient) {
  vars <- stats::setNames(
    as.list(gradient),
    paste0(prefix, "-", seq_along(gradient))
  )
  do.call(bslib::bs_add_variables, c(list(theme), vars))
}

app_theme <- function() {
  pal <- app_palette
  focus_ring <- sprintf("0 0 0 2px %s, 0 0 0 4px %s", pal$light_col, pal$prim_col)

  bslib::bs_theme(
    version = 5,
    primary   = pal$prim_col,
    secondary = pal$sec_col,
    info      = pal$tert_col,
    dark      = pal$dark_col,
    light     = pal$light_col,
    font_scale = 0.8,
    # the shiny preset fixes button and input text at 15px, unscaled;
    # match the body text (font-size-base, 0.8rem with font_scale = 0.8)
    "input-btn-font-size" = "0.8rem",
    preset = "shiny"
  ) |>
    bslib::bs_add_variables(
      "body-bg"          = pal$light_col,
      "body-color"       = pal$dark_col,
      # focus: 2px ring with a 2px gap, inherited by inputs, selects,
      # selectize and sliders
      "focus-ring-color"             = pal$prim_col,
      "focus-ring-box-shadow"        = focus_ring,
      "form-select-focus-box-shadow" = focus_ring,
      "input-focus-border-color"     = pal$prim_col_grad[2],
      "data-slate"                   = pal$data_slate_grad[1],
      "data-invalid"                 = pal$data_invalid
    ) |>
    add_gradient_vars("prim-col-grad", pal$prim_col_grad) |>
    add_gradient_vars("sec-col-grad", pal$sec_col_grad) |>
    add_gradient_vars("tert-col-grad", pal$tert_col_grad) |>
    bslib::bs_add_rules(
      sass::sass_file(system.file("shiny_theme", "theme.scss", package = "rxs2tria"))
    )
}
