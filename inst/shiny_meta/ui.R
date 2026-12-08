ui <- bslib::page_navbar(
  title = "rxs2tria: Contribute metadata",
  id = "tabs",
  selected = tab_start,

  # theme shared with the flags app (R/app_theme.R in the package)
  theme = rxs2tria:::app_theme(),

  # normal document flow: the window scrolls and the footer sits after the
  # content
  fillable = FALSE,

  # teal navbar with light text and an underline indicator
  navbar_options = bslib::navbar_options(
    bg = prim_col,
    theme = "dark",
    underline = TRUE
  ),

  # page-level assets (in `header` so they aren't treated as nav items)
  header = shiny::tagList(
    shinyjs::useShinyjs(),
    # unsaved changes indicator, Enter in the shinyFiles "new folder" input
    rxs2tria:::app_js_dependency(),
    shiny::tags$head(
      # for the tippy tooltip
      shiny::tags$script(src = "https://unpkg.com/@popperjs/core@2"),
      shiny::tags$script(src = "https://unpkg.com/tippy.js@6")
    )
  ),

  bslib::nav_spacer(),

  # TAB: Start (prefilled metadata) --------------------------------------------
  bslib::nav_panel(title = tab_start, start_ui('start')),

  # TAB: general (dataset and authors) -----------------------------------------
  bslib::nav_panel(title = tab_general, dataset_ui('ds')),

  # TAB: sites -----------------------------------------------------------------
  bslib::nav_panel(title = tab_site, site_ui('site')),

  # TAB: summary ---------------------------------------------------------------
  bslib::nav_panel(title = tab_summary, summary_ui('summary')),

  # FOOTER ---------------------------------------------------------------------
  footer = bslib::card_body(
    class = "wsl-footer",
    fill = FALSE,
    shiny::tags$img(src = "WSL_Logo_neg.png", height = "30px", alt = "WSL"),
    shiny::actionLink("contact_link", "Contact")
  )
) # end of ui
