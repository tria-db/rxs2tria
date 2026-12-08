# save and quit buttons, separate from summary_ui() to be placed in any sidebar
summary_save_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::tags$div(
      style = "display: flex; flex-direction: column;  gap: 4px;",
      bslib::tooltip(
        shiny::actionButton(ns("save_btn"), "Save", icon = shiny::icon("save"),
                            class = "btn-secondary", width = "100%"),
        "No changes",
        id = ns("save_btn_tt")
      ),
      # file dialog (shinyFiles); default name set in summary_server(); no
      # filetype, so the name is saved as typed, extension included
      shinyFiles::shinySaveButton(ns("save_as_btn"), "Save as…", "Save metadata as",
                                  buttonType = "link",
                                  class = "small p-0", style = "align-self: flex-start;")
    ),
    shiny::hr(class = "hr-slim"),
    shiny::actionButton(ns("close_btn"), "Quit app", icon = shiny::icon("xmark"),
                        class = "btn-outline-secondary", width = "100%")
  )
}

summary_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(

    # sidebar
    sidebar = bslib::sidebar(
      title = "Instructions",
      bslib::card(
        class = 'card-note',
        bslib::card_header(
          shiny::span(shiny::icon("exclamation"),'Note')),
        "The overview here combines all information provided in the previous tabs."
      ),
      shiny::hr(),
      shiny::tags$ol(
        class = 'custom-indent',
        shiny::tags$li("Please consult the validation check summary and correct any issues in the data entry tabs."),),
      shiny::hr(),
      shiny::tags$ol(
        class = 'custom-indent', start = 2,
        shiny::tags$li("When there are no more issues or if you are certain that you want to ignore the remaining messages,
                click 'Save' to write the metadata to file (", shiny::code("{ds_name}_QWAmetadata.json"), ").")),
      shiny::hr(),
      shiny::tags$ol(
        class = 'custom-indent', start = 3,
        shiny::tags$li("You are now ready to share the file alongside the harmonized cells and rings data from the ", 
        shiny::code("rxs2tria"), " package with the TRIA database team, please contact ",
        shiny::tags$a(href = "mailto:tria@wsl.ch","tria@wsl.ch")),
      ),

      shiny::hr(),

      shiny::actionButton(ns('btn_prev'), 'Previous', icon = shiny::icon('angle-double-left'), class = "btn-outline-secondary"),

      shiny::hr(),

      summary_save_ui(id)


    ),

    # main content
    bslib::accordion(
      open = c('Overview'),

      bslib::accordion_panel(
        'Overview',

        shiny::h5('Data overview'),

        bslib::card(
          class = 'card-note',
          bslib::card_header(
            shiny::span(shiny::icon("exclamation"),'Validation check summary')),
          "List of all failed validation checks:",
          #shiny::uiOutput(ns('validation_check')),
          DT::DTOutput(ns('DT_valcheck'))
        )
        # shiny::verbatimTextOutput(ns("testing")), # debug
      )

    ) # end of main content
  ) # end of layout_sidebar
}
