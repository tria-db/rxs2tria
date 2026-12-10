# Helpers shared by the Shiny apps (inst/shiny_flags, inst/shiny_meta),
# aliased in each app's global file

# ERRORS AND WARNINGS ----------------------------------------------------------
# Run expr without crashing the app: caught errors and warnings are logged to
# the console (with cli formatting) and, in a running app, shown with their
# full message (line breaks of cli bullets and hints kept). A warning shows a
# notification and the block continues. An error shows a modal and exits the
# block: re-thrown if propagate_err (the modal only at the lowest level, cf.
# class modal_shown), else NULL is returned. Expected failures (e.g. API
# requests) are handled at the call site instead.
safe_block <- function(expr,
                       err_title = "Error", err_message = "An error occurred:",
                       propagate_err = TRUE,
                       warn_message = "A warning occurred:") {
  # for cli conditions, cnd$message is only the first line
  full_message <- function(prefix, cnd) {
    shiny::div(paste(prefix, cli::ansi_strip(conditionMessage(cnd))),
               style = "white-space: pre-line;")
  }
  log_condition <- function(type, title, cnd) {
    message(format(Sys.time(), "%H:%M:%S"), " ", type, ": ", title, "\n",
            conditionMessage(cnd))
  }
  tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) {
        log_condition("Warning", warn_message, w)
        if (shiny::isRunning()) {
          shiny::showNotification(full_message(warn_message, w), type = "warning")
        }
        rlang::cnd_muffle(w)
      }
    ),
    error = function(e) {
      if (!inherits(e, "modal_shown")) {
        log_condition("Error", err_title, e)
        if (shiny::isRunning()) {
          shiny::showModal(shiny::modalDialog(
            title = err_title, full_message(err_message, e),
            easyClose = TRUE, footer = NULL
          ))
        }
        e <- structure(e, class = c("modal_shown", class(e)))
      }
      if (propagate_err) stop(e)
      NULL
    }
  )
}

# APP STATE --------------------------------------------------------------------
# state shared by all sessions (browser windows) of an app run: data_session is
# the token of the only session allowed to hold data; n_open and n_started
# count the open and ever started sessions (a page reload starts a new
# session); running is FALSE once this app run stopped, so that a pending stop
# cannot hit an app launched shortly after in the same R session. Call at the
# top level of the app's global file.
new_app_state <- function() {
  state <- new.env()
  state$data_session <- NULL
  state$n_open <- 0L
  state$n_started <- 0L
  state$running <- TRUE
  shiny::onStop(function() state$running <- FALSE)
  state
}

# whether another session than this one holds data
other_has_data <- function(state, session) {
  !is.null(state$data_session) && !identical(state$data_session, session$token)
}

# count the session, and on its end stop the app run, returning result(), if
# it held data or was the last open session, unless a new session starts
# within delay seconds (page reload, which discards the edits)
track_app_session <- function(state, session, result, delay = 3) {
  state$n_open <- state$n_open + 1L
  state$n_started <- state$n_started + 1L
  session$onSessionEnded(function() {
    state$n_open <- state$n_open - 1L
    had_data <- identical(state$data_session, session$token)
    if (had_data) state$data_session <- NULL
    res <- shiny::isolate(result())
    n_started <- state$n_started
    later::later(function() {
      if (state$running && state$n_started == n_started &&
            (had_data || state$n_open == 0L)) {
        shiny::stopApp(res)
      }
    }, delay = delay)
  })
}

# set unsaved on user edits of a hot table (edit, paste, autofill send their
# changes; rendering and loading do not)
observe_hot_edits <- function(input, id, unsaved) {
  force(id) # else a loop over ids binds all observers to its last id
  shiny::observe({
    if (!is.null(input[[id]]$changes$changes)) unsaved(TRUE)
  }) |> shiny::bindEvent(input[[id]])
}

# MODALS AND INPUTS ------------------------------------------------------------
# create modal warning that loading discards unsaved edits
input_warning_modal <- function(ns) {
  shiny::modalDialog(
    title = "Discard unsaved edits?",
    "Loading new data discards your unsaved edits. Save them first to keep them.",
    footer = shiny::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton(ns("confirm_overwrite"), "Continue", class = "btn-secondary")
    )
  )
}

# create modal to confirm closing the app with unsaved changes
close_modal <- function(ns) {
  shiny::modalDialog(
    title = "Quit app",
    "There are unsaved changes. Only saving writes them to file. Quitting also
     returns the edited data to R as the result of the launch call.",
    footer = shiny::tagList(
      shiny::modalButton("Cancel"),
      shiny::actionButton(ns("close_nosave"), "Quit without saving", class = "btn-outline-secondary"),
      shiny::actionButton(ns("close_save"), "Save and quit", class = "btn-secondary")
    )
  )
}

# modal shown after quitting the app; with a result, how to keep it in R
# fn: the launch function, e.g. "launch_flags_app()"; var: the suggested
# variable name for the result
quit_modal <- function(has_result, fn, var) {
  code <- \(x) paste0("<code>", htmltools::htmlEscape(x), "</code>")
  shiny::modalDialog(
    title = "App quit",
    if (has_result) {
      shiny::p(shiny::HTML(paste0(
        "The edited data is the result of ", code(fn), ". If you did not assign it (e.g. ",
        code(paste(var, "<-", fn)), "), run ", code(paste(var, "<- .Last.value")),
        " straight away."
      )))
    },
    shiny::p("You can close this tab."),
    footer = NULL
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

# folder field with the chosen path (cf. folder_path_ui()) and a folder
# picker button (shinyFiles, cf. shinyDirChoose() in the app servers), for the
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

# file field with the chosen path (cf. folder_path_ui()) and a file picker
# button (shinyFiles, cf. shinyFileChoose() in the app servers)
file_row <- function(btn_id, path_id, title) {
  shiny::tagList(
    shiny::tags$label("File", class = "control-label"),
    shiny::div(
      class = "input-group mb-3",
      shiny::div(class = "form-control text-truncate",
                 shiny::uiOutput(path_id, inline = TRUE)),
      shinyFiles::shinyFilesButton(btn_id, "Choose file", title, multiple = FALSE,
                                   icon = shiny::icon("file"))
    )
  )
}

# chosen path in the folder or file field, cut at the start if too long (cf.
# inst/shiny_theme/theme.scss), the full path on hover
folder_path_ui <- function(path, empty = "No folder chosen") {
  if (is.null(path)) return(empty)
  bslib::tooltip(
    shiny::div(class = "path-start-ellipsis", shiny::tags$bdi(dir = "ltr", path)),
    path
  )
}

# unsaved indicator, shinyFiles fix, table tooltips and fill down
# (inst/shiny_theme/js), in the app's header
app_js_dependency <- function() {
  htmltools::htmlDependency(
    "rxs2tria-apps", as.character(utils::packageVersion("rxs2tria")),
    src = "shiny_theme/js", package = "rxs2tria",
    script = c("unsaved.js", "shinyfiles_fix.js", "tooltip.js", "fill_down.js")
  )
}
