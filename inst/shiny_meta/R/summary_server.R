summary_server <- function(id, main_session, start_out, dataset_out, site_out, unsaved) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    valchecks_combined <- shiny::reactive({
      df_checks <- dplyr::bind_rows(list(
        #start_out$val_check(), # NULL atm
        dataset_out$val_check(),
        site_out$val_check())
      )

      df_checks <- df_checks |> dplyr::mutate(
        type = dplyr::if_else(grepl('invalid', tolower(message)), 'warning', 'error')
      )
      df_checks
    })

    output$DT_valcheck <- DT::renderDataTable({
       shiny::validate(shiny::need(shiny::isTruthy(start_out$images()), "Start by loading input data first."))

      DT::datatable(
        valchecks_combined() |> dplyr::select(-dplyr::any_of(c('fname', 'tname'))),
        selection = 'none',
        options = list(dom = 'pt',  pageLength = 10)
      )

    })

    data_combined <- shiny::reactive({
      shiny::req(start_out$images())
      images <- rxs2tria::QWAimages(start_out$images()) # nolint: object_name_linter
      rxs2tria:::new_QWAmetadata(
        dataset = dataset_out$dataset_tbls$dataset(),
        authors = dataset_out$dataset_tbls$authors(),
        funding = dataset_out$dataset_tbls$funding(),
        related = dataset_out$dataset_tbls$related(),
        datafiles = start_out$datafiles(),
        sites = site_out$site_tbls$sites(),
        trees = site_out$site_tbls$trees(),
        woodpieces = site_out$site_tbls$woodpieces(),
        slides = site_out$site_tbls$slides(),
        images = images
      )
    })

    # SAVE ---------------------------------------------------------------------
    # file of the last save (Save writes to it again), NULL until the first
    # save after a load; time and file name of the last save
    save_path <- shiny::reactiveVal(NULL)
    last_saved <- shiny::reactiveVal(NULL)
    # close the app after the save as dialog (cf. "Save and quit")
    close_after_save <- shiny::reactiveVal(FALSE)

    # new data: nothing saved or unsaved yet
    shiny::observe({
      save_path(NULL)
      last_saved(NULL)
      unsaved(FALSE)
    }) |> shiny::bindEvent(start_out$src())

    # TRIA dataset files are browse only: not saved, edits not tracked
    shiny::observe({
      can_save <- start_out$has_data() && start_out$submission()
      shinyjs::toggleState("save_btn", condition = can_save)
      shinyjs::toggleState("save_as_btn", condition = can_save)
    })
    shiny::observe({
      if (!start_out$submission() && unsaved()) unsaved(FALSE)
    })

    # save as dialog (shinyFiles), opens in the folder of the last save, else
    # of the loaded data
    launch_wd <- shiny::getShinyOption("launch_wd", default = getwd())
    save_roots <- function() {
      last <- shiny::isolate(save_path())
      dir <- if (!is.null(last)) fs::path_dir(last) else shiny::isolate(start_out$src()$dir)
      c("Data folder" = dir %||% launch_wd,
        "Working directory" = launch_wd,
        Home = fs::path_home(),
        shinyFiles::getVolumes()())
    }
    shinyFiles::shinyFileSave(input, "save_as_btn", roots = save_roots, session = session,
                              defaultRoot = "Data folder")

    # default file name in the dialog: the last saved name, else the loaded
    # file's name if it is a QWAmetadata file, else from the dataset name (cf.
    # rxs2tria:::qwa_file_path())
    default_file <- shiny::reactive({
      if (!is.null(save_path())) return(fs::path_file(save_path()))
      file <- start_out$src()$file
      if (!is.null(file) && grepl("\\.json$", file, ignore.case = TRUE)) {
        return(fs::path_file(file))
      }
      ds_name <- dataset_out$dataset_tbls$dataset()$ds_name
      ds <- if (shiny::isTruthy(ds_name)) convert_ds_name_filename(ds_name)
      fs::path_file(rxs2tria:::qwa_file_path(".", "metadata", "json", ds))
    })
    # the dialog reads the name from the button on opening
    shiny::observe({
      shinyjs::runjs(sprintf("$('#%s').attr('data-filename', %s);",
                             ns("save_as_btn"), jsonlite::toJSON(default_file(), auto_unbox = TRUE)))
    })
    # cancelling the dialog (button, Esc, backdrop) sends no input, only a
    # jQuery event on the button
    shinyjs::runjs(sprintf(
      "$(document).on('cancel', '#%s', function() { Shiny.setInputValue('%s', Date.now()); });",
      ns("save_as_btn"), ns("save_as_cancel")
    ))
    shiny::observe(close_after_save(FALSE)) |> shiny::bindEvent(input$save_as_cancel)

    # write the metadata to path, TRUE on success
    save_to <- function(path) {
      saved <- isTRUE(safe_block({
        rxs2tria::write_QWAmetadata(data_combined(), path)
        TRUE
      },
      err_title = "Error saving data", err_message = "", propagate_err = FALSE
      ))
      if (saved) {
        save_path(path)
        last_saved(list(time = Sys.time(), file = fs::path_file(path)))
        unsaved(FALSE)
        shiny::showNotification(paste0("Saved to: ", fs::path_file(path)), type = "message")
      }
      saved
    }

    # first save after a load: the save as dialog; later saves write to the
    # file chosen there
    shiny::observe({
      shiny::req(start_out$has_data())
      if (is.null(save_path())) {
        close_after_save(FALSE)
        shinyjs::click("save_as_btn")
      } else {
        save_to(save_path())
      }
    }) |> shiny::bindEvent(input$save_btn)

    shiny::observe({
      path <- as.character(shinyFiles::parseSavePath(save_roots, input$save_as_btn)$datapath)
      shiny::req(length(path) == 1)
      close_after <- close_after_save()
      close_after_save(FALSE)
      if (save_to(path) && close_after) close_app()
    }) |> shiny::bindEvent(input$save_as_btn)

    # unsaved indicator: dot on the save button, title prefix and leave-page
    # guard (inst/shiny_theme/js/unsaved.js), save state in the save button tooltip
    shiny::observe({
      session$sendCustomMessage("unsaved", list(id = ns("save_btn"), unsaved = unsaved()))
      tooltip <- if (unsaved()) {
        "Unsaved changes"
      } else if (!is.null(last_saved())) {
        glue::glue("Saved {format(last_saved()$time, '%H:%M')} → {last_saved()$file}")
      } else {
        "No changes"
      }
      bslib::update_tooltip("save_btn_tt", tooltip)
    })

    # CLOSING THE APP ----------------------------------------------------------
    # metadata returned to R on close (cf. launch_metadata_app()), NULL
    # without data or for TRIA dataset files
    meta_result <- function() {
      if (!start_out$has_data() || !start_out$submission()) return(NULL)
      data_combined()
    }

    # stop the app, returning the metadata to R (no leave-page guard after)
    close_app <- function() {
      session$sendCustomMessage("unsaved", list(id = ns("save_btn"), unsaved = FALSE))
      result <- meta_result()
      shiny::showModal(quit_modal(!is.null(result), "launch_metadata_app()", "meta"))
      shiny::stopApp(result)
    }

    # close directly, or ask to save first if there are unsaved changes; not
    # from a window without data while another holds data
    shiny::observe({
      if (other_has_data(app_state, main_session)) {
        shiny::showModal(other_window_modal("close"))
      } else if (unsaved()) {
        shiny::showModal(close_modal(ns))
      } else {
        close_app()
      }
    }) |> shiny::bindEvent(input$close_btn)

    shiny::observe(close_app()) |> shiny::bindEvent(input$close_nosave)

    # save and close; without a file yet, the save as dialog closes after saving
    shiny::observe({
      shiny::removeModal()
      if (is.null(save_path())) {
        close_after_save(TRUE)
        shinyjs::click("save_as_btn")
      } else if (save_to(save_path())) {
        close_app()
      }
    }) |> shiny::bindEvent(input$close_save)

    # closing the window with data, or the last window, also ends the app
    # (returning this window's metadata), unless a new session connects within
    # a few seconds (page reload, which discards the edits)
    track_app_session(app_state, main_session, meta_result)

    # Previous button
    shiny::observeEvent(input$btn_prev, {
      bslib::nav_select(id = 'tabs', selected = tab_site, session = main_session)
    })


    # output$testing <- shiny::renderPrint({
    #   start_out$images()
    # })
  })
}
