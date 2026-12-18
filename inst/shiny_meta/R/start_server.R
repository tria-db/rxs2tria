# MODULE SERVER ----------------------------------------------------------------
start_server <- function(id, main_session, unsaved) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # reactive container for input data; datafiles: only in TRIA dataset
    # files, not edited in the app; submission: FALSE for TRIA dataset files
    # (browse only); n_loads: counts the loads; file: the loaded file (NULL for
    # launch and example data), dir: default folder to save to
    input_meta <- shiny::reactiveValues(
      source = "Please select input source and load data",
      images = NULL,
      dataset_tbls = NULL,
      site_tbls = NULL,
      datafiles = NULL,
      submission = TRUE,
      n_loads = 0,
      file = NULL,
      dir = NULL
    )

    # next button
    # toggle: enable only if we have input data and check_raw is checked
    shiny::observe({
      shinyjs::toggleState(
        id = "btn_next", condition = !is.null(input_meta$images))
    })
    # functionality: switch to next tab
    shiny::observeEvent(input$btn_next, {
      bslib::nav_select(id = 'tabs', selected = tab_general, session = main_session)
    })


    # LOAD INPUT DATA ----------------------------------------------------------
    # data passed to launch_metadata_app() (NULL if none), an option of the
    # input modal
    launch_input <- shiny::getShinyOption("meta_input")
    launch_call <- shiny::getShinyOption("meta_call")
    launch_wd <- shiny::getShinyOption("launch_wd", default = getwd())

    # show the input modal; the counter re-checks its Proceed button
    input_modal_shown <- shiny::reactiveVal(0)
    show_input_modal <- function() {
      shiny::showModal(input_source_modal(ns, launch_input))
      input_modal_shown(shiny::isolate(input_modal_shown()) + 1)
    }

    # input modal on start (and page reload), unless another window holds data
    shiny::observeEvent(TRUE, once = TRUE, {
      if (other_has_data(app_state, main_session)) {
        shiny::showModal(other_window_modal("load"))
      } else {
        show_input_modal()
      }
    })

    # open input modal when button open_input_modal is clicked
    shiny::observe({
      if (other_has_data(app_state, main_session)) {
        shiny::showModal(other_window_modal("load"))
      # warn before discarding unsaved edits
      } else if (unsaved()) {
        shiny::showModal(input_warning_modal(ns))
      } else {
        show_input_modal()
      }
    }) |> shiny::bindEvent(input$open_input_modal)

    # show input source modal after overwrite confirmed
    shiny::observe({
      shiny::removeModal()
      show_input_modal()
    }) |> shiny::bindEvent(input$confirm_overwrite) # cf. input_warning_modal

    # ui to provide input data based on selected option
    output$load_details_ui <- shiny::renderUI({
      shiny::req(input$load_type)
      
      switch(input$load_type,
        "launch" = shiny::tagList(
          shiny::tags$p("Data will be loaded according to your launch call:"),
          shiny::tags$code(launch_call)
        ),
        "file" = file_row(ns("input_file"), ns("input_file_path"),
                          "Select a QWAmetadata (.json) or QWAimages (.csv) file"),
        "example" = shiny::tags$p(
          "Using example dataset attached to package", shiny::tags$code("rxs2tria")
        )
      )
    })

    # file choice of the input modal (cf. file_row())
    file_roots <- c(
      "Working directory" = launch_wd,
      Home = fs::path_home(),
      shinyFiles::getVolumes()()
    )
    shinyFiles::shinyFileChoose(input, "input_file", roots = file_roots, session = session,
                                filetypes = c("json", "csv", "gz"))
    # chosen file, NULL until a file is chosen
    sel_file <- shiny::reactive({
      if (!is.list(input$input_file)) return(NULL)
      path <- as.character(shinyFiles::parseFilePaths(file_roots, input$input_file)$datapath)
      if (length(path) == 1) path
    })
    output$input_file_path <- shiny::renderUI(folder_path_ui(sel_file(), empty = "No file chosen"))

    # Proceed only with a chosen file (re-checked whenever the modal opens,
    # cf. show_input_modal())
    shiny::observe({
      input_modal_shown()
      ok <- !identical(input$load_type, "file") || !is.null(sel_file())
      shinyjs::toggleState("confirm_input", condition = ok)
    })

    # when inputs are confirmed, load data (unless another window loaded data
    # while the input modal was open)
    shiny::observeEvent(input$confirm_input, {
      if (other_has_data(app_state, main_session)) {
        shiny::showModal(other_window_modal("load"))
        return()
      }
      safe_block({
        file <- if (input$load_type == "file") sel_file()
        res <- switch(input$load_type,
          "launch" = launch_input,
          "file" = if (grepl("\\.json(\\.gz)?$", file, ignore.case = TRUE)) {
            rxs2tria::read_QWAmetadata(file)
          } else {
            rxs2tria::read_QWAimages(file)
          },
          "example" = rxs2tria::read_QWAmetadata(
            system.file("extdata", "TRIA_example_QWAmetadata.json", package = "rxs2tria")
          )
        )
        if (inherits(res, "QWAimages")) res <- rxs2tria::QWAmetadata(images = res)
        # TRIA dataset files are published: browsed as loaded, not completed
        submission <- rxs2tria::is_submission(res)
        if (submission) {
          validated <- complete_QWAmetadata_quiet(res)
        } else {
          cli::cli_warn(c("!" = "TRIA dataset file: the dataset is published and opened for browsing only. Changes cannot be saved."))
          validated <- res
        }
        source <- switch(input$load_type,
          "launch" = glue::glue("passed from R session: {launch_call}"),
          "file" = file,
          "example" = "example dataset"
        )
        # generate dataset description template if empty
        if (!shiny::isTruthy(validated$dataset$description)) {
          template <- generate_desc_template(validated$images)
          validated$dataset$description <- template
        }
        # store in reactive containers
        input_meta$source <- source
        input_meta$images <- validated$images
        input_meta$dataset_tbls <- validated[c("dataset","authors","funding","related")]
        input_meta$site_tbls <- validated[c("sites","trees","woodpieces","slides")]
        input_meta$datafiles <- validated$datafiles
        input_meta$submission <- submission
        input_meta$n_loads <- input_meta$n_loads + 1
        input_meta$file <- file
        input_meta$dir <- switch(input$load_type,
          "launch" = shiny::getShinyOption("launch_dir") %||% launch_wd,
          "file" = fs::path_dir(file),
          "example" = launch_wd
        )
        app_state$data_session <- main_session$token

        shiny::removeModal()
      }, err_title = "Error reading data", propagate_err = FALSE)
    })

    # output with source of input data
    output$file_status <- shiny::renderUI({
      if (is.null(input_meta$images)) {
        shiny::tags$code(input_meta$source,
             class = 'code-output text-body-secondary')
      } else {
        shiny::tags$code(input_meta$source, class = 'code-output')
      }
    })


    # RENDER SHINYTREE ---------------------------------------------------------
    # create data.tree and shinyTree compatible JSON of data structure
    dtree_json <- shiny::reactive({
      shiny::req(input_meta$images)

      df_dtree <- input_meta$images |>
        dplyr::select(site_label, species_code, tree_label, woodpiece_label, slide_label, image_label, org_img_name)
      df_dtree <- df_dtree |>
        dplyr::mutate(
          tree = stringr::str_remove(tree_label, glue::glue("({site_label}_)*({species_code}_)*")),
          woodpiece = stringr::str_remove(woodpiece_label, glue::glue("{tree_label}_*")),
          slide = stringr::str_remove(slide_label, glue::glue("{woodpiece_label}_*")),
          image = stringr::str_remove(image_label, glue::glue("{slide_label}_*"))
        ) |>
        dplyr::mutate(
          dplyr::across(c('woodpiece', 'slide'),
          \(x) stringr::str_replace(x, "^$", "(n.a.)"))) |>
        dplyr::mutate(DS = 'dataset', .before = 1) |> # need a root name for data.tree
        tidyr::unite('pathString', DS, site_label, tree_label, woodpiece_label, slide_label, image_label, sep = '/', remove = FALSE)

      dtree <- data.tree::FromDataFrameTable(
        df_dtree,
        colLevels = list(NULL, NULL, c('species_code','tree'),
                         'woodpiece', 'slide', 'org_img_name'))

      for (site in dtree$children) {
        site$state <- c(selected = TRUE, loaded = TRUE, opened = TRUE)
        site$icon <- "glyphicon glyphicon-map-marker"
        site$text <- paste0('<strong>',site$name, '</strong>')
        for (tree in site$children) {
          tree$icon <- "glyphicon glyphicon-tree-conifer"
          tree$text <- paste0('<b>', paste(tree$species_code, tree$tree), '</b>', sprintf("   [<i>label:</i> %s]", tree$name))
          for (wp in tree$children) {
            wp$icon <- "fa fa-bore-hole"
            wp$state <- c(opened = TRUE, loaded = TRUE)
            wp$text <- paste0('<strong>', wp$woodpiece, '</strong>', sprintf("   [<i>label:</i> %s]", wp$name))
            for (slide in wp$children) {
              slide$icon <- "fa fa-vial"
              slide$state <- c(opened = TRUE, loaded = TRUE)
              slide$text <- paste0('<strong>', slide$slide, '</strong>', sprintf("   [<i>label:</i> %s]", slide$name))
              for (img in slide$children) {
                img$icon <- "glyphicon glyphicon-picture"
                img$text <- paste0('<strong>', img$image, '</strong>', sprintf("   [<i>label:</i> %s | <i>org image name:</i> %s]", img$name, img$org_img_name))
              }
            }
          }
        }
      }

      shinyTree::treeToJSON(dtree, pretty = TRUE)
    })

    output$tree <- shinyTree::renderTree({
      shiny::validate(shiny::need(!is.null(input_meta$images), "No data to show"))

      dtree_json()
      })


    # HANDSONTABLE IMAGES -----------------------------------------------------
    # for the conditional panel with the column selection
    output$roxas_data_available <- shiny::reactive({
      !is.null(input_meta$images)
    })
    shiny::outputOptions(output, "roxas_data_available", suspendWhenHidden = FALSE)

    image_data_in <- shiny::reactiveVal(NULL)

    # TODO: the first one here is the roxas schema, adapt to work also for roxas ai
    tbl_props_cl <- rxs2tria:::get_tbl_props(full_schema$properties$images$anyOf[[1]])$properties
    tbl_props_ai <- rxs2tria:::get_tbl_props(full_schema$properties$images$anyOf[[2]])$properties

    # columns editable in the images table, shown last (followed by comment_handled)
    editable_cols <- c("only_ew", "img_comment")

    df_hot <- shiny::reactive({
      shiny::req(image_data_in())

      rv <- rxs2tria:::infer_rv_from_data(image_data_in())
      tbl_props <- if (rv == "roxas_ai") tbl_props_ai else tbl_props_cl

      col_groups <- purrr::map_chr(tbl_props, "dtColGroup")
      sel_colgroups <- input$cols_meta
      sel_cols <- col_groups[col_groups %in% sel_colgroups] |> names()
      # image_label and editable columns are always shown
      sel_cols <- union(c("image_label", sel_cols), c(editable_cols, "comment_handled"))

      # display formats for read-only columns (as text, not written back, see
      # image_data_out); datetimes as text also avoids the date picker
      fmt_datetime <- function(x) {
        if (inherits(x, "POSIXt")) format(x, "%Y-%m-%d %H:%M") else substr(as.character(x), 1, 16)
      }
      image_data_in() |>
        dplyr::select(dplyr::any_of(sel_cols)) |>
        dplyr::mutate(
          dplyr::across(dplyr::any_of(c(
            "meas_created_at","img_created_at",
            "rings_segmentation_datetime","cells_segmentation_datetime")),
          fmt_datetime),
          dplyr::across(dplyr::any_of("img_size"),
            \(x) ifelse(is.na(x), NA_character_, sprintf("%.1f MB", x / 1e6)))
        ) |>
        dplyr::relocate(dplyr::any_of(c(editable_cols, "comment_handled")),
                        .after = dplyr::last_col())
    })

    shiny::observeEvent(input_meta$images, {
      image_data_in(input_meta$images)
    })

    observe_hot_edits(input, "image_table", unsaved)

    output$image_table <- rhandsontable::renderRHandsontable({
      shiny::validate(shiny::need(!is.null(image_data_in()), "No data to show"))

      rv <- rxs2tria:::infer_rv_from_data(image_data_in())
      tbl_props <- if (rv == "roxas_ai") tbl_props_ai else tbl_props_cl

      render_meta_hot(df_hot(), tbl_props, fixed_cols = 1, editable = editable_cols)
    })

    # create dataframe reactive to hot update
    image_data_out <- shiny::reactive({
      df_out <- rhandsontable::hot_to_r(input$image_table)
      if (!is.null(df_out) && nrow(df_out)>0) {
        # safeguard type conversion for hot edits
        if ("only_ew" %in% names(df_out)) {
          df_out <- df_out |> 
            dplyr::mutate(only_ew = as.logical(.data$only_ew))
        }
        # merge edits into full img_data_in (only editable columns, as other
        # columns are hidden or display-formatted)
        df_in <- image_data_in()
        df_out <- df_in |> dplyr::rows_update(
          df_out[intersect(c("image_label", editable_cols), names(df_out))],
          by = "image_label")
      }
      df_out      
    }) |> shiny::bindEvent(input$image_table)

    # output$testing <- shiny::renderPrint({
    #   image_data_out()
    # })

    # return the input meta and val check for use in other tabs
    return(
      list(
        has_data = shiny::reactive(!is.null(input_meta$images)),
        # source of the loaded data, a new list on each load (cf. n_loads)
        src = shiny::reactive(list(
          n = input_meta$n_loads, file = input_meta$file, dir = input_meta$dir
        )),
        datafiles = shiny::reactive(input_meta$datafiles),
        submission = shiny::reactive(input_meta$submission),
        images = image_data_out,
        dataset_tbls = shiny::reactive(input_meta$dataset_tbls),
        site_tbls = shiny::reactive(input_meta$site_tbls)
        #val_checks = validation_checks
      )
    )

  }) # end of moduleServer
}


