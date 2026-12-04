flags_server <- function(id, main_session, comments_out) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # REACTIVE CONTAINERS ------------------------------------------------------
    # reactive container for input data
    input_data <- shiny::reactiveValues(
      prf_data = NULL,
      rings_data = NULL,
      rxsmeta_data = NULL
    )

    # reactive containers for rings data
    # NOTE: rings_data_org is the basis for the plot, rings_data_edited tracks
    # edits of the flag inputs for selected rings. edits are then propagated back
    # to rings_data_org when the update btn ("Update excluded in plot") is clicked
    rings_data_org <- shiny::reactiveVal(NULL)
    rings_data_edited <- shiny::reactiveVal(NULL)

    # reactive container for image data
    # NOTE: if rxs images with comments provided, save progress on handled comments to this
    images_edited <- shiny::reactiveVal(NULL)

    # reactive containers for currently selected trace / image / year in the
    # plot(s) and table
    sel_woodpiece <- shiny::reactiveVal(NULL)
    sel_image <- shiny::reactiveVal(NULL)
    sel_marker <- shiny::reactiveVal(NULL)

    # reactive containers for plot settings and data
    sel_subplots <- shiny::reactiveVal(c("sd","cov")) # default: show optional subplots
    awaiting_restoration <- shiny::reactiveVal(FALSE)
    shift_ring <- shiny::reactiveVal(NULL)
    shift_image <- shiny::reactiveVal(NULL)

    # reactive containers for table settings and data
    # default: automatic flags plus a few common issues and features
    sel_hot_cols <- shiny::reactiveVal(list(
      disqual = disqual_issues[disqual_issues %in% c(auto_flags, "compression_wood")],
      techn = technical_issues[technical_issues %in% c("cracks", "out_of_focus")],
      other = other_issues[0],
      discrete = discrete_features[discrete_features %in% c("blue_ring", "frost_ring")]
    ))
    excl_flags <- shiny::reactiveVal(NULL)
    current_hot_image <- shiny::reactiveVal(NULL)

    # reactive container for image settings (cf. img_settings_modal)
    img_settings <- shiny::reactiveValues(auto_open = FALSE, pref = "annotated")

    # reactive containers for saving the edited data: paths of the rings and
    # meta confirmed in the save modal (for later quick saves), save folder and
    # dataset name of the save modal
    save_settings <- shiny::reactiveValues(
      not_set = TRUE,
      paths = NULL
    )
    save_dir <- shiny::reactiveVal(NULL)
    save_ds <- shiny::reactiveVal("")
    # user edits since load or last save (meta_unsaved: comment_handled since
    # the last save of the images metadata), and time and file of the last save
    unsaved <- shiny::reactiveVal(FALSE)
    meta_unsaved <- shiny::reactiveVal(FALSE)
    last_saved <- shiny::reactiveVal(NULL)
    # close the app after the save as modal (cf. "Save and close")
    close_after_save <- shiny::reactiveVal(FALSE)

    # reactive container holding the rwl built for the export modal (frozen
    # at the moment the export button is clicked)
    pending_rwl_export <- shiny::reactiveVal(NULL)

    # LOAD INPUT DATA ----------------------------------------------------------
    # only one window of the app may hold data (cf. app_state)
    other_has_data <- function() {
      !is.null(app_state$data_session) &&
        !identical(app_state$data_session, main_session$token)
    }

    # data passed to launch_flags_app() (NULL if none), an option of the
    # input modal
    launch_input <- shiny::getShinyOption("flags_input")
    launch_call <- shiny::getShinyOption("flags_call")

    # source objects of the loaded data, kept unchanged for saving
    src <- shiny::reactiveVal(NULL)

    # load the source objects (cf. read_input_files()) into the app
    load_src <- function(s, err_title = "Error loading data") {
      safe_block({
        res <- prepare_input(s)
        validate_input_dfs(res$prf_data, res$rings_data)
        res$rxsmeta_data <- validate_rxsmeta_df(res$rxsmeta_data, res$rings_data)

        input_data$prf_data <- res$prf_data
        input_data$rings_data <- res$rings_data
        input_data$rxsmeta_data <- res$rxsmeta_data
        src(s)
        save_dir(s$dir)
        save_ds(prefill_ds_name(s))
        save_settings$paths <- NULL
        meta_unsaved(FALSE)
        app_state$data_session <- main_session$token
        # new data: clear the selection and zoom of the previous data
        sel_marker(NULL)
        sel_image(NULL)
        crn_x_axes(NULL)
        shiny::removeModal()
      },
      err_title = err_title,
      err_message = "There was an error reading the provided input data:\n",
      propagate_err = FALSE
      )
    }

    # show the input modal; the counter re-checks its Proceed button
    input_modal_shown <- shiny::reactiveVal(0)
    show_input_modal <- function() {
      shiny::showModal(input_source_modal(ns, launch_input))
      input_modal_shown(shiny::isolate(input_modal_shown()) + 1)
    }

    # input modal on start (and page reload), unless another window holds data
    shiny::observeEvent(TRUE, once = TRUE, {
      if (other_has_data()) {
        shiny::showModal(other_window_modal("load"))
      } else {
        show_input_modal()
      }
    })

    # open input modal when button open_input_modal is clicked
    shiny::observe({
      if (other_has_data()) {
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

    # dynamic ui to provide input data details (cf. input_source_modal)
    output$load_details_ui <- shiny::renderUI({
      shiny::req(input$load_type)

      switch(input$load_type,
        "launch" = build_launch_info(launch_call),
        "folder" = build_folder_inputs(ns),
        "example" = build_example_inputs(ns)
      )
    })

    # folder choice of the input modal (cf. build_folder_inputs())
    folder_roots <- c(
      "Working directory" = shiny::getShinyOption("launch_wd", default = getwd()),
      Home = fs::path_home(),
      shinyFiles::getVolumes()()
    )
    shinyFiles::shinyDirChoose(input, "folder", roots = folder_roots, session = session,
                               allowDirCreate = FALSE)
    # chosen folder and its rxs2tria files, NULL until a folder is chosen
    sel_folder <- shiny::reactive({
      if (!is.list(input$folder)) return(NULL)
      path <- shinyFiles::parseDirPath(folder_roots, input$folder)
      if (length(path) == 1) path
    })
    output$folder_path <- shiny::renderUI(folder_path_ui(sel_folder()))

    folder_files <- shiny::reactive({
      if (!is.null(sel_folder())) rxs2tria:::find_qwa_files(sel_folder())
    })
    # other csv and json files of the folder, to choose files of other names
    folder_other <- shiny::reactive({
      if (is.null(sel_folder())) return(character(0))
      files <- fs::dir_ls(fs::path_abs(sel_folder()), type = "file",
                          regexp = "\\.(csv|json)(\\.gz)?$")
      setdiff(as.character(files), folder_files()$file)
    })

    # one dropdown per file type, the QWA files of the type (preselected, cf.
    # preselect_files()) and the other files of the folder
    output$folder_files_ui <- shiny::renderUI({
      shiny::req(sel_folder())
      qwa_files <- folder_files()
      other <- folder_other()
      if (nrow(qwa_files) == 0 && length(other) == 0) {
        return(shiny::tags$p(
          class = "text-danger small",
          shiny::icon("triangle-exclamation"),
          "No csv or json files in this folder."
        ))
      }
      has_rings <- any(qwa_files$type == "rings")
      pre <- preselect_files(qwa_files)
      # "none" is no file (cf. folder_choice()); selectize treats "" as no
      # selection and shows the first option instead
      file_choices <- function(types, other_ext, none = TRUE) {
        files <- qwa_files$file[qwa_files$type %in% types]
        other <- other[grepl(other_ext, other, ignore.case = TRUE)]
        groups <- list(
          "QWA files" = as.list(stats::setNames(files, fs::path_file(files))),
          "Other files in this folder" = as.list(stats::setNames(other, fs::path_file(other)))
        )
        c(if (none) list("None" = "none"), purrr::compact(groups))
      }
      csv <- "\\.csv(\\.gz)?$"
      csv_json <- "\\.(csv|json)(\\.gz)?$"
      shiny::tagList(
        if (!has_rings) {
          shiny::tags$p(
            class = "text-danger small",
            shiny::icon("triangle-exclamation"),
            "No rings file (..._QWArings.csv(.gz)) in this folder, choose the
             rings file among the other files."
          )
        },
        shiny::selectInput(ns("folder_rings"), "Rings",
                           choices = file_choices("rings", csv, none = !has_rings),
                           selected = if (has_rings) pre$rings else "none"),
        shiny::selectInput(ns("folder_meta"), "Images metadata (QWAmetadata or QWAimages)",
                           choices = file_choices(c("metadata", "images"), csv_json),
                           selected = if (is.na(pre$meta)) "none" else pre$meta),
        shiny::selectInput(ns("folder_prf"), "Sector profile",
                           choices = file_choices("profile", csv),
                           selected = if (is.na(pre$profile)) "none" else pre$profile)
      )
    })

    # changing the rings file selects the metadata and profile of its prefix,
    # if there are any (else the selection is kept)
    shiny::observe({
      files <- folder_files()
      shiny::req(files)
      key <- files$prefix[files$file == input$folder_rings]
      pre <- preselect_files(files, key = dplyr::coalesce(key, ""))
      if (!is.na(pre$meta)) shiny::updateSelectInput(session, "folder_meta", selected = pre$meta)
      if (!is.na(pre$profile)) shiny::updateSelectInput(session, "folder_prf", selected = pre$profile)
    }) |> shiny::bindEvent(input$folder_rings)

    # files of the current folder chosen in a dropdown (removed dropdowns keep
    # their last values)
    folder_choice <- function(id) {
      intersect(input[[id]], c(folder_files()$file, folder_other()))
    }

    # Proceed only with a valid choice: for files, a rings file of the chosen
    # folder (re-checked whenever the modal opens, cf. show_input_modal())
    shiny::observe({
      input_modal_shown()
      ok <- !identical(input$load_type, "folder") ||
        (!is.null(sel_folder()) && shiny::isTruthy(folder_choice("folder_rings")))
      shinyjs::toggleState("confirm_input", condition = ok)
    })

    # when inputs are confirmed, load data (unless another window loaded data
    # while the input modal was open)
    shiny::observe({
      if (other_has_data()) {
        shiny::showModal(other_window_modal("load"))
        return()
      }
      # dir: default folder to save to; files: loaded files (none for the
      # example, never overwritten)
      launch_wd <- shiny::getShinyOption("launch_wd", default = getwd())
      s <- safe_block({
        switch(input$load_type,
          "launch" = c(launch_input, list(
            dir = shiny::getShinyOption("launch_dir") %||% launch_wd
          )),
          "folder" = c(read_input_files(
            path_rings = folder_choice("folder_rings"),
            path_meta = folder_choice("folder_meta"),
            path_prf = folder_choice("folder_prf")
          ), list(dir = sel_folder())),
          "example" = c(read_input_files(
            path_rings = system.file("extdata", "TRIA_example_QWArings.csv.gz",
                                     package = "rxs2tria"),
            path_meta = system.file("extdata", "TRIA_example_QWAmetadata.json",
                                    package = "rxs2tria")
          )[c("data", "meta", "profile")], list(dir = launch_wd))
        )
      },
      err_title = glue::glue("Error loading data from {input$load_type}"),
      err_message = "There was an error reading the provided input data:\n",
      propagate_err = FALSE
      )
      if (!is.null(s)) load_src(s, glue::glue("Error loading data from {input$load_type}"))
    }) |> shiny::bindEvent(input$confirm_input)

    # initialize rings_data_org and its editable copy with input rings data
    shiny::observe({
      df_rings <- input_data$rings_data |>
        init_flag_columns(all_flags) |>
        init_char_columns() |>
        dplyr::select(
          dplyr::all_of(names(input_specs$rings_data$req_cols)),
          dplyr::all_of(names(input_specs$rings_data$opt_cols)), # all exist now
          dplyr::where(is.numeric)
        ) |>
        arrange_rings()

      rings_data_org(df_rings)
      rings_data_edited(df_rings)

      # new data: nothing unsaved yet, the first save asks for the paths again
      unsaved(FALSE)
      last_saved(NULL)
      save_settings$not_set <- TRUE

      # also show the flag columns with values in the loaded data
      flagged <- names(which(count_flagged(df_rings) > 0))
      sel <- sel_hot_cols()
      groups <- list(disqual = disqual_issues, techn = technical_issues,
                     other = other_issues, discrete = discrete_features)
      sel_hot_cols(purrr::imap(groups, \(cols, g) cols[cols %in% c(sel[[g]], flagged)]))
    }) |> shiny::bindEvent(input_data$rings_data)

    # if there are comments to handle, initialize images_edited with input rxsmeta data
    # and show the progress tab, else hide it
    shiny::observe({
      bslib::nav_hide("tabs", target = "comments_panel", session = main_session)

      shiny::req(input_data$rxsmeta_data, input_data$rings_data)
      df_comments <- input_data$rxsmeta_data
      
      # check for comments
      if (!"img_comment" %in% names(df_comments)) {
        df_comments$img_comment <- NA
      }
      df_comments <- df_comments |>
        dplyr::filter(!is.na(img_comment) & img_comment != "",
                      image_label %in% input_data$rings_data$image_label)

      if (nrow(df_comments)>0){
        # initialize/validate comment_handled column
        if (!"comment_handled" %in% names(df_comments)){
          df_comments$comment_handled <- FALSE
        }
        df_comments$comment_handled[is.na(df_comments$comment_handled)] <- FALSE

        df_comments <- df_comments |>
          dplyr::select(
            dplyr::any_of(c("site_label", "species_code", "tree_label", "woodpiece_label", "slide_label")),
            image_label, img_comment, comment_handled
          )
        images_edited(df_comments)
        bslib::nav_show("tabs", target = "comments_panel", session = main_session)
      } else {
        bslib::nav_hide("tabs", target = "comments_panel", session = main_session)
      }
    }) |> shiny::bindEvent(input_data$rxsmeta_data, ignoreNULL = FALSE)


    # UI CHANGES GIVEN INPUT DATA:
    # update sidebar UI based on loaded input data
    shiny::observe({
      shiny::req(input_data$rings_data)
      prf_data <- input_data$prf_data
      rings_data <- input_data$rings_data
      rxsmeta_data <- input_data$rxsmeta_data

      # site and species select inputs
      if (!is.null(rxsmeta_data)) {
        # only offer choices with rings data
        rxsmeta_data <- rxsmeta_data |>
          dplyr::filter(image_label %in% rings_data$image_label)

        shinyjs::show("filt_site")
        
        site_choices <- unique(rxsmeta_data$site_label)
        filt_sites <- site_choices[1]
        
        # species column is opt, only show if we have it
        if ("species_code" %in% names(rxsmeta_data)) {
          shinyjs::show("filt_species")

          species_choices <- unique(rxsmeta_data$species_code)
          shiny::updateSelectInput(session, "filt_species",
                                  choices = species_choices,
                                  selected = species_choices[1])
          # update preselected sites accordingly
          filt_sites <- rxsmeta_data |>
            dplyr::filter(species_code == species_choices[1]) |>
            dplyr::pull(site_label) |>
            unique()

        } else {
          shinyjs::hide("filt_species")
        }
        shiny::updateSelectInput(session, "filt_site",
                                 choices = site_choices,
                                 selected = filt_sites)
      } else {
        shinyjs::hide("filt_site")

        # without rxsmeta, just show all possible wp from rings_data
        wp_choices <- unique(rings_data$woodpiece_label)
        shiny::updateSelectInput(session, "filt_wp",
                                 choices = wp_choices,
                                 selected = wp_choices)
      }
      # parameter select input
      param_choices_ring <- rings_data |>
        dplyr::select(dplyr::where(is.numeric), -year) |>
        names()

      if (!is.null(prf_data)) {
        shinyjs::show("sel_sector")

        param_choices_prf <- prf_data |>
          dplyr::select(dplyr::where(is.numeric), -year, -sector_n) |>
          names()
        shiny::updateSelectInput(
          session, "sel_param",
          choices = list(
            "Ring level"      = param_choices_ring,
            "Agg. cell level" = param_choices_prf
          ),
          selected = param_choices_prf[1]
        )

        sector_choices <- sort(unique(prf_data$sector_n))
        shiny::updateSelectInput(session, "sel_sector",
                                 choices = sector_choices,
                                 selected = sector_choices[1])
      } else {
        shinyjs::hide("sel_sector")
        shiny::updateSelectInput(
          session, "sel_param",
          choices = list(
            "Ring level" = param_choices_ring
          ),
          selected = param_choices_ring[1]
        )
      }

    }) |> shiny::bindEvent(input_data$prf_data,
                           input_data$rings_data,
                           input_data$rxsmeta_data,
                           ignoreInit = TRUE)

    # update filter wp input based on sel site and species (empty filter: all)
    shiny::observe({
      shiny::req(input_data$rxsmeta_data)
      wp_choices <- input_data$rxsmeta_data |>
        dplyr::filter(image_label %in% input_data$rings_data$image_label)
      if (shiny::isTruthy(input$filt_site)) {
        wp_choices <- wp_choices |>
          dplyr::filter(site_label %in% input$filt_site)
      }
      if (shiny::isTruthy(input$filt_species)) {
        wp_choices <- wp_choices |>
          dplyr::filter(species_code %in% input$filt_species)
      }
      wp_choices <- wp_choices |>
        dplyr::pull(woodpiece_label) |>
        unique()
      shiny::updateSelectInput(
        session, "filt_wp",
        choices = wp_choices,
        selected = wp_choices
      )
    }) |> shiny::bindEvent(input$filt_site, input$filt_species,
                           ignoreInit = TRUE, ignoreNULL = FALSE)

    # species and site filters show all choices; if the selection in one leaves
    # no data with the other, the other is reset to all its choices with data
    shiny::observe({
      shiny::req(input_data$rxsmeta_data, input$filt_species, input$filt_site)
      df <- input_data$rxsmeta_data |>
        dplyr::filter(image_label %in% input_data$rings_data$image_label,
                      species_code %in% input$filt_species)
      if (!any(df$site_label %in% input$filt_site)) {
        shiny::updateSelectInput(session, "filt_site", selected = unique(df$site_label))
      }
    }) |> shiny::bindEvent(input$filt_species, ignoreInit = TRUE)

    shiny::observe({
      shiny::req(input_data$rxsmeta_data, input$filt_site, input$filt_species)
      df <- input_data$rxsmeta_data |>
        dplyr::filter(image_label %in% input_data$rings_data$image_label,
                      site_label %in% input$filt_site)
      if (!any(df$species_code %in% input$filt_species)) {
        shiny::updateSelectInput(session, "filt_species", selected = unique(df$species_code))
      }
    }) |> shiny::bindEvent(input$filt_site, ignoreInit = TRUE)

    # enable/disable sector selection based on selected parameter
    shiny::observe({
      shiny::req(input_data$prf_data)
      sel_param <- input$sel_param
      if (sel_param %in% names(input_data$prf_data)) {
        shinyjs::enable("sel_sector")
      } else {
        shinyjs::disable("sel_sector")
      }
    }) |> shiny::bindEvent(input$sel_param, ignoreInit = TRUE)



    # MEASUREMENTS PLOT --------------------------------------------------------
    ## UI related ----
    # UI: Plot card header with dynamic woodpiece selection input
    output$selwp <- shiny::renderUI({
      shiny::req(input$filt_wp)
      wp_choices_filt <- input$filt_wp
      shiny::selectInput(
        ns("sel_wp_trace"), NULL,
        choices = wp_choices_filt,
        selected = wp_choices_filt[1],
        selectize = TRUE, multiple = FALSE,
        width = "auto"
      )
    })

    # choosing a different woodpiece via the input: reset marker and image
    # guard: if sel_woodpiece is already set to this value, it came from a plot
    # click (which set sel_woodpiece directly), so skip the reset
    shiny::observe({
      if (!identical(sel_woodpiece(), input$sel_wp_trace)) {
        sel_woodpiece(input$sel_wp_trace)
        sel_marker(NULL)
        sel_image(NULL)
      }
    }) |> shiny::bindEvent(input$sel_wp_trace,
                           ignoreInit = TRUE, ignoreNULL = TRUE)

    # UI: show modal when clicking on plot settings
    shiny::observe({
      shiny::showModal(
        plot_settings_modal(ns, sel_subplots())
      )
    }) |> shiny::bindEvent(input$plot_settings)

    # update selected subplots based on modal input
    shiny::observe({
      sel_subplots(input$sel_plots)
      shiny::removeModal()
    }) |> shiny::bindEvent(input$confirm_plots)

    # variable height for the plot depending on shown subplots; the container
    # can be resized by dragging (www/js/plot_resize.js), and a dragged height
    # (input$plot_height) is kept on rerender
    output$main_plot_ui <- shiny::renderUI({
      shiny::req(df_selwp())
      default_height <- compute_plot_height(sel_subplots())
      height <- shiny::isolate(input$plot_height) %||% default_height
      shiny::div(
        class = "plot-resizable",
        style = paste0("height: ", height, "px"),
        `data-default-height` = default_height,
        `data-input-id` = ns("plot_height"),
        plotly::plotlyOutput(ns("main_plot"), height = "100%")
      )
    })

    ## data prepraration ----
    # define REACTIVES as basis for plot(s)
    # create a color palette for the plot based on the max. nr of traces
    color_palette <- shiny::reactive({
      shiny::req(input_data$rings_data)
      # use all woodpieces (not filtered) to keep colors consistent when changing filters
      wp_labels_all <- sort(unique(input_data$rings_data$woodpiece_label))
      pal <- extend_palette(base_palette, length(wp_labels_all),
                            contrasting = TRUE)
      pal <- setNames(pal, wp_labels_all)
      pal
    })

    # reactive df_crn as basis for chronology traces
    df_crn <- shiny::reactive({
      # wait until sel_param follows new input data (one flush later)
      shiny::req(rings_data_org(), input$filt_wp, input$sel_param,
                 input$sel_param %in% c(names(rings_data_org()), names(input_data$prf_data)))

      df <- build_chronology_df(
        rings_data = rings_data_org(),
        prf_data = input_data$prf_data,
        filt_wp = input$filt_wp,
        sel_param = input$sel_param,
        sel_sector = input$sel_sector,
        show_excl = input$show_excl
      )

      if (input$apply_detrend) { # apply detrending (fit on included years)
        df <- detrend_crn(df, input$sel_param, method = "Spline", nyrs = 32)
      }

      df
    })

    # reactive df_selwp for trace of selected woodpiece
    # (includes also exclude_dupl years for plotting markers not on curve)
    # wait until sel_woodpiece follows a change of filt_wp (one flush later)
    df_selwp <- shiny::reactive({
      shiny::req(df_crn(), sel_woodpiece(), sel_woodpiece() %in% input$filt_wp)
      dplyr::filter(df_crn(), woodpiece_label == sel_woodpiece())
    })

    # reactive df_otherwps for traces of all other woodpieces
    df_otherwps <- shiny::reactive({
      shiny::req(df_crn(), sel_woodpiece(), sel_woodpiece() %in% input$filt_wp)
      df_crn() |>
        dplyr::filter(woodpiece_label != sel_woodpiece(), !exclude_dupl)
    })

    # reactive df for sample depth plot
    df_sd <- shiny::reactive({
      if (!"sd" %in% sel_subplots()) return(NULL)
      shiny::req(df_crn())
      build_sample_depth_df(df_crn())
    })

    # reactive df for coverage plot
    df_cov <- shiny::reactive({
      if (!"cov" %in% sel_subplots()) return(NULL)
      shiny::req(rings_data_org(), sel_woodpiece())
      build_coverage_df(rings_data_org(), sel_woodpiece())
    })

    # TODO: update sel_marker when inputs change?
    # TODO: check if ok for single woodpiece?

    # load js callbacks as strings
    js_sync_hover <- readLines("www/js/sync_hover_sd.js") |>
      paste(collapse = "\n")
    js_traces <- readLines("www/js/traces_to_input.js") |>
      paste(collapse = "\n")


    ## plot creation ----
    output$main_plot <- plotly::renderPlotly({
      shiny::validate(
        shiny::need(shiny::isTruthy(df_selwp()),
                    "Please provide input data"))
      shiny::validate(
        shiny::need(any(!is.na(df_selwp()$vals)),
                    "No data to display for the selected parameter and filters."))

      cat("=== PLOT RENDERING ===\n")
      cat("Time:", format(Sys.time()), "\n")

      p_crn <- build_crn_plot(df_otherwps(), df_selwp(),
                              sel_woodpiece(), color_palette())

      if ("sd" %in% sel_subplots()) {
        p_sd <- build_sample_depth_plot(df_sd())
      } else {
        p_sd <- NULL
      }

      if ("cov" %in% sel_subplots()) {
        p_cov <- build_coverage_plot(df_cov(), sel_woodpiece())
      } else {
        p_cov <- NULL
      }

      fig <- assemble_main_plot(crn_plot = p_crn, sd_plot = p_sd,
                                cov_plot = p_cov, sel_param = input$sel_param)

      # attach JS callbacks
      if ("sd" %in% sel_subplots()) {
        fig <- fig |> htmlwidgets::onRender(js_sync_hover)
      }
      fig <- fig |> htmlwidgets::onRender(js_traces, data = ns("traces_crn"))

      fig

    }) |> shiny::bindEvent(df_selwp(), df_otherwps(), df_sd(), df_cov())


    # TODO: highlight row of selected image in cov plot?
    #   plotly::layout(shapes = list(list(type = "line",x0 = 0,
    #                                     x1 = 1,
    #                                     xref = "paper",
    #                                     y0 = sel_img,
    #                                     y1 = sel_img,
    #                                     line = list(color = 'red', width = 3),
    #                                     layer = "below")))


    ## plot rerendering --------------------------------------------------------
    # if plot data changes (-> render), set flag to restore state after render
    # (could set inside renderPlotly, but want to ignore init)
    shiny::observe({
      awaiting_restoration(TRUE)
    }) |> shiny::bindEvent(df_selwp(), df_otherwps(), df_sd(), df_cov(),
                           ignoreInit = TRUE)

    # restore state of plot
    # NOTE to self: tried with other triggers rather than traces_crn, e.g. a
    # render_counter(), onFlushed, ... but this seems to be the only way to
    # achieve the intended effect
    shiny::observe({
      shiny::req(awaiting_restoration())
      shiny::req(input$traces_crn) # require that input$traces_crn is available (->plot render complete)

      cat("... restoring state:\n")

      current_traces <- input$traces_crn

      p <- plotly::plotlyProxy("main_plot", session)

      # if we have axes limits from previous render, reset them
      # TODO: maybe also y if param not changed?
      x_axes <- crn_x_axes()
      if (!is.null(x_axes) &&
           !is.null(x_axes$x_min) &&
             !is.null(x_axes$x_max)) {
        cat("... restoring x axes limits\n")
        p <- p |>
          plotly::plotlyProxyInvoke(
            method = "relayout",
            list(
              "xaxis.range[0]" = x_axes$x_min,
              "xaxis.range[1]" = x_axes$x_max
            )
          )
      } else {
        cat("... no axes limits to restore\n")
      }

      if (input$show_mean) {
        cat("... redrawing mean trace\n")
        df_data <- df_crn() |> dplyr::filter(!exclude_dupl)
        sel_mean <- input$sel_mean
        df_mean <- calc_mean_vals(df_data, sel_mean)
        p <- draw_mean_trace(p, df_mean$year, df_mean$vals, sel_mean)
      } else {
        cat("... no mean trace to draw\n")
      }

      if (shiny::isTruthy(sel_marker())) {
        cat("... redrawing sel ring markers\n")
        marker <- sel_marker()
        sel_wp <- sel_woodpiece()
        # get up-to-date ywp_val and color in case of sel param, detrend, show_excl, apply_changes
        # NOTE: superfluous if rerender is due to click on other woodpiece, but rerun anyway
        new_marker <- update_marker_info(marker, df_selwp(), input$sel_param)
        sel_marker(new_marker)
        # plot was just fully rebuilt (awaiting_restoration), so no marker
        # trace exists yet regardless of what input$traces_crn (possibly
        # stale, round-tripped from a prior cycle) reports -> force add
        p <- draw_sel_marker(p, new_marker, list(), sel_subplots())
      } else {
        cat("... no sel marker(s) to draw\n")
      }

      cat("... redrawing excluded markers\n")
      excl_markers <- get_excl_markers(sel_woodpiece(), df_selwp(), rings_data_edited())
      # same reasoning as draw_sel_marker above: force add, don't trust
      # possibly-stale current_traces for the existence check
      p <- draw_excl_markers(p, excl_markers, list())

      cat("... rerender complete\n")
      awaiting_restoration(FALSE) # only do it once

      p

    }) |> shiny::bindEvent(input$traces_crn, ignoreNULL = TRUE, ignoreInit = TRUE)


    # PLOT REACTIVITY ----------------------------------------------------------
    ## plot clicks -------------------------------------------------------------
    # capture click events on crn or cov plots, identify clicked trace and role

    # TRUE once plot data exist; unlike df_selwp(), it does not change with
    # filters, so data changes do not replay the last click in plot_click()
    plot_ready <- shiny::reactiveVal(FALSE)
    shiny::observe(plot_ready(TRUE)) |>
      shiny::bindEvent(df_selwp(), once = TRUE)

    plot_click <- shiny::reactive({
      shiny::req(plot_ready())
      event <- plotly::event_data(
        "plotly_click", source = "crn_plot", priority = "event"
      )
      shiny::req(nrow(event) == 1) # filter out double clicks somehow capturing two points

      current_traces <- shiny::isolate(input$traces_crn)
      clicked_trace <- purrr::keep(current_traces,
                                   ~.x$curveNumber == event$curveNumber)
      clicked_role <- clicked_trace[[1]]$meta$role

      if (!clicked_role %in% c("selwp", "covlines", "otherwp")) {
        return(NULL)
      }

      event$role <- clicked_role
      event$wp_label <- if (clicked_role == "otherwp") {
        names(clicked_trace)
      } else {
        clicked_trace[[1]]$meta$wp_label
      }

      event
    })

    # react to plot click: switch wp or draw updated marker directly
    shiny::observe({
      shiny::req(!awaiting_restoration()) # avoid running if plot is being rerendered
      cat(".   plot click\n")

      click_data <- plot_click()
      if (click_data$role == "otherwp") {
        shiny::showModal(
          switch_selwp_modal(ns, click_data$wp_label)
        )
      } else {
        new_marker <- resolve_click_marker(click_data, df_selwp(), input$sel_param)
        sel_marker(new_marker)
        sel_image(new_marker$ycov_val)

        p <- plotly::plotlyProxy("main_plot", session)
        draw_sel_marker(p, new_marker, input$traces_crn, sel_subplots())
      }

    }) |> shiny::bindEvent(plot_click(), ignoreNULL = TRUE, ignoreInit = FALSE)

    # confirmed click on other woodpiece
    shiny::observe({
      shiny::removeModal()
      click_data <- plot_click()
      new_marker <- resolve_click_marker(click_data, df_otherwps(), input$sel_param)

      sel_marker(new_marker)
      sel_image(new_marker$ycov_val)
      sel_woodpiece(new_marker$wp_label)
      # tirggers plot rerender via sel_woodpiece() > df_selwp(), df_otherwps() > plot

      # sync the UI input without triggering the sel_wp_trace observer's reset logic
      shiny::updateSelectInput(session, "sel_wp_trace", selected = new_marker$wp_label)

    }) |> shiny::bindEvent(input$confirm_wp)

    ## ring shifts -------------------------------------------------------------
    # capture and track direction of ring shift (button or keybinding)
    shiny::observe({
      cat(".   shift ring next\n")
      shift_ring(list(
        dir = "next",
        nonce = sample(1e6, 1)
      ))
    }) |> shiny::bindEvent(input$next_ring)

    shiny::observe({
      cat(".   shift ring prev\n")
      shift_ring(list(
        dir = "prev",
        nonce = sample(1e6, 1)
      ))
    }) |> shiny::bindEvent(input$prev_ring)

    # update the selected marker after shift
    shiny::observe({
      shiny::req(sel_marker())
      sel_wp <- sel_marker()$wp_label
      current_year <- sel_marker()$year
      direction <- shift_ring()$dir

      new_marker <- resolve_shift_marker(sel_wp, current_year, direction,
                                         df_selwp(), input$sel_param)
      if (is.null(new_marker)) {
        shiny::showNotification(
          glue::glue("No {ifelse(direction=='next','later','earlier')} year available for this woodpiece."),
          type = "warning")
        return(NULL)
      }

      sel_marker(new_marker)
      # only update sel_image() if necessary to avoid hot rerender
      if (!identical(sel_image(), new_marker$ycov_val)) {
        sel_image(new_marker$ycov_val)
      }

      # redraw marker(s)
      p <- plotly::plotlyProxy("main_plot", session)
      draw_sel_marker(p, new_marker, input$traces_crn, sel_subplots())

    }) |> shiny::bindEvent(shift_ring(), ignoreNULL = TRUE, ignoreInit = TRUE)


    ## image shifts -------------------------------------------------------------
    # capture and track directions of image shift
    shiny::observe({
      cat(".   shift image next\n")
      shift_image(list(
        dir = "next",
        nonce = sample(1e6, 1)
      ))
    }) |> shiny::bindEvent(input$next_img)

    shiny::observe({
      cat(".   shift image prev\n")
      shift_image(list(
        dir = "prev",
        nonce = sample(1e6, 1)
      ))
    }) |> shiny::bindEvent(input$prev_img)

    # update the selected image after shift
    shiny::observe({
      shiny::req(sel_image())
      direction <- shift_image()$dir

      img_order <- df_selwp() |> 
        dplyr::slice_min(year, n=1, by = "image_label", with_ties = FALSE) |> 
        dplyr::arrange(year) |> dplyr::pull(image_label)
      idx_current <- match(sel_image(), img_order)
      idx_new <- if (direction == "next") idx_current + 1L else idx_current - 1L

      if (is.na(idx_new) || idx_new < 1L || idx_new > length(img_order)) {
        shiny::showNotification(
          glue::glue("No {ifelse(direction=='next','later','earlier')} image available for this woodpiece."),
          type = "warning"
        )
        return(NULL)
      }

      # update sel_image, reset sel_marker and remove marker from plot
      sel_image(img_order[[idx_new]])
      sel_marker(NULL)
      p <- plotly::plotlyProxy("main_plot", session)
      clear_sel_marker(p, input$traces_crn, sel_subplots())

    }) |> shiny::bindEvent(shift_image(), ignoreNULL = TRUE, ignoreInit = TRUE)


    ## hot row changes ---------------------------------------------------------
    shiny::observe({
      # require single selected?
      shiny::req(flags_out())
      sel_wp <- sel_woodpiece()
      sel_img <- sel_image()
      new_year <- as.integer(rownames(flags_out())[input$sel_hot_row])

      if (shiny::isTruthy(sel_marker()) && sel_marker()$year == new_year) {
        return(NULL) # same row
      }

      new_marker <- resolve_row_marker(sel_wp, sel_img, new_year, df_selwp(), input$sel_param)

      sel_marker(new_marker)
      # no update to sel_image required

      # redraw sel marker(s)
      p <- plotly::plotlyProxy("main_plot", session)
      draw_sel_marker(p, new_marker, input$traces_crn, sel_subplots())

    }) |> shiny::bindEvent(input$sel_hot_row, ignoreNULL = TRUE)


    ## x axis changes ----------------------------------------------------------
    # capture axis limit changes for the x axis via plotly relayout events
    crn_change_axes <- shiny::reactive({
      shiny::req(df_selwp())
      plotly::event_data("plotly_relayout",
                         source = "crn_plot")
    })

    crn_x_axes <- shiny::reactiveVal(NULL)

    shiny::observe({
      relayout <- crn_change_axes()

      # ignore events that don't affect the x-axis (e.g. yaxis changes)
      x_autorange <- !is.null(relayout[["xaxis.autorange"]])
      has_x_range  <- !is.null(relayout[["xaxis.range[0]"]])
      shiny::req(x_autorange || has_x_range)

      if (x_autorange) {
        x_axes <- list(x_min = NULL, x_max = NULL)
      } else {
        x_axes <- list(
          x_min = relayout[["xaxis.range[0]"]],
          x_max = relayout[["xaxis.range[1]"]]
        )
      }

      crn_x_axes(x_axes)
    }) |> shiny::bindEvent(crn_change_axes())


    ## excluded rings markers --------------------------------------------------
    # capture edits on the excl flags column specifically
    shiny::observe({
      new_col <- flags_out()$exclude_issues
      if (!identical(new_col, excl_flags())) {
        excl_flags(new_col)
      }
    }) |> shiny::bindEvent(flags_out(), ignoreInit = TRUE)

    # if exclude flags are edited, update markers
    # NOTE: show_excl / change of sel_wp handled via plot rerender
    shiny::observe({
       shiny::req(excl_flags())
       cat(".   excl flags update\n")
      # TODO: do not trigger if excl_flags change but only because image is changed

      excl_markers <- get_excl_markers(sel_woodpiece(), df_selwp(), rings_data_edited())

      p <- plotly::plotlyProxy("main_plot", session)
      draw_excl_markers(p, excl_markers, input$traces_crn)

    }) |> shiny::bindEvent(excl_flags())


    ## mean crn trace ----------------------------------------------------------
    shiny::observe({
      shiny::req(df_crn())
      cat(".   mean crn update\n")

      has_mean_trace <- "mean_trace" %in% names(input$traces_crn)

      p <- plotly::plotlyProxy("main_plot", session)
      # remove existing mean trace (either no longer shown or needs to be
      # recalculated)
      if (has_mean_trace) {
        crn_curveNumber <- input$traces_crn[['mean_trace']]$curveNumber
        p <- p |> plotly::plotlyProxyInvoke("deleteTraces", crn_curveNumber)
      }

      # recalculate and redraw mean trace only if shown
      if (input$show_mean) {
        df_data <- df_crn() |> dplyr::filter(!exclude_dupl)
        sel_mean <- input$sel_mean
        df_mean <- calc_mean_vals(df_data, sel_mean)
        p <- draw_mean_trace(p, df_mean$year, df_mean$vals, sel_mean)
      }

      p
    }) |> shiny::bindEvent(input$show_mean, input$sel_mean)

    ## correlation info in card footer -----------------------------------------
    output$corr_info_ui <- shiny::renderUI({
      # compute and display correlation between selected woodpiece trace
      # and the (selected) mean, within the current x-axis range
      msg <- calculate_correlation(df_selwp(), df_crn(), crn_x_axes(), input$sel_mean)
      shiny::HTML(msg)
    })


    # FLAGS TABLE --------------------------------------------------------------
    # load js callbacks as strings
    js_escape <- readLines("www/js/escape_keybinding.js") |>
      paste(collapse = "\n")

    js_selrow <- readLines("www/js/selrow_to_input.js") |>
      paste(collapse = "\n")

    js_layout <- readLines("www/js/hot_layout.js") |>
      paste(collapse = "\n")

     # add selected row tracking to hot
    
    # UI: hot card header title with dynamic selected image
    output$selimg <- shiny::renderUI({
      shiny::req(sel_image())
      shiny::strong(sel_image())
    })

    # centered comment + handled checkbox in hot card header, if comment exists
    output$selcomment <- shiny::renderUI({
      shiny::req(sel_image())
      shiny::req(shiny::isTruthy(images_edited()))
      selimg_comment <- images_edited() |>
        dplyr::filter(image_label == sel_image())
      shiny::req(nrow(selimg_comment) > 0)

      shiny::div(
        style = "display: flex; align-items: center; gap: 8px;",
        shiny::em(glue::glue("Comment: {selimg_comment$img_comment}")),
        shiny::checkboxInput(ns("comment_handled"), "handled",
                             value = selimg_comment$comment_handled)
      )
    })

    # update images_edited()$comment_handled when user clicks the checkbox
    # (also fires when the checkbox is rerendered for another image, so only
    # on a changed value)
    shiny::observe({
      shiny::req(images_edited(), sel_image())
      df <- images_edited()
      img <- sel_image()
      shiny::req(!identical(df$comment_handled[df$image_label == img], input$comment_handled))
      df[df$image_label == img,"comment_handled"] <- input$comment_handled
      images_edited(df)
      unsaved(TRUE)
      meta_unsaved(TRUE)
    }) |> shiny::bindEvent(input$comment_handled, ignoreInit = TRUE, ignoreNULL = TRUE)


    # UI: show modal when clicking on table settings
    shiny::observe({
      shiny::showModal(
        hot_settings_modal(ns, sel_hot_cols(), count_flagged(rings_data_edited()))
      )
    }) |> shiny::bindEvent(input$tbl_settings)

    # update selected table columns based on modal inputs
    shiny::observe({
      shiny::removeModal()
      sel_hot_cols(
        list(
          disqual = intersect(input$sel_cols_issues, disqual_issues),
          techn = intersect(input$sel_cols_issues, technical_issues),
          other = intersect(input$sel_cols_issues, other_issues),
          discrete = intersect(input$sel_cols_features, discrete_features)
        )
      )
    }) |> shiny::bindEvent(input$confirm_cols)

    # "Select all · none" links per column group in the modal
    purrr::iwalk(flag_col_groups, \(g, id) {
      shiny::observe({
        shiny::updateCheckboxGroupInput(session, id, selected = g$choices)
      }) |> shiny::bindEvent(input[[paste0(id, "_all")]])
      shiny::observe({
        shiny::updateCheckboxGroupInput(session, id, selected = character(0))
      }) |> shiny::bindEvent(input[[paste0(id, "_none")]])
    })

    # prepare reactive as basis for hot
    df_rings_hot <- shiny::reactive({
      shiny::req(sel_image())
      sel_disq <- unname(sel_hot_cols()$disqual)
      sel_techn <- unname(sel_hot_cols()$techn)
      sel_other <- unname(sel_hot_cols()$other)
      sel_feat <- unname(sel_hot_cols()$discrete)
      rings_data_edited() |>
        dplyr::filter(image_label == sel_image()) |>
        dplyr::select(
          year,
          dplyr::all_of(c(
            "duplicate_ring","exclude_dupl",
            "exclude_issues","affected_tissue",
            sel_disq, sel_techn, sel_other,
            sel_feat,"comment"))
        ) |>
        tibble::column_to_rownames("year")
    }) |> shiny::bindEvent(sel_image(), input$confirm_cols)

    # render the HOT
    # reactive to df_rings_hot() < sel_image(), sel_hot_cols() changes
    output$img_flags <- rhandsontable::renderRHandsontable({
      df_rings <- df_rings_hot()

      current_hot_image(sel_image())
      if (shiny::isTruthy(sel_marker())){
        selring_idx <- which(rownames(df_rings) == sel_marker()$year) - 1 
      } else {
        selring_idx <- -1
      }
      
      ro_ids_dupl <- which(rep(TRUE, nrow(df_rings))) - 1
      ro_ids_excldupl <- which(!df_rings$duplicate_ring) - 1
      warn_col_ids <- which(names(df_rings) %in% disqual_issues) - 1

      # no height: the table grows to show all rows, the page scrolls;
      # column widths and header rotation are set in www/js/hot_layout.js
      hot <- rhandsontable::rhandsontable(
        df_rings,
        stretchH = "all",
        contextMenu = FALSE
      ) |> # style the mandatory columns
      rhandsontable::hot_col(
        "duplicate_ring",
        type = "checkbox", halign = "htCenter",
        renderer = renderer_cb_ro(ro_ids_dupl, hot_color_dupl)
      ) |>
      rhandsontable::hot_col(
        "exclude_dupl",
        type = "checkbox", halign = "htCenter",
        renderer = renderer_cb_dupl(ro_ids_excldupl, hot_color_dupl)
      ) |>
      rhandsontable::hot_col(
        "exclude_issues",
        type = "checkbox", halign = "htCenter",
        renderer = renderer_cb_val(warn_col_ids, hot_color_excl)
      ) |>
      rhandsontable::hot_col(
        "affected_tissue",
        type = "dropdown", source = c("", "all", "ew", "lw"),
        # native select the size of the cell (the dropdown editor's list
        # took the width of the whole row); type dropdown keeps the validator
        editor = "select", selectOptions = c("", "all", "ew", "lw"),
        renderer = renderer_dd(hot_color_excl)
      ) |>
      rhandsontable::hot_col(
        "comment",
        renderer = renderer_txt(hot_color_iss1)
      )

      # style the optional flag columns depending on which are shown
      n_opt_cols <- purrr::map(sel_hot_cols(), length)
      opt_col_colors <- rep(c(hot_color_iss1, hot_color_iss2,
                          hot_color_iss1, hot_color_iss2),
                        times = n_opt_cols)
      all_opt_cols <- purrr::list_c(sel_hot_cols())
      names(opt_col_colors) <- unname(all_opt_cols)

      if (length(all_opt_cols) > 0) {
        hot <- purrr::reduce(
          all_opt_cols, # need names in df
          function(ht, col) {
            ht |> rhandsontable::hot_col(col, type = "checkbox", halign = "htCenter",
                                         renderer = renderer_cb(opt_col_colors[col]))
          },
          .init = hot
        )
      }

      hot |>
        # add esc key functionality to table
        htmlwidgets::onRender(js_escape) |>
        # keep track of user selected row in table
        htmlwidgets::onRender(js_selrow,
                              data = list(
                                selrow_idx = selring_idx,
                                input_id = ns("sel_hot_row"))) |>
        # column widths and horizontal or rotated headers depending on the
        # available width (px; text_share of the table width for comment)
        htmlwidgets::onRender(js_layout,
                              data = list(
                                text_col = "comment",
                                text_share = 0.25, text_min = 200, text_max = 400,
                                fixed_widths = list(affected_tissue = 80),
                                min_width = 28))

    }) |> shiny::bindEvent(df_rings_hot(), ignoreNULL = TRUE)

    # HOT REACTIVITY -----------------------------------------------------------

    ## update highlighted row --------------------------------------------------
    # if selected marker is updated but still in same image, update highlighted row
    shiny::observe({
      shiny::req(sel_marker())
      shiny::req(identical(sel_marker()$ycov_val, current_hot_image()))
      # get the row index from current table data
      df <- df_rings_hot()
      new_idx <- which(rownames(df) == sel_marker()$year) - 1

      shinyjs::runjs(sprintf("
        var widget = HTMLWidgets.find('#%s');
        if (widget && widget.hot) {
          widget.hot._highlightedRow = %s;
          widget.hot.render();
        }
      ", ns("img_flags"), new_idx))
    }) |> shiny::bindEvent(sel_marker(), ignoreNULL = TRUE)


    ## capture hot edits -------------------------------------------------------
    # reactive to capture hot edits
    flags_out <- shiny::reactive({
      shiny::req(input$img_flags)
      # rhandsontable may pass values in checkbox columns as JSON strings ("true"/"false")
      # coerce back to logical for R
      all_cols <- c(input_specs$rings_data$req_cols, input_specs$rings_data$opt_cols)
      logical_col_names <- names(all_cols[all_cols == "l"])
      rhandsontable::hot_to_r(input$img_flags) |>
        dplyr::mutate(dplyr::across(dplyr::any_of(logical_col_names), as.logical))
    })

    # user edits (edit, paste, autofill) send their changes, loading data does not
    shiny::observe({
      if (!is.null(input$img_flags$changes$changes)) unsaved(TRUE)
    }) |> shiny::bindEvent(input$img_flags)

    # update rings_data_edited with the edited flags from the hot
    shiny::observe({
      sel_img <- sel_image()
      sel_wp <- sel_woodpiece()

      df_rings <- rings_data_edited()

      df_flags <- flags_out() |>
        tibble::rownames_to_column("year") |>
        dplyr::mutate(year = as.integer(year),
                      image_label = sel_img)

      # make corresponding changes in overlapping images for duplicate ring updates
      df_flags_w_dupl <- get_dupl_updates(df_flags, df_rings, sel_img, sel_wp)

      # update the flags in the rings data frame
      df_rings_new <- df_rings |>
        dplyr::rows_update(df_flags_w_dupl, by = c("image_label", "year"))

      rings_data_edited(df_rings_new)
    }) |> shiny::bindEvent(flags_out(), ignoreInit = TRUE, ignoreNULL = TRUE)

  
    ## enter key to select cell ------------------------------------------------
    shiny::observe({
      shiny::req(sel_image(), flags_out())
      df_hot <- flags_out()

      if (shiny::isTruthy(sel_marker())) {
        # marker exists: select its row in HOT
        marker <- sel_marker()
        row_idx <- which(rownames(df_hot) == as.character(marker$year))
        if (length(row_idx) == 0) return(NULL)
      } else {
        # no marker: select first row and set sel_marker
        row_idx <- 1L
        first_year <- as.integer(rownames(df_hot)[[1L]])
        new_marker <- resolve_row_marker(
          sel_woodpiece(), sel_image(), first_year, df_selwp(), input$sel_param
        )
        sel_marker(new_marker)
        p <- plotly::plotlyProxy("main_plot", session)
        draw_sel_marker(p, new_marker, input$traces_crn, sel_subplots())
      }

      # select the cell in the 3rd column (i.e. exclude_issues)
      shinyjs::runjs(sprintf("
        var hot = HTMLWidgets.find('#%s');
        if (hot && hot.hot) {
          hot.hot.selectCell(%d, 2);
          hot.hot.scrollViewportTo(%d, 2);
        }
      ", ns("img_flags"), row_idx - 1L, row_idx - 1L))
    }) |> shiny::bindEvent(input$enter_key)


    ## apply edits to plot -----------------------------------------------------
    # clicking the apply button updates rings_data_org() > df_crn() > plot rerender
    shiny::observe({
      shiny::req(rings_data_edited())
      rings_data_org(rings_data_edited())
    }) |> shiny::bindEvent(input$apply_changes)


    # GOTO IMG FROM COMMENTS TAB -----------------------------------------------
    shiny::observe({
      shiny::req(comments_out$goto_img())
      clicked_img <- comments_out$goto_img()
      prev_img <- sel_image()

      if (!shiny::isTruthy(prev_img) || prev_img != clicked_img$image){
        sel_image(clicked_img$image)
        crn_x_axes(NULL)
        sel_marker(NULL)

        prev_wp <- sel_woodpiece()
        if (prev_wp != clicked_img$woodpiece) {
          # causes plot rerender via sel_woodpiece() > df_selwp();
          # set it first so the sel_wp_trace observer skips its reset
          sel_woodpiece(clicked_img$woodpiece)
          shiny::updateSelectInput(session, "sel_wp_trace", selected = clicked_img$woodpiece)
        } else {
          p <- plotly::plotlyProxy("main_plot", session)
          clear_sel_marker(p, input$traces_crn, sel_subplots())
        }
      }
     
    }) |> shiny::bindEvent(comments_out$goto_img())


    # OPEN IMAGES --------------------------------------------------------------
    # image types for the roxas version of the images data; all if unknown
    img_types <- shiny::reactive({
      rxsmeta <- input_data$rxsmeta_data
      rv <- attr(rxsmeta, "roxas_version") %||% rxs2tria:::infer_rv_from_data(rxsmeta)
      if (is.null(rv)) names(image_types) else image_types_rv[[rv]]
    })

    shiny::observe({
      shiny::showModal(img_settings_modal(ns, img_settings, img_types()))
    }) |> shiny::bindEvent(input$img_settings)

    shiny::observe({
      shiny::removeModal()
      img_settings$auto_open <- input$auto_open_image
      img_settings$pref <- input$img_pref
    }) |> shiny::bindEvent(input$confirm_img_settings)

    # when button is clicked
    shiny::observe({
      if (!shiny::isTruthy(sel_image())) {
        shiny::showNotification("Select an image to open.", type = "message")
        return()
      }
      sel_img <- sel_image()

      safe_block({
        rxsmeta <- input_data$rxsmeta_data
        fname_cols <- intersect(c("fname_image", "fname_settings", "fname_cells", "fname_rings"),
                                names(rxsmeta))
        if (is.null(rxsmeta) || length(fname_cols) == 0) {
          stop("Provide `QWAimages` data with `$fname_image` (or other `$fname_*`) filepaths to open images.")
        }
        # exactly one row per image_label is ensured at input validation
        img_meta <- rxsmeta |> dplyr::filter(image_label == sel_img)
        # folder of the ROXAS files; the original image may be missing
        any_path <- stats::na.omit(unlist(img_meta[fname_cols]))[1]
        if (is.na(any_path)) {
          stop("No filepaths available in `$", paste(fname_cols, collapse = "`, `$"), "`.")
        }
        image_path <- img_meta$fname_image %||% NA_character_
        base_path <- dirname(any_path)

        # preferred image type first, then the others in fallback order
        types <- c(img_settings$pref, setdiff(img_types(), img_settings$pref))
        found <- find_image_file(base_path, img_meta$org_img_name, image_path, types)
        if (is.null(found)) {
          stop("No image file found in: ", base_path,
               if (!is.na(image_path)) paste0(" (original moved or renamed? ", image_path, ")"))
        }
        if (found$type != img_settings$pref) {
          shiny::showNotification(glue::glue(
            "No {image_types[[img_settings$pref]]} image found, opened {image_types[[found$type]]}."
          ), type = "message")
        }
        browseURL(found$file)
      },
        err_title = glue::glue("Error opening image {sel_img}"),
        err_message = "",
        propagate_err = FALSE
      )

    }) |> shiny::bindEvent(input$show_image, ignoreNULL = TRUE)

    # auto open if sel_image changes if option is TRUE
    shiny::observe({
      shiny::req(img_settings$auto_open)
      cat(glue::glue(".   auto open image {sel_image()}"), "\n")
      # trigger image open button when sel_image changes
      shinyjs::click("show_image")
    }) |> shiny::bindEvent(sel_image(), ignoreNULL = TRUE)


    # SAVING DATA -----------------------------------------------------------
    # show the save modal; close_after: quit the app after saving (cf. "Save
    # and quit"); the counter re-renders its rows
    save_modal_shown <- shiny::reactiveVal(0)
    show_save_modal <- function(close_after = FALSE) {
      close_after_save(close_after)
      shiny::showModal(save_modal(ns, save_ds()))
      save_modal_shown(shiny::isolate(save_modal_shown()) + 1)
    }

    # first click on the save button (no paths yet) or "Save as": save modal;
    # later clicks write to the paths confirmed in the modal
    shiny::observe({
      shiny::req(rings_data_edited())
      if (save_settings$not_set) show_save_modal() else quick_save()
    }) |> shiny::bindEvent(input$save_btn)
    shiny::observe({
      shiny::req(rings_data_edited())
      show_save_modal()
    }) |> shiny::bindEvent(input$save_as_btn)

    # save modal: folder, dataset name (debounced, regenerates the file names)
    # and one row per component (cf. save_defaults())
    shinyFiles::shinyDirChoose(input, "save_folder", roots = folder_roots, session = session)
    shiny::observe({
      shiny::req(is.list(input$save_folder))
      path <- shinyFiles::parseDirPath(folder_roots, input$save_folder)
      if (length(path) == 1) save_dir(path)
    }) |> shiny::bindEvent(input$save_folder)
    output$save_folder_path <- shiny::renderUI(folder_path_ui(save_dir()))
    save_dsname_d <- shiny::debounce(shiny::reactive(input$save_dsname), 500)

    save_labels <- c(rings = "Rings", cells = "Cells", meta = "Images metadata",
                     profile = "Sector profile")
    # components of the loaded data (rows of the save modal)
    save_comps <- shiny::reactive({
      s <- src()
      c("rings", if (!is.null(s$data$cells)) "cells", if (!is.null(s$meta)) "meta",
        if (!is.null(s$profile)) "profile")
    })

    output$save_rows_ui <- shiny::renderUI({
      save_modal_shown()
      s <- src()
      dir <- save_dir()
      ds <- save_dsname_d() %||% save_ds()
      shiny::req(s, dir)
      defs <- save_defaults(s, dir, ds, use_loaded = identical(ds, prefill_ds_name(s)),
                            meta_changed = shiny::isolate(meta_unsaved()))
      shiny::tagList(
        purrr::imap(defs, \(d, comp) save_row(ns, comp, save_labels[[comp]], d)),
        if (is.null(s$data$cells)) save_cells_info(dir, ds)
      )
    })

    # file names of the ticked rows, named by component
    save_targets <- shiny::reactive({
      comps <- save_comps()
      ticked <- comps[vapply(comps, \(comp) isTRUE(input[[paste0("save_", comp)]]), logical(1))]
      vapply(ticked, \(comp) trimws(input[[paste0("save_file_", comp)]] %||% ""), character(1))
    })

    # status per row: existing file, new file or same name as another row
    purrr::walk(names(save_labels), function(comp) {
      output[[paste0("save_status_", comp)]] <- shiny::renderUI({
        file <- trimws(input[[paste0("save_file_", comp)]] %||% "")
        shiny::req(nzchar(file), save_dir())
        note <- if (sum(save_targets() == file) > 1) {
          "Same name as another row"
        } else if (fs::file_exists(fs::path(save_dir(), file))) {
          "Replaces the existing file"
        } else {
          "New file"
        }
        shiny::tags$span(note, class = "small")
      })
    })

    # Save only with a file name per ticked row, all different
    shiny::observe({
      files <- save_targets()
      shinyjs::toggleState("save_confirm",
                           condition = all(nzchar(files)) && !anyDuplicated(files))
    })

    # edited data for saving and returning on close (cf. prepare_flags_out())
    flags_data_out <- function() {
      prepare_flags_out(src(),
                        rings_data_edited(),
                        input_data$rings_data |> init_char_columns(),
                        handled = images_edited())
    }

    # save the components with a path (cf. save_flags_out()), TRUE on success
    save_paths <- function(paths) {
      saved <- isTRUE(save_flags_out(flags_data_out(), paths))
      if (saved) {
        if (!is.null(paths$meta)) meta_unsaved(FALSE)
        unsaved(meta_unsaved())
        last_saved(list(time = Sys.time(), file = fs::path_file(paths$rings)))
      }
      saved
    }

    # quick save: the rings, and the images metadata if comment_handled
    # changed; the save modal if there is no metadata path yet
    quick_save <- function(close_after = FALSE) {
      if (meta_unsaved() && is.null(save_settings$paths$meta)) {
        show_save_modal(close_after)
        return(FALSE)
      }
      save_paths(list(
        rings = save_settings$paths$rings,
        meta = if (meta_unsaved()) save_settings$paths$meta
      ))
    }

    # on confirm in the save modal, save the ticked rows; later quick saves
    # write the rings and meta to the same paths
    shiny::observe({
      files <- save_targets()
      paths <- as.list(stats::setNames(as.character(fs::path(save_dir(), files)), names(files)))
      shiny::removeModal()
      shiny::req(rings_data_edited())
      if (save_paths(paths)) {
        save_settings$paths <- paths[intersect(names(paths), c("rings", "meta"))]
        save_settings$not_set <- FALSE
        save_ds(input$save_dsname %||% save_ds())
        if (close_after_save()) close_app()
      }
    }) |> shiny::bindEvent(input$save_confirm)

    # unsaved indicator: dot on the save button, title prefix and leave-page
    # guard (www/js/unsaved.js), save state in the save button tooltip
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
    # edited data returned to R on close (cf. launch_flags_app()), NULL
    # without data
    flags_result <- function() {
      if (is.null(rings_data_edited())) return(NULL)
      prepare_flags_return(flags_data_out())
    }

    # stop the app, returning the edited data to R (no leave-page guard after)
    close_app <- function() {
      session$sendCustomMessage("unsaved", list(id = ns("save_btn"), unsaved = FALSE))
      result <- flags_result()
      shiny::showModal(shiny::modalDialog(
        title = "App quit",
        if (!is.null(result)) {
          shiny::p(shiny::HTML(
            "The edited data is the result of <code>launch_flags_app()</code>.
             If you did not assign it (e.g. <code>flags &lt;- launch_flags_app()</code>),
             run <code>flags &lt;- .Last.value</code> straight away."
          ))
        },
        shiny::p("You can close this tab."),
        footer = NULL
      ))
      shiny::stopApp(result)
    }

    # close directly, or ask to save first if there are unsaved changes; not
    # from a window without data while another holds data
    shiny::observe({
      if (other_has_data()) {
        shiny::showModal(other_window_modal("close"))
      } else if (unsaved()) {
        shiny::showModal(close_modal(ns))
      } else {
        close_app()
      }
    }) |> shiny::bindEvent(input$close_btn)

    shiny::observe(close_app()) |> shiny::bindEvent(input$close_nosave)

    # save and close; without paths yet, the save as modal closes after saving
    shiny::observe({
      shiny::removeModal()
      if (save_settings$not_set) {
        show_save_modal(close_after = TRUE)
      } else if (quick_save(close_after = TRUE)) {
        close_app()
      }
    }) |> shiny::bindEvent(input$close_save)

    # closing the window with data, or the last window, also ends the app
    # (returning this window's data), unless a new session connects within a
    # few seconds (page reload, which discards the edits)
    app_state$n_open <- app_state$n_open + 1L
    app_state$n_started <- app_state$n_started + 1L
    session$onSessionEnded(function() {
      app_state$n_open <- app_state$n_open - 1L
      had_data <- identical(app_state$data_session, main_session$token)
      if (had_data) app_state$data_session <- NULL
      result <- shiny::isolate(flags_result())
      n_started <- app_state$n_started
      later::later(function() {
        if (app_state$running && app_state$n_started == n_started &&
              (had_data || app_state$n_open == 0L)) {
          shiny::stopApp(result)
        }
      }, delay = 3)
    })

    # EXPORT RWL ---------------------------------------------------------------
    # build the rwl for the current selection (incl. live edits and
    # detrending, if applied) and open the export modal, prepopulated with
    # the auto-computed scaling factor and default file names
    shiny::observe({
      shiny::req(rings_data_edited(), input$filt_wp, input$sel_param)
      safe_block({
        df_export <- build_chronology_df(
          rings_data = rings_data_edited(),
          prf_data = input_data$prf_data,
          filt_wp = input$filt_wp,
          sel_param = input$sel_param,
          sel_sector = input$sel_sector,
          show_excl = FALSE # NOTE: has no effect, exclude_issues years never included rwl
        )

        if (input$apply_detrend) {
          df_export <- detrend_crn(df_export, input$sel_param,
                                   method = "Spline", nyrs = 32)
        }

        rwl <- rxs2tria:::pivot_rwl(df_export, "vals")
        # short series IDs from the data structure, if available; otherwise
        # dplR::write.tucson() truncates the names (and writes the mapping file)
        rxsmeta <- input_data$rxsmeta_data
        if (!is.null(rxsmeta) && all(c("woodpiece_label", "site_label") %in% names(rxsmeta))) {
          rwl <- tryCatch(
            rxs2tria::rename_for_tucson(rwl, rxsmeta, long.names = TRUE),
            error = function(e) {
              shiny::showNotification(
                "Could not derive short series IDs, names are truncated on export.",
                type = "warning")
              rwl
            }
          )
        }
        # suggest mm for (non-detrended) ring widths, otherwise auto-scale
        is_rw_param <- input$sel_param %in% c("mrw", "eww", "lww") && !input$apply_detrend
        scaled <- if (is_rw_param) {
          tryCatch(
            rxs2tria::scale_for_tucson(rwl, scaling = 0.001),
            error = function(e) NULL
          )
        }
        if (is.null(scaled)) scaled <- suppressMessages(rxs2tria::scale_for_tucson(rwl))
        default_scaling <- attr(scaled, "scaling")
        pending_rwl_export(list(rwl = rwl, default_scaling = default_scaling))

        is_prf_param <- !is.null(input_data$prf_data) &&
          input$sel_param %in% names(input_data$prf_data)
        fname_base <- if (is_prf_param) {
          glue::glue("{input$sel_param}_sctr{input$sel_sector}_scl{default_scaling}")
        } else {
          glue::glue("{input$sel_param}_scl{default_scaling}")
        }

        shiny::showModal(export_rwl_modal(ns,
          default_scaling = default_scaling,
          default_fname = glue::glue("{fname_base}.rwl")
        ))
      },
      err_title = "Error preparing rwl export",
      err_message = "",
      propagate_err = FALSE
      )
    }) |> shiny::bindEvent(input$export_rwl_btn)

    # validate the custom scaling factor, but only while it's shown (i.e.
    # suggested scaling is unchecked); range and power-of-ten checks are
    # delegated to scale_for_tucson()
    iv_gen <- shinyvalidate::InputValidator$new()
    iv_gen$condition(~ !is.null(input$modal_rwl_autoscale) && !input$modal_rwl_autoscale)
    iv_gen$add_rule("modal_rwl_scaling", shinyvalidate::sv_required())
    iv_gen$add_rule("modal_rwl_scaling", function(value) {
      # value is a character string (textInput), not numeric - parse first
      num <- suppressWarnings(as.numeric(value))
      if (is.na(num)) return("Must be a number.")
      tryCatch({
        rxs2tria::scale_for_tucson(pending_rwl_export()$rwl, prec = 0.001, scaling = num)
        NULL
      }, error = function(e) {
        msg <- cli::ansi_strip(conditionMessage(e))
        strsplit(as.character(msg), "\n", fixed = TRUE)[[1]][1]
      })
    })
    iv_gen$enable()

    # only show the scaling factor input when auto-scale is unchecked
    shiny::observe({
      shinyjs::toggle("modal_rwl_scaling", condition = !input$modal_rwl_autoscale)
    }) |> shiny::bindEvent(input$modal_rwl_autoscale)

    # on confirm, apply the (possibly user-adjusted) scaling and write the
    # rwl file, plus the series ID mapping file if a path is given
    shiny::observe({
      shiny::req(pending_rwl_export())
      shiny::req(iv_gen$is_valid())
      safe_block({
        launch_wd <- shiny::getShinyOption("launch_wd", default = getwd())

        scaling <- if (input$modal_rwl_autoscale) {
          pending_rwl_export()$default_scaling
        } else {
          as.numeric(input$modal_rwl_scaling)
        }
        rwl_scaled <- rxs2tria::scale_for_tucson(pending_rwl_export()$rwl,
                                                 prec = 0.001, scaling = scaling)

        fname <- fs::path_abs(input$modal_rwl_fname, start = launch_wd)
        checkmate::assert_path_for_output(fname, overwrite = TRUE)

        # only written by dplR if it truncates the series names, i.e. if no
        # short series IDs could be derived from the data structure
        mapping_fname <- paste0(fs::path_ext_remove(fname), "_mapping.txt")

        dplR::write.tucson(rwl_scaled, fname = fname, long.names = TRUE,
                           mapping.fname = mapping_fname, prec = 0.001)

        shiny::removeModal()
        shiny::showNotification(paste0("Exported rwl to: ", fname), type = "message")
      },
      err_title = "Error exporting rwl",
      err_message = "",
      propagate_err = FALSE
      )
    }) |> shiny::bindEvent(input$export_rwl_confirm)


    # # DEBUG OUTPUT -------------------------------------------------------------
    # output$debug <- shiny::renderPrint({
    #   str(plot_click()[c("curveNumber", "x", "y", "wp_label")])
    # })
    #   #sel_marker()
    #   #sel_subplots()
    #   #flags_out()
    #   #shiny::req(save_settings$initialized)
    #   #images_edited()
    #   #comments_out$goto_img()
    #   df <- traces_to_df(input$traces_crn)
    #   tail(df, 10)
    #   #rings_data_org()
    #   #input$enter_key
    #   #str(input_data$rings_data)
    #   #df_crn()
    #   #pending_rwl_export()
    # })


    # return module exports
    list(
      images_edited = images_edited
    )

  })
}
