# this script contains render functions in JS for the rhandsontables
# given the column configuration, create custom render functions in JS for the
# automatic input validation for each cell (invalid cells get pink background and tippy with explanation)
# need different renderers for different column types

renderer_char <- function(required = NULL, min_length = NULL, max_length = NULL, regex_pattern = NULL, unique = NULL){
  check_required <- ifelse(is.null(required), "false", ifelse(required, "true", "false"))
  minl <- ifelse(is.null(min_length), -1, min_length)
  maxl <- ifelse(is.null(max_length), 10000, max_length)
  regp <- ifelse(is.null(regex_pattern), "", regex_pattern)
  check_regex <- ifelse(is.null(regex_pattern), "false", 'true')
  check_unique <- ifelse(is.null(unique), "false", ifelse(unique, "true", "false"))

  htmlwidgets::JS(shiny::HTML(sprintf("
    function(instance, td, row, col, prop, value, cellProperties) {
      // remove old tippy if necessary
      if(td.hasOwnProperty('_tippy')) {
        td._tippy.destroy();
      }

      var isValid = true;
      var message = '';

      // check if value is empty
      if (value === null || value === '') {
        if (%s) {
          isValid = false;
          message = 'required field';
        }
      // check char length
      } else if (value.length < %s || value.length > %s) {
        isValid = false;
        message = 'invalid length';
      // check regex pattern
      } else if (%s) {
        var regex = new RegExp('%s');
        if (!regex.test(value)) {
          isValid = false;
          message = 'invalid format';
        }
      // check uniqueness
      } else if (%s) {
        var data = instance.getDataAtCol(col);
        var duplicates = data.filter(function(val, index, arr) {
          return arr.indexOf(val) !== index && val === value;
        });
        if (duplicates.length > 0) {
          isValid = false;
          message = 'duplicate values';
        }
      }

      if (!isValid) {
        // set background color and tooltip
        td.style.background = 'var(--data-invalid)';
        tippy(td, { content: message });
      } else {
        td.style.background = '';
      }

      Handsontable.renderers.TextRenderer.apply(this, arguments);

      return td;
    }", check_required, minl, maxl, check_regex, regp, check_unique)))
}

renderer_text <- function(required = NULL){
  check_required <- ifelse(is.null(required), "false", ifelse(required, "true", "false"))

  htmlwidgets::JS(shiny::HTML(sprintf("
    function(instance, td, row, col, prop, value, cellProperties) {

      Handsontable.renderers.HtmlRenderer.apply(this, arguments);

      // remove old tippy if necessary
      if(td.hasOwnProperty('_tippy')) {
        td._tippy.destroy();
      }

      var isValid = true;
      var message = '';

      // check if value is empty
      if (value === null || value === '') {
        if (%s) {
          isValid = false;
          message = 'required field';
        }
      }

      if (!isValid) {
        // set background color and tooltip
        td.style.background = 'var(--data-invalid)';
        tippy(td, { content: message });
      } else {
        td.style.background = '';
      }

      return td;
    }", check_required)))
}


renderer_drop <- function(required = NULL, options){
  check_required <- ifelse(is.null(required), "false", ifelse(required, "true", "false"))
  options_js <- jsonlite::toJSON(options, auto_unbox = TRUE)

  htmlwidgets::JS(shiny::HTML(sprintf("
    function(instance, td, row, col, prop, value, cellProperties) {
      // remove old tippy if necessary
      if (td.hasOwnProperty('_tippy')) {
        td._tippy.destroy();
      }

      var isValid = true;
      var message = '';

      // check if value is empty
      if (value === null || value === '') {
        if (%s) {
          isValid = false;
          message = 'required field';
        }
      } else if (%s.indexOf(value) === -1) {
        // check if value is in options
        isValid = false;
        message = 'invalid choice';
      }

      if (!isValid) {
        // set background color and tooltip
        td.style.background = 'var(--data-invalid)';
        tippy(td, { content: message });
      } else {
        td.style.background = '';
      }


      Handsontable.renderers.DropdownRenderer.apply(this, arguments);

      return td;
    }", check_required, options_js)))

}

renderer_auto <- function(required = NULL, options){
  check_required <- ifelse(is.null(required), "false", ifelse(required, "true", "false"))
  #options_js <- paste0("[", paste0(sprintf("'%s'", options), collapse = ", "), "]")
  options_js <- jsonlite::toJSON(options, auto_unbox = TRUE)

  htmlwidgets::JS(shiny::HTML(sprintf("
    function(instance, td, row, col, prop, value, cellProperties) {
      // remove old tippy if necessary
      if (td.hasOwnProperty('_tippy')) {
        td._tippy.destroy();
      }

      var isValid = true;
      var message = '';

      // check if value is empty
      if (value === null || value === '') {
        if (%s) {
          isValid = false;
          message = 'required field';
        }
      } else if (%s.indexOf(value) === -1) {
        // check if value is in options
        isValid = false;
        message = 'invalid choice';
      }

      if (!isValid) {
        // set background color and tooltip
        td.style.background = 'var(--data-invalid)';
        tippy(td, { content: message });
      } else {
        td.style.background = '';
      }


      Handsontable.renderers.AutocompleteRenderer.apply(this, arguments);

      return td;
    }", check_required, options_js)))

}

renderer_num <- function(required = NULL, min_val = NULL, max_val = NULL){
  check_required <- ifelse(is.null(required), "false", ifelse(required, "true", "false"))
  check_min_val <- ifelse(is.null(min_val), "false", "true")
  minv <- ifelse(is.null(min_val), "null", min_val)
  check_max_val <- ifelse(is.null(max_val), "false", "true")
  maxv <- ifelse(is.null(max_val), "null", max_val)

  htmlwidgets::JS(shiny::HTML(sprintf("
    function(instance, td, row, col, prop, value, cellProperties) {
      // remove old tippy if necessary
      if(td.hasOwnProperty('_tippy')) {
        td._tippy.destroy();
      }

      var isValid = true;
      var message = '';
      var num_value = Number(value)

      // check if value is empty, and if required, set invalid
      if (value === null || value === '') {
        if (%s) {
          isValid = false;
          message = 'required field';
        }
      } else if (isNaN(num_value)) {
        // check if value is a number
        isValid = false;
        message = 'not a number';
      } else {
        // check value against min_val if provided
        if (%s && num_value < %s) {
          isValid = false;
          message = 'out of range';
        }
        // check value againts max_val if provided
        if (%s && num_value > %s) {
          isValid = false;
          message = 'out of range';
        }
      }

      if (!isValid) {
        // set background color and tooltip
        td.style.background = 'var(--data-invalid)';
        tippy(td, { content: message });
      } else {
        td.style.background = '';
      }

      Handsontable.renderers.NumericRenderer.apply(this, arguments);

      return td;
    }", check_required, check_min_val, minv, check_max_val, maxv)))
}

renderer_check <- function(required = NULL, min_checks = NULL, max_checks = NULL){
  # if required, we need at least one checked box
  mincb <- ifelse(is.null(required), 0, ifelse(required, 1, 0))
  # if min_checks is given and > 1, we update mincb
  mincb <- ifelse(is.null(min_checks), mincb, ifelse(min_checks > 1, min_checks, mincb))
  maxcb <- ifelse(is.null(max_checks), 10000, max_checks)

  htmlwidgets::JS(shiny::HTML(sprintf("
  function(instance, td, row, col, prop, value, cellProperties) {
    // remove old tippy if necessary
        if(td.hasOwnProperty('_tippy')) {
          td._tippy.destroy();
        }

    var isValid = true;
    var message = '';

    var data = instance.getDataAtCol(col);

    // check for bad values: catch non-boolean values (e.g. pasted text)
    if (value !== null && value !== true && value !== false) {
      isValid = false;
      message = 'invalid';
    }

    // find how many boxes are checked
    var true_count = data.filter(function(val) { return val === true; }).length;

    if (true_count < %s) {
      isValid = false;
      message = 'too few checked';
    } else if (true_count > %s) {
      isValid = false;
      message = 'too many checked';
    }

    if (!isValid) {
      // set background color and tooltip
      td.style.background = 'var(--data-invalid)';
      tippy(td, { content: message });
    } else {
      td.style.background = '';
    }

    td.classList.add('htCenter');

    Handsontable.renderers.CheckboxRenderer.apply(this, arguments);
    return td;
  }", mincb, maxcb)))
}


renderer_date <- function(required = NULL){
  check_required <- ifelse(is.null(required), "false", ifelse(required, "true", "false"))

  htmlwidgets::JS(shiny::HTML(sprintf("
    function(instance, td, row, col, prop, value, cellProperties) {
      // remove old tippy if necessary
      if(td.hasOwnProperty('_tippy')) {
        td._tippy.destroy();
      }

      var isValid = true;
      var message = '';
      // expect YYYY-MM-DD format
      var dateRegex = /^\\d{4}-\\d{2}-\\d{2}$/;

      // check if value is empty, and if required, set invalid
      if (value === null || value === '') {
        if (%s) {
          isValid = false;
          message = 'required field';
        }
      } else if (!dateRegex.test(value) || isNaN(Date.parse(value))) {
        isValid = false;
        message = 'invalid date';
      }

      if (!isValid) {
          // set background color and tooltip
          td.style.background = 'var(--data-invalid)';
          tippy(td, { content: message });
      } else {
        td.style.background = '';
      }

      Handsontable.renderers.DateRenderer.apply(this, arguments);
      return td;
      }", check_required)))
}

build_col_renderer <- function(col_config) {
  switch(col_config$htType,
    character    = renderer_char(col_config$required, col_config$minLength,
                                 col_config$maxLength, col_config$pattern, col_config$unique),
    text         = renderer_text(col_config$required),
    numeric      = renderer_num(col_config$required, col_config$minimum, col_config$maximum),
    dropdown     = renderer_drop(col_config$required, col_config$enum),
    autocomplete = renderer_auto(col_config$required, get_options(col_config$options)),
    checkbox     = renderer_check(col_config$required, col_config$min_checks, col_config$max_checks),
    date         = renderer_date(col_config$required),
    NULL
  )
}

build_tbl_renderers <- function(tbl_props) {
  lapply(tbl_props, build_col_renderer)
}

# default numeric display format: integers without decimals, otherwise up to
# 6 decimals with trailing zeros trimmed (rhandsontable defaults to 2 decimals;
# more decimals expose floating point noise)
num_format <- function(col_config) {
  if (col_config$type[1] == 'integer') '0.' else list(mantissa = 6, trimMantissa = TRUE)
}

# blocks entry of non-integer values in numeric columns with htInteger
int_validator_js <- htmlwidgets::JS("
  function(value, callback) {
    callback(value === null || value === '' || Number.isInteger(Number(value)));
  }")

hot_col_wrapper <- function(ht, col, col_config, renderer_js = NULL) {
  readOnly <- col_config$readOnly %||% FALSE
  if (is.null(renderer_js)) renderer_js <- build_col_renderer(col_config)
  switch(col_config$htType,
    character    = ht |> rhandsontable::hot_col(col, renderer = renderer_js, readOnly = readOnly),
    text         = ht |> rhandsontable::hot_col(col, renderer = renderer_js, readOnly = readOnly),
    numeric      = ht |> rhandsontable::hot_col(col, type = 'numeric',
                     format = col_config$htFormat %||% num_format(col_config),
                     validator = if (isTRUE(col_config$htInteger)) int_validator_js,
                     renderer = renderer_js, readOnly = readOnly, allowInvalid = FALSE),
    dropdown     = ht |> rhandsontable::hot_col(col, type = 'dropdown',
                     source = col_config$enum, renderer = renderer_js, readOnly = readOnly),
    autocomplete = ht |> rhandsontable::hot_col(col, type = 'autocomplete',
                     source = get_options(col_config$options), renderer = renderer_js, readOnly = readOnly),
    checkbox     = ht |> rhandsontable::hot_col(col, type = 'checkbox',
                     renderer = renderer_js, readOnly = readOnly, allowInvalid = FALSE),
    date         = ht |> rhandsontable::hot_col(col, type = 'date', dateFormat = "YYYY-MM-DD",
                     renderer = renderer_js, readOnly = readOnly),
    ht
  )
}




tippy_renderer <- function(tippies) {
  tippies_js <- jsonlite::toJSON(tippies, auto_unbox = T, null = "null")
  htmlwidgets::JS(shiny::HTML(
  sprintf("
    function(col, th) {
      var tippies_js = %s;
      var message = tippies_js[col];
      if(th.hasOwnProperty('_tippy')) {th._tippy.destroy()} // destroy previous tippy instance if it exists
      if (message != null && message != '') {
        tippy(th, { content: message });
      }
    }", tippies_js)))
}


#' Render a metadata input rhandsontable with per-column validators and tooltips
#'
#' Builds an editable rhandsontable with column headers, tippy tooltips and the
#' per-column validation renderers derived from the schema-based column configs.
#' Column headers and tooltips are ordered to match `data`.
#'
#' @param data data.frame to display.
#' @param tbl_props Named list of column configs (from `get_tbl_props()`).
#' @param renderers Named list of JS renderers (from `build_tbl_renderers()`);
#'   if `NULL`, renderers are built per column on the fly.
#' @param fixed_cols Number of left columns to freeze (default 0).
#' @param col_widths Optional named vector of relative column widths (px);
#'   unlisted columns get 120. If `NULL` (default), columns size to their
#'   values, between their header / dropdown options and 300. Columns are
#'   stretched to fill the table.
#' @param editable Optional column names to render as editable with
#'   validation renderers; all other columns are read-only without validation.
#'   If `NULL` (default), all columns are rendered as editable.
#' @returns An `rhandsontable` htmlwidget.
render_meta_hot <- function(data, tbl_props, renderers = NULL, fixed_cols = 0,
                            col_widths = NULL, editable = NULL) {
  colHeaders <- sapply(tbl_props, function(x) x$title)[names(data)]
  # wrap headers that are longer than their column's values or dropdown
  # options (headers also used as hot_col keys)
  val_chars <- purrr::map_int(
    data, function(x) max(nchar(as.character(x)), 0L, na.rm = TRUE))
  # dropdown options plus the arrow
  enum_chars <- purrr::map_int(tbl_props[names(data)], function(x) {
    if (identical(x$htType, "dropdown")) max(nchar(x$enum), 0L, na.rm = TRUE) + 3L else 0L
  })
  colHeaders <- stats::setNames(
    purrr::map2_chr(colHeaders, pmax(val_chars, enum_chars, 18), function(h, w) {
      gsub("\n", "<br>", stringr::str_wrap(h, width = w))
    }),
    names(colHeaders))
  header_lines <- strsplit(colHeaders, "<br>", fixed = TRUE)
  header_chars <- purrr::map_int(header_lines, function(x) max(nchar(x)))
  # columns size to their values (also while typing), at least as wide as the
  # widest header line and dropdown option, at most 300px (longer values wrap)
  min_widths <- pmax(header_chars, enum_chars) * 7 + 20
  # one header height for all columns, so the frozen left columns line up
  n_lines <- max(lengths(header_lines))
  tippies    <- sapply(tbl_props, function(x) x$description)[names(data)]

  ht_height <- min(max(nrow(data) * ht_row_height, ht_min_height), ht_max_height)

  ht <- rhandsontable::rhandsontable(
    data,
    digits = NA, # full precision in JSON (rhandsontable default rounds to 4 digits)
    rowHeaders = TRUE,
    contextMenu = FALSE,
    stretchH = "all",
    height = ht_height,
    colHeaders = unname(colHeaders),
    columnHeaderHeight = 6 + 18 * n_lines,
    modifyColWidth = htmlwidgets::JS(sprintf(
      "function(width, col) {
        var minw = %s;
        return Math.min(Math.max(width || 0, minw[col]), 300);
      }", jsonlite::toJSON(unname(min_widths)))),
    afterGetColHeader = tippy_renderer(tippies))
  if (fixed_cols > 0) {
    ht <- ht |> rhandsontable::hot_cols(fixedColumnsLeft = fixed_cols)
  }
  if (!is.null(col_widths)) {
    widths <- col_widths[names(data)]
    widths[is.na(widths)] <- 120
    ht <- ht |> rhandsontable::hot_cols(colWidths = unname(widths))
  }
  editable <- editable %||% names(data)
  purrr::reduce(
    names(colHeaders),
    function(ht, col) {
      if (col %in% editable) {
        hot_col_wrapper(ht, colHeaders[col], tbl_props[[col]], renderers[[col]])
      } else {
        hot_col_readonly(ht, colHeaders[col], tbl_props[[col]])
      }
    },
    .init = ht
  )
}

# read-only column without validation renderer
hot_col_readonly <- function(ht, col, col_config) {
  switch(col_config$htType,
    numeric  = ht |> rhandsontable::hot_col(col, type = "numeric",
                 format = col_config$htFormat %||% num_format(col_config),
                 readOnly = TRUE),
    checkbox = ht |> rhandsontable::hot_col(col, type = "checkbox", readOnly = TRUE),
    date     = ht |> rhandsontable::hot_col(col, type = "date",
                 dateFormat = "YYYY-MM-DD", readOnly = TRUE),
    ht |> rhandsontable::hot_col(col, readOnly = TRUE)
  )
}


# hot_col_wrapper <- function(ht, col, col_config) {
#   readOnly <- col_config$readOnly %||% FALSE
#   # for char cols:
#   if (col_config$type == 'character'){
#     renderer_js <- renderer_char(
#       required = col_config$required,
#       min_length = col_config$min_length,
#       max_length = col_config$max_length,
#       regex_pattern = col_config$regex_pattern,
#       unique = col_config$unique
#     )
#     ht %>%
#       rhandsontable::hot_col(
#         col,
#         renderer = renderer_js,
#         readOnly = readOnly
#       )
#     # for text /html cols:
#   } else if (col_config$type == 'text'){
#     renderer_js <- renderer_text(
#       required = col_config$required
#     )
#     ht %>%
#       rhandsontable::hot_col(
#         col,
#         renderer = renderer_js,
#         readOnly = readOnly
#       )
#     # for numeric cols:
#   } else if (col_config$type == 'numeric') {
#     renderer_js <- renderer_num(
#       required = col_config$required,
#       min_val = col_config$min_val,
#       max_val = col_config$max_val
#     )
#     ht %>%
#       rhandsontable::hot_col(
#         col,
#         type = 'numeric',
#         format = col_config$format,
#         renderer = renderer_js,
#         readOnly = readOnly
#       )
#     # for dropdown cols:
#   } else if (col_config$type == 'dropdown') {
#     renderer_js <- renderer_drop(
#       required = col_config$required,
#       options = get_options(col_config$options)
#     )
#     ht %>%
#       rhandsontable::hot_col(
#         col,
#         type = 'dropdown',
#         source = get_options(col_config$options),
#         renderer = renderer_js,
#         readOnly = readOnly
#       )
#     # or autocomplete
#   } else if (col_config$type == 'autocomplete') {
#     renderer_js <- renderer_auto(
#       required = col_config$required,
#       options = get_options(col_config$options)
#     )
#     ht %>%
#       rhandsontable::hot_col(
#         col,
#         type = 'autocomplete',
#         source = get_options(col_config$options),
#         renderer = renderer_js,
#         readOnly = readOnly
#       )
#     # for checkbox cols:
#   } else if (col_config$type == 'checkbox') {
#     renderer_js <- renderer_check(
#       required = col_config$required,
#       min_checks = col_config$min_checks,
#       max_checks = col_config$max_checks
#     )
#     ht %>%
#       rhandsontable::hot_col(
#         col,
#         type = 'checkbox',
#         renderer = renderer_js,
#         readOnly = readOnly
#       )
#     # for date cols:
#   } else if (col_config$type == 'date') {
#     renderer_js <- renderer_date(
#       required = col_config$required
#     )
#     ht %>%
#       rhandsontable::hot_col(
#         col,
#         type = 'date',
#         dateFormat = "YYYY-MM-DD",
#         renderer = renderer_js,
#         readOnly = readOnly
#       )
#   }
# }
