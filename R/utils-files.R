# rxs2tria output files are named [{prefix}_]QWA{type}.{ext} (cf.
# write_QWAdata()); profiles may carry a variant ({prefix}_QWAprofile_sector5)
qwa_file_regex <- "^(?:(.+)_)?QWA(cells|rings|images|metadata|profile)(_[^.]+)?\\.(?:csv|json)(?:\\.gz)?$"

# type and prefix of rxs2tria output files from their names (NA if not named
# as in qwa_file_regex; a variant only for profiles)
parse_qwa_file_name <- function(file) {
  m <- stringr::str_match(fs::path_file(file), qwa_file_regex)
  ok <- is.na(m[, 4]) | m[, 3] %in% "profile"
  tibble::tibble(type = dplyr::if_else(ok, m[, 3], NA_character_),
                 prefix = dplyr::if_else(ok, m[, 2], NA_character_))
}

#' Find rxs2tria output files in a directory
#'
#' @param dir Directory to search (not recursive).
#' @returns A tibble with `file` (absolute path), `type` (`"cells"`, `"rings"`,
#'   `"images"`, `"metadata"` or `"profile"`), `prefix` (the dataset name,
#'   `NA` if none) and `mtime`, one row per file named as in `qwa_file_regex`.
#' @noRd
find_qwa_files <- function(dir) {
  checkmate::assert_directory_exists(dir)
  files <- fs::dir_ls(fs::path_abs(dir), type = "file")
  tibble::tibble(file = as.character(files), parse_qwa_file_name(files),
                 mtime = fs::file_info(files)$modification_time) |>
    dplyr::filter(!is.na(.data$type))
}

# {dir}/[{dataset_name}_]QWA{type}[_{variant}].{ext}
qwa_file_path <- function(dir, type, ext, dataset_name = NULL, variant = NULL) {
  file.path(dir, paste0(paste(c(dataset_name, paste0("QWA", type), variant), collapse = "_"), ".", ext))
}

# inform if file is not named as find_qwa_files() expects for type
check_qwa_file_name <- function(file, type) {
  if (identical(parse_qwa_file_name(file)$type, type)) return(invisible(TRUE))
  ext <- if (type == "metadata") "json" else "csv"
  variant <- if (type == "profile") "[_{variant}]" else ""
  pattern <- paste0("[{dataset_name}_]QWA", type, variant, ".", ext, "(.gz)")
  cli::cli_inform(c("i" = "{.file {fs::path_file(file)}} is not named {.code {pattern}}, so loading by folder won't find it."))
  invisible(FALSE)
}

# write to a temporary file next to file, then replace file with it, so an
# existing file is only ever replaced by a complete one
write_replace <- function(file, write_fn) {
  tmp <- fs::file_temp("tmp", tmp_dir = fs::path_dir(file), ext = fs::path_ext(file))
  on.exit(if (fs::file_exists(tmp)) fs::file_delete(tmp), add = TRUE)
  write_fn(tmp)
  fs::file_move(tmp, file)
}
