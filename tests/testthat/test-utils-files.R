test_that("find_qwa_files parses type and prefix from the end of the file name", {
  dir <- tempfile()
  dir.create(dir)
  fs::file_create(file.path(dir, c(
    "ds_QWAcells.csv.gz", "ds_QWArings.csv.gz", "ds_edited_QWArings.csv",
    "ds_QWAmetadata.json", "QWAimages.csv", "ds_QWAprofile_sector5.csv.gz",
    "tria.0000_QWAcells.csv.gz", "img.cells_table.csv", "ds_QWArings_old.csv",
    "notes.txt"
  )))

  res <- find_qwa_files(dir) |> dplyr::arrange(.data$file)
  expect_equal(fs::path_file(res$file), c(
    "QWAimages.csv", "ds_QWAcells.csv.gz", "ds_QWAmetadata.json",
    "ds_QWAprofile_sector5.csv.gz", "ds_QWArings.csv.gz", "ds_edited_QWArings.csv",
    "tria.0000_QWAcells.csv.gz"))
  expect_equal(res$type, c("images", "cells", "metadata", "profile", "rings", "rings", "cells"))
  expect_equal(res$prefix, c(NA, "ds", "ds", "ds", "ds", "ds_edited", "tria.0000"))
})

test_that("qwa_file_path builds names that find_qwa_files recognises", {
  expect_equal(qwa_file_path("out", "rings", "csv.gz", "ds"), file.path("out", "ds_QWArings.csv.gz"))
  expect_equal(qwa_file_path("out", "metadata", "json"), file.path("out", "QWAmetadata.json"))
  expect_equal(qwa_file_path("out", "profile", "csv", "ds", "sector5"),
               file.path("out", "ds_QWAprofile_sector5.csv"))
})

test_that("check_qwa_file_name informs only on names not found by type", {
  expect_silent(check_qwa_file_name("out/ds_QWArings.csv.gz", "rings"))
  expect_silent(check_qwa_file_name("QWAmetadata.json", "metadata"))
  expect_silent(check_qwa_file_name("ds_QWAprofile_sector5.csv", "profile"))
  expect_message(check_qwa_file_name("rings.csv", "rings"), "loading by folder")
  expect_message(check_qwa_file_name("ds_QWArings_old.csv", "rings"), "loading by folder")
  expect_message(check_qwa_file_name("ds_QWAcells.csv", "rings"), "loading by folder")
})

test_that("write_replace replaces a file only once the new one is complete", {
  dir <- tempfile()
  dir.create(dir)
  file <- file.path(dir, "ds_QWArings.csv.gz")
  write_replace(file, \(f) vroom::vroom_write(data.frame(a = 1), f, delim = ","))
  expect_equal(vroom::vroom_lines(file), c("a", "1")) # gz compressed, read back

  expect_error(write_replace(file, \(f) {
    writeLines("partial", f)
    stop("write failed")
  }), "write failed")
  expect_equal(vroom::vroom_lines(file), c("a", "1"))
  expect_equal(fs::path_file(fs::dir_ls(dir)), "ds_QWArings.csv.gz")
})
