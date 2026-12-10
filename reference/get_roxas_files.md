# Compile ROXAS (AI) files

Returns a data frame with the shared prefix and file paths of the four
types of relevant ROXAS (AI) files (i.e., images, cell measurements,
ring measurements, and ROXAS settings resp. ROXAS AI metadata files)
found under the given path(s). By default, it recurses into any
subdirectories except those explicitly excluded. The files are
identified by matching on the standard naming suffixes produced by ROXAS
resp. ROXAS AI, see the Details below. The input path(s) should include
either ROXAS or ROXAS AI files, not both.

## Usage

``` r
get_roxas_files(path_in, roxas_version, exclude_dirs = NULL, recurse = TRUE)
```

## Arguments

- path_in:

  A character vector of one or more paths.

- roxas_version:

  Which software was used to create the files, either `"roxas"` or
  `"roxas_ai"`.

- exclude_dirs:

  Optional character vector of subdirectory names that should not be
  searched for ROXAS (AI) files (e.g., `"unused_files"`).

- recurse:

  If `TRUE` (default), subdirectories of `path_in` are also searched; if
  `FALSE`, only files directly in `path_in` are used.

## Value

A data frame with columns `prefix`, `fname_image`, `fname_settings`,
`fname_cells` and `fname_rings` containing the common prefixes and full
file paths.

## Details

For ROXAS, the required files per image are:

- The original image file (e.g., `{IMAGEID}.jpg`).

- The ROXAS settings file (`{IMAGEID}_ROXAS_Settings.txt`).

- The cell measurements output (`{IMAGEID}_Output_Cells.txt`).

- The ring measurements output (`{IMAGEID}_Output_Rings.txt`).

For ROXAS AI, the required files per image are:

- The original image file (`{IMAGEID}.scan.jpg`).

- The ROXAS AI metadata file (`{IMAGEID}.metadata.json`).

- The cell measurements table (`{IMAGEID}.cells_table.csv` or `.txt`).

- The ring measurements table (`{IMAGEID}.rings_table.csv` or `.txt`).

Images without any corresponding ROXAS (AI) files are ignored, sets
lacking only some of the files are returned with a warning. If several
images with the same name exist, the order of preference is `.tif`,
`.tiff`, `.jp2`, `.bmp`, `.jpg`, `.jpeg`, `.pct`, `.pict` for ROXAS, and
`.jpg`, `.jpeg`, `.png`, `.tif`, `.tiff`, `.bmp` `.jp2` for ROXAS AI,
with extensions matched case-insensitively.
