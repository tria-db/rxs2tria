# Step-by-step instructions

This vignette walks through each step of the data preparation process,
from raw ROXAS / ROXAS AI output files to the files for a TRIA
submission.

``` r

library(rxs2tria)
```

## Step 1: Locate ROXAS files

Set the path to a folder containing the ROXAS or ROXAS AI output files
of your QWA dataset. Files may be organised in subdirectories.
[`get_roxas_files()`](https://tria-db.github.io/rxs2tria/reference/get_roxas_files.md)
checks that all required files are present for each image and returns a
data frame of their full file paths.

For **ROXAS**, the required files per image are:

- Cells output (`{IMAGEID}_Output_Cells.txt`)
- Rings output (`{IMAGEID}_Output_Rings.txt`)
- Settings file (`{IMAGEID}_ROXAS_Settings.txt`)
- Image file (`{IMAGEID}.jpg`; also `.jpeg`, `.png`, `.bmp`, `.tiff`)

For **ROXAS AI**, the required files per image are:

- Cells table (`{IMAGEID}.cells_table.csv` or `.txt`)
- Rings table (`{IMAGEID}.rings_table.csv` or `.txt`)
- Metadata file (`{IMAGEID}.metadata.json`)
- Image file (`{IMAGEID}.scan.jpg`; also `.jpeg`, `.png`, `.bmp`,
  `.tiff`)

``` r

roxas_version <- "roxas" # or "roxas_ai"
path_in <- "path/to/ROXAS_data"
files <- get_roxas_files(path_in, roxas_version)
```

## Step 2: Extract the data structure

QWA data are organised hierarchically: each analysed *image* was taken
of a microsection/*slide*, each slide was cut from a *woodpiece* (e.g. a
core or a wedge), and each woodpiece was sampled from a *tree* of a
certain *species* at a specific *site*. Typically, some or all of this
information is encoded in the image file names. [Fonti et
al. (2025)](https://doi.org/10.3389/fpls.2025.1505389) recommend the
naming convention:

`{site}_{species}_{tree/woodpiece}_{slide}_{image}`

e.g. `S22_LADE_L08b_1_2.jpg` is the second image of the first slide from
woodpiece *b* of the *Larix decidua* tree *L08* at site *S22*.

[`extract_data_structure()`](https://tria-db.github.io/rxs2tria/reference/get_structure_from_filenames.md)
extracts this hierarchy using a regular expression with [named
groups](https://stringr.tidyverse.org/articles/regular-expressions.html).
Each named group (`site`, `species`, `tree`, `woodpiece`, `slide`,
`image`) that appears in the pattern is extracted and used to construct
the full hierarchical labels. Not all groups need to be in the pattern:
If, for example, all images belong to the same site and/or species, the
`site_label` and/or `species_code` arguments can be supplied instead of
including `site`/`species` groups in the pattern. Or if each tree was
cored exactly once, there may not be a specific woodpiece identifier,
and it can be left out of the pattern.

Adapt the pattern to match your naming convention using named regex
groups. Supported group names: site, species, tree, woodpiece, slide,
image. If not all levels are used, always keep the hightest possible
hierarchical level in the pattern. Example below assumes the common
convention `{site}_{species}_{tree}_{slide}_{image}` with alphanumeric
components and one woodpiece per tree (no separate woodpiece
identifier). If your naming includes a woodpiece identifier, you can add
it (e.g. by including “(?\[\[:alnum:\]\]+)” between the tree and slide
groups). See the documentation of
[`extract_data_structure()`](https://tria-db.github.io/rxs2tria/reference/get_structure_from_filenames.md)
for more information.

``` r

pattern <- "(?<site>[[:alnum:]]+)_(?<species>[[:alnum:]]+)_(?<tree>[[:alnum:]]+)_(?<slide>[[:alnum:]]+)_(?<image>[[:alnum:]]+)"
df_structure <- extract_data_structure(files, pattern)

# or:
# pattern <- "(?<tree>[[:alnum:]]+)_(?<slide>[[:alnum:]]+)_(?<image>[[:alnum:]]+)"
# df_structure <- extract_data_structure(
#   files, pattern, site_label = "S22", species_code = "LADE")
```

**Always inspect the result** with `View(df_structure)` before
proceeding to confirm that all labels were extracted correctly and the
hierarchy is consistent.

## Step 3: Collect metadata

### From the ROXAS or ROXAS AI files

[`collect_settings_data()`](https://tria-db.github.io/rxs2tria/reference/collect_settings_data.md)
reads the per-image ROXAS settings (or ROXAS AI metadata) and the image
files: their EXIF data for classic ROXAS, their actual file size for
ROXAS AI. The result is combined with the data structure from Step 2
into a `QWAimages` object using
[`build_QWAimages()`](https://tria-db.github.io/rxs2tria/reference/build_QWAimages.md).

Passing the data structure directly, the ROXAS version is auto-detected
from the settings file names, and the image files are read from the
`fname_image` column.

``` r

df_settings <- collect_settings_data(df_structure)
```

Alternatively, the settings and image file paths can be supplied
individually, and the version can be set explicitly:

``` r

df_settings <- collect_settings_data(files_settings = df_structure$fname_settings,
                                     files_images = df_structure$fname_image,
                                     roxas_version = "roxas")
```

For classic ROXAS, `meas_created_at` is read as a raw character string,
as its format depends on the locale. Convert it explicitly to `POSIXct`
with the format(s) of your locale, and address any conversion warnings
before overwriting the column in `df_settings`. As all timestamps in
rxs2tria, it is kept as local clock time (stored as UTC, the default of
[`lubridate::parse_date_time()`](https://lubridate.tidyverse.org/reference/parse_date_time.html)).

``` r

# for ROXAS only (ROXAS AI has standardised timestamps, so already converted)
settings_date_orders <- c("%d.%m.%Y %H:%M:%S", "%d/%m/%Y %H:%M") # adjust to your locale
if (roxas_version == "roxas") {
  meas_created_at_converted <- lubridate::parse_date_time(
    df_settings$meas_created_at,
    orders = settings_date_orders
  )
  df_settings$meas_created_at <- meas_created_at_converted
}
```

Combine the extracted data into one object:

``` r

rxs_images <- build_QWAimages(df_structure, df_settings)
rm(df_structure, df_settings)

rxs_images  # prints a summary of the image-level metadata
```

`rxs_images` is a `QWAimages` object: a tibble subclass holding the
per-image metadata (file paths, image EXIF data, and ROXAS settings),
with the `roxas_version` stored as an attribute. It can be saved to a
compressed CSV for later use:

``` r

write_QWAimages(rxs_images, "path/to/output_data/example_dataset_QWAimages.csv.gz")
# rxs_images <- read_QWAimages("path/to/output_data/example_dataset_QWAimages.csv.gz")
```

### Additional metadata for TRIA submission (Step 3b)

To provide the site-, tree-, woodpiece-, slide-, and dataset-level
metadata required for a TRIA submission, use the interactive metadata
Shiny app. It takes a `QWAimages` object as its starting point and
guides you through filling in the required fields. The output is a full
`QWAmetadata` object, saved as a `.json` file in the app and returned
when quitting the app. Partially completed submissions can be reloaded
and continued at any time.

``` r

QWA_meta <- launch_metadata_app(meta = rxs_images, dir = path_out)

# Alternatively, read the saved file back:
# QWA_meta <- read_QWAmetadata("path/to/output_data/example_dataset_QWAmetadata.json")
```

See
[`vignette("metadata-app")`](https://tria-db.github.io/rxs2tria/articles/metadata-app.md)
for a full walkthrough of the app.

------------------------------------------------------------------------

## Step 4: Read and clean the measurement data

[`collect_raw_data()`](https://tria-db.github.io/rxs2tria/reference/collect_raw_data.md)
reads the cell and ring measurement tables from all ROXAS output files,
combines them, and performs initial cleaning: negative values and error
codes are replaced with `NA`, the dating is checked for gaps or future
years, and a warning is issued if CWT estimates appear to be missing
(relevant for conifer data).

[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md)
then adds derived cell and ring measures (e.g. total cell area, relative
wall thickness, cell diameters, earlywood/latewood classification and
widths) and computes ring quality flags:

- `incomplete_ring`: ring at the inner or outer image border where the
  true ring boundary is not visible; MRW is unreliable or unavailable.
- `missing_ring`: no cells detected; ring was added manually during
  crossdating (typically a wedging ring).
- `duplicate_ring`: the same year appears in more than one image due to
  overlapping slides from the same woodpiece.
- `exclude_dupl`: `TRUE` for the duplicate ring(s) not selected as the
  preferred source (ranked by cell count, penalising incomplete and
  missing rings).
- `exclude_issues`: rings to exclude from analyses, initialised from
  `incomplete_ring`. Missing rings are not excluded, as their zero width
  is a valid measurement; set `exclude_issues` afterwards to use a
  different rule.

``` r

QWA_data <- collect_raw_data(rxs_images)
# or if you already loaded the full metadata from json after completing Step 3:
# QWA_data <- collect_raw_data(QWA_meta$images)

QWA_data <- complete_QWAdata(QWA_data, rxs_images)
# to also exclude missing rings:
# QWA_data$rings$exclude_issues <- QWA_data$rings$incomplete_ring | QWA_data$rings$missing_ring

QWA_data  # prints an overview including ring flag counts
```

------------------------------------------------------------------------

## Step 5: Save the QWA data

[`write_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/write_QWAdata.md)
saves the `QWAdata` object to two (optionally compressed) CSV files
following the naming convention `{dataset_name}_QWAcells.csv(.gz)` and
`{dataset_name}_QWArings.csv(.gz)`. Explicit file names can also be
provided (see
[`?write_QWAdata`](https://tria-db.github.io/rxs2tria/reference/write_QWAdata.md)).

``` r

path_out <- "path/to/output_data"
dataset_name <- "example_dataset"
write_QWAdata(QWA_data, dir = path_out, dataset_name = dataset_name)

# QWA_data <- read_QWAdata(dir = path_out, dataset_name = dataset_name)
```

At this stage you have the minimal components required for a TRIA
submission: the `QWAmetadata` `.json` file (from Step 3b) and the two
`QWAdata` `.csv` files. The following steps are optional but recommended
for a more complete submission.

------------------------------------------------------------------------

## Step 6: Assess the measurements data quality (optional)

### Compute radial profiles (Step 6a)

Cell measurements can be aggregated across the ring width into position
bins, producing a `QWAprofile` object. Two binning schemes are
available:

- **Sector profiles**: divide each ring into *n* bins of equal
  *relative* width (0–100% of ring width). Comparable across rings of
  different absolute widths.
- **Band profiles**: sliding window of fixed *absolute* width and step
  size (in µm). Meaningful when absolute radial position matters (e.g.
  density gradients in µm from the cambium).

Both support computing means and optional quantiles per bin. With
`apply_exclusions = TRUE`, the cells of excluded rings (`exclude_dupl`,
`exclude_issues`) are removed before aggregating; `tissue = "affected"`
removes only the earlywood or latewood cells of rings whose
`affected_tissue` is `"ew"` or `"lw"`. Use these after flagging rings in
Step 6b.

``` r

prf_sector <- calculate_sector_profiles(QWA_data,
                                        n_sectors = 5,
                                        sel_cell_params = c("la", "cwttan"),
                                        quant_probs = c(0.1, 0.5, 0.9))

# prf_band <- calculate_band_profiles(QWA_data,
#                                     bandwidth = 50, stepsize = 25,
#                                     sel_cell_params = c("la", "cwttan"),
#                                     quant_probs = c(0.1, 0.5, 0.9))

# After flagging rings (Step 6b), recalculate with exclusions applied:
# prf_sector <- calculate_sector_profiles(QWA_data, n_sectors = 5,
#                                         sel_cell_params = c("la", "cwttan"),
#                                         apply_exclusions = TRUE, tissue = "affected")

# Save and reload:
# write_QWAprofile(prf_sector, "path/to/output_data/example_dataset_QWAprofile_sector5.csv.gz")
# prf_sector <- read_QWAprofile("path/to/output_data/example_dataset_QWAprofile_sector5.csv.gz")
```

------------------------------------------------------------------------

### Visualise measurement series and flag rings (Step 6b)

The flags Shiny app provides an interactive overview of the ring
measurements and allows you to annotate individual rings with data
quality flags (e.g. compression wood, cracks) and discrete feature flags
(e.g. blue rings, frost rings).

The app takes as input, passed to
[`launch_flags_app()`](https://tria-db.github.io/rxs2tria/reference/launch_flags_app.md)
or loaded from a folder of saved files in the app:

- A `QWAdata` object (required). The app shows its rings; the cells, if
  present, are only kept to save them.
- A sector `QWAprofile` (optional) — plotted alongside the ring time
  series to aid visual inspection.
- The image metadata (optional), a `QWAimages` or `QWAmetadata` object —
  used to filter by site and species, to open image files directly from
  the app, and to review image-level comments.

The edits are the flag columns, `comment` and `affected_tissue` in the
rings, and, if image comments were reviewed, `comment_handled` in the
image metadata. The app saves them to file (by default in the folder
`dir`), and returns the data with the edits when it is closed:

``` r

flags_out <- launch_flags_app(data = QWA_data, meta = rxs_images,
                              profile = prf_sector, dir = path_out)

QWA_data$rings <- flags_out$data$rings
# rxs_images <- flags_out$meta # if image comments were reviewed
# If the cells were not saved with the rings in the app:
# write_QWAdata(QWA_data, dir = path_out, dataset_name = dataset_name, overwrite = TRUE)
```

To review the image comments entered in the metadata app, pass
`QWA_meta` as `meta`: the app saves `comment_handled` into the
`QWAmetadata` `.json` and returns the updated object (see
[`vignette("flags-app")`](https://tria-db.github.io/rxs2tria/articles/flags-app.md)).

[`extract_ring_measures()`](https://tria-db.github.io/rxs2tria/reference/extract_ring_measures.md)
returns the ring measurements without the excluded rings, as input for
further analyses:

``` r

df_meas <- extract_ring_measures(QWA_data$rings)
```

See
[`vignette("flags-app")`](https://tria-db.github.io/rxs2tria/articles/flags-app.md)
for a full walkthrough of the app.

------------------------------------------------------------------------

### Update and combine data (Step 6c)

If the steps above reveal issues in the raw data, you can re-analyse
images, add or remove images, or combine datasets prepared separately
(e.g. one site at a time) without repeating the completed steps. See
[`vignette("update-combine")`](https://tria-db.github.io/rxs2tria/articles/update-combine.md).

------------------------------------------------------------------------

## Step 7: Compile supplementary files (optional)

A TRIA submission must include at minimum the `QWAmetadata` `.json` and
the `QWAdata` `.csv(.gz)` files. If you want to provide additional
(supplementary) files (original images, annotated images, raw ROXAS /
ROXAS AI output, reference series `.rwl` files, etc.) these should be
submitted in a single zip alongside a standalone supplementary CSV
listing all the files in the zip.

Not all files may be eligible as supporting material for a TRIA dataset,
and it is important to track which file pertains to which image or
slide, etc. For this purpose,
[`compile_supplementary()`](https://tria-db.github.io/rxs2tria/reference/compile_supplementary.md)
scans a directory (including nested subfolders) and returns a table with
one row per file it finds. For each file it infers the `resource_type`
from the file name and sets the hierarchy level it belongs to
(`linked_level`). Files are also matched to their `linked_label`
(e.g. the `image_label`) using a `QWAimages` object, where possible.

``` r

suppl_res <- compile_supplementary("path/to/supplementary_files", rxs_images = rxs_images)
# or rxs_images = QWA_meta$images
```

Every file gets a `status` (`"ok"`, `"review"`, or `"ignore"`) and the
console reports whether the supplementary path is ready for submission,
or which files still need attention. Review the table, add a
`description` for files where the `resource_type` could not be inferred,
and complete any `linked_label` values that were not filled
automatically. Then write it to a CSV to submit alongside the
supplementary zip:

``` r

suppl_res
vroom::vroom_write(suppl_res, "path/to/output_data/example_dataset_supplementary_files.csv",
                   delim = ",", na = "")
```

See
[`vignette("supplementary")`](https://tria-db.github.io/rxs2tria/articles/supplementary.md)
for more details on this step, including how to
[`recompile_supplementary()`](https://tria-db.github.io/rxs2tria/reference/recompile_supplementary.md)
after making edits, and how to run a final
[`check_supplementary()`](https://tria-db.github.io/rxs2tria/reference/check_supplementary.md)
once you are done.

## Step 8: Check and submit your data

Before submitting, check the files as they will be submitted, i.e. after
the metadata app and any edits in the flags app. Each check warns about
issues the TRIA admins would ask you to fix and returns `TRUE`
(invisibly) if none were found; with `strict = TRUE`, it aborts on the
first issue instead.
[`check_QWAmetadata()`](https://tria-db.github.io/rxs2tria/reference/check_QWAmetadata.md)
and
[`check_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/check_QWAdata.md)
check each object on its own,
[`check_consistency()`](https://tria-db.github.io/rxs2tria/reference/check_consistency.md)
checks that they match each other, and
[`check_supplementary()`](https://tria-db.github.io/rxs2tria/reference/check_supplementary.md)
checks the supplementary manifest against the final zip. Radial profiles
are not submitted;
[`check_QWAprofile()`](https://tria-db.github.io/rxs2tria/reference/check_QWAprofile.md)
checks them before analysis.

``` r

QWA_meta <- read_QWAmetadata("path/to/output_data/example_dataset_QWAmetadata.json")
QWA_data <- read_QWAdata(dir = path_out, dataset_name = dataset_name)

check_QWAmetadata(QWA_meta) # includes the images, see ?check_QWAimages
check_QWAdata(QWA_data)
check_consistency(meta = QWA_meta, data = QWA_data)
# if submitting supplementary files (Step 7), against the final zip:
# check_supplementary(suppl_res, "path/to/supplementary_data.zip",
#                     rxs_images = QWA_meta$images)
```

Once all checks pass, and you are ready to share your prepared data
files with us, email <tria@wsl.ch>—either with a link to the files on a
file transfer service of your choice, or asking for an invite link to
WSL’s own one. See
[`vignette("submission")`](https://tria-db.github.io/rxs2tria/articles/submission.md)
for what to upload and what happens to your files once we receive them.
