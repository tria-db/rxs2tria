# The ring flags Shiny app

``` r

library(rxs2tria)
```

## Overview

Once cell and ring measurements have been compiled and cleaned (with
[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md),
see
[`vignette("workflow")`](https://tria-db.github.io/rxs2tria/articles/workflow.md)),
it may be helpful to visually inspect the resulting measurement series.
This allows you to check whether

- the automatically estimated ring flags (wedging/missing rings,
  radially incomplete rings, overlapping/duplicate rings) are correct;
- there are any gaps in the coverage, e.g. due to images that were
  forgotten in the analysis process;
- there are other implausible values or outliers due to quality issues
  (e.g. decay, cracks, out-of-focus images) or discrete anatomical
  features (e.g. blue or frost rings, compression wood).

The ring flags app is an interactive quality-check tool: it plots the
ring (or aggregated cell-level) measurement series for every woodpiece
in your dataset, lets you click through individual years, and records
data-quality and discrete-feature flags per ring in a table alongside
the plot.

Note that this step is optional but we highly recommend using the app to
ensure and improve the quality of your submission.

------------------------------------------------------------------------

## Launching the app

``` r

flags_out <- launch_flags_app(data = QWA_data, meta = rxs_images,
                              profile = prf_sector, dir = path_out)
```

This requires a number of Suggested packages (`bslib`, `collapse`,
`htmlwidgets`, `plotly`, `reactable`, `rhandsontable`, `shiny`,
`shinyFiles`, `shinyjs`, `shinyvalidate`), which `rxs2tria` will prompt
you to install if missing.

### Providing input data

The app takes up to three inputs:

- **QWA data** (required): a `QWAdata` object, i.e. `QWA_data` from Step
  4 in the workflow. The app shows its rings; the cells, if present, are
  only kept to save them.
- **Sector profile** (optional): a sector `QWAprofile` object (Step 6a
  of the workflow / see below) to allow also aggregated cell
  measurements as plotted QWA parameters in the time series.
- **Images metadata** (optional): a `QWAimages` object, or a
  `QWAmetadata` object after the metadata app (Step 3b). This enables
  filtering by site/species, opening image files directly from the app
  (leveraging the values in the `fname_image` column), and the Comments
  tab described below. Opening images requires local file paths in
  `fname_image`, i.e. a `QWAimages` object or submission `QWAmetadata`;
  TRIA dataset files have no file paths.

The input dialog opens when the app starts. Choose one of:

- **Load data passed from R session**: the objects given to
  [`launch_flags_app()`](https://tria-db.github.io/rxs2tria/reference/launch_flags_app.md)
  (`data`, `meta`, `profile`), shown with your call.
- **Load data from files**: choose a folder, e.g. `path_out` where you
  saved the data. The app lists the files named
  `{dataset_name}_QWArings.csv(.gz)`, `{dataset_name}_QWAmetadata.json`,
  `{dataset_name}_QWAimages.csv(.gz)` and
  `{dataset_name}_QWAprofile_*.csv(.gz)`, and preselects those of one
  dataset; files of other names are listed under “Other files in this
  folder”.
- **Load example data**: the example dataset of the package.

*(screenshot: input source modal)*

Only one window of the app can hold data: to work in the browser instead
of the viewer pane, open the app in a browser window and load the data
there. Loading new data overwrites what’s currently in the app, with a
confirmation prompt if you have unsaved edits. Data the app cannot work
with is refused with an error naming the issue, e.g. image metadata
missing some images of the rings, missing values in the automatic ring
flags, or duplicate-ring flags that don’t select exactly one of the
overlapping rings. Errors and warnings of the app are also printed to
the R console.

#### The QWAprofiles input

The optional **Profile data** input (a `QWAprofile` object) contains
cell measurements aggregated across the ring width into *n* position
bins of equal *relative* width (0–100% of ring width). To create such an
object, run the following
(cf. [`?calculate_sector_profiles`](https://tria-db.github.io/rxs2tria/reference/calculate_sector_profiles.md)),
before launching the flags app:

``` r

prf_sector <- calculate_sector_profiles(
  QWA_data, 
  n_sectors = 5,
  sel_cell_params = c("la", "cwttan"),
  quant_probs = c(0.1, 0.5, 0.9)) 
# To save to file:
# write_QWAprofile(prf_sector, "path/to/output_data/example_dataset_QWAprofile_sector5.csv.gz") 
```

------------------------------------------------------------------------

## The “Quality check series” tab

### Filtering and plot settings

The sidebar lets you subset the data (by species, site, and/or
woodpiece) and configure the main plot: which QWA parameter to show
(ring-level, or an aggregated cell-level parameter from the profile
data, with a sector selector), an optional 32-year spline detrend, the
type of mean curve, and whether to show rings already marked for
exclusion.

*(screenshot: sidebar filters and plot settings)*

### The chronology plot

The main plot shows the measurement series for the selected woodpiece
highlighted against all others in the current filter, with optional
sample-depth and ring-coverage subplots underneath. Click any point to
select that ring – clicking a point on a *different* woodpiece’s trace
switches the selection to it. Once a ring is selected, use the arrow
keys (or the arrow buttons above the ring table) to navigate to the
previous/next ring (up/down arrows) or the previous/next image
(left/right arrows). The enter/esc keys toggle the table focus. When the
table is in focus, the left/right arrows navigate across the table
columns instead.

*(screenshot: chronology plot with a ring selected)*

### The ring flags table

Below the plot, a table shows every ring of the currently selected
image, with editable columns for:

- `exclude_issues` is the most important flag: it decides whether the
  ring should be excluded from analysis.
- Four groups of checkboxes, customisable via the table’s gear icon:
  **disqualifying issues** (radially incomplete ring, wedging/missing
  ring, crossdating, compression wood, orientation), **technical
  issues** (out of focus, cracks, paraffin,
  compressed/overlapping/broken cells, tangentially incomplete,
  irregular thickness, air bubbles), **other issues** (tyloses, decay,
  other), and **discrete features** (blue/frost/ light ring,
  intra-annual density fluctuations, traumatic resin ducts, trabeculae,
  blue/red cells, other).
- `affected_tissue` (`all`/`ew`/`lw`) to further specify which part of
  the ring is affected by the selected flags.
- A free-text `comment` field.

In addition, there is the read-only column `duplicate_ring`, which
indicates that the same year is also present in at least one other
image. The corresponding `exclude_dupl` column defines for each group of
overlapping years which one is the selected best. Specifically, for each
distinct `(woodpiece_label, year)`, exactly one `image_label` has
`exclude_dupl=FALSE`, all others are set to `TRUE`. The default selected
one is the ring with the highest cell count, preferring rings not
flagged as incomplete or missing, but you can change this here. Editing
`exclude_dupl` for one ring automatically applies the corresponding
change to the other overlapping image(s).

Click **Update excluded in plot** to refresh the plot markers after
editing exclusion flags.

*(screenshot: ring flags table for a selected image)*

If image metadata was loaded, you can also open the underlying image
file directly (preferring an annotated version if one exists) via the
image icon next to the selected image name.

------------------------------------------------------------------------

## The “Comments” tab

This tab only appears if the loaded image metadata included non-empty
`img_comment` values (e.g. notes added during ROXAS AI processing, or
manually in the metadata app’s Start tab table). It lists every
commented image with a “handled” checkbox and a button to jump straight
to that image/ring in the main tab, plus a badge showing how many
comments are still unhandled – a convenient checklist to make sure every
flagged image was actually looked at during the cleaning process.

*(screenshot: comments overview table)*

------------------------------------------------------------------------

## Saving your work

Click **Save ring flags** to write your edits to file. The first save
opens the save dialog (also via **Save as…**):

- **Folder**: by default the folder the data was loaded from, or `dir`
  of
  [`launch_flags_app()`](https://tria-db.github.io/rxs2tria/reference/launch_flags_app.md)
  (else the directory the app was launched in).
- **Dataset name**: the prefix of the file names,
  `{dataset_name}_QWArings.csv.gz` etc.
- One row per loaded component (rings, cells, images metadata, sector
  profile) with its file name. The rings are always saved. The other
  components are preselected if their file doesn’t exist in the folder
  yet, and the images metadata also if image comments were marked as
  handled, so saving in place only writes what changed, and saving to a
  new folder writes the complete set. A file loaded from the folder
  keeps its name and is replaced.

Later saves write the rings (and the images metadata, if “handled”
changed) to the same files. If the cells were loaded from files, they
are not in the app: the dialog shows whether the folder has the cells
file of the dataset, otherwise put the saved rings together with the
cells in R (see below). Empty values are written as empty fields. A dot
on the save button marks unsaved changes.

*(screenshot: save as modal)*

Click **Quit app** (or close the browser tab) to stop the app and return
the data loaded last, with the edits, to R: a list with `data` (a
`QWAdata` object with the edited rings, and the cells if passed to the
app), `meta` (the images metadata as loaded, with `comment_handled`) and
`profile`:

``` r

QWA_data$rings <- flags_out$data$rings
```

With unsaved changes, **Quit app** offers to save first. The saved files
keep your edits if the app or the R session stops otherwise.

------------------------------------------------------------------------

## Exporting an rwl file

Click **Export rwl** to write the currently plotted parameter (and
sector, for profile parameters) to a Tucson-format `.rwl` file, e.g. for
crossdating or chronology building in other software. The export
respects the current woodpiece filter and detrending setting, and
removes duplicate and excluded rings based on the latest edits in the
app (whether already updated in plot or not).

In the export dialog, you can adjust:

- **Scaling**: the Tucson format stores values as integers with 5 digits
  (written at `prec = 0.001`). The suggested scaling converts ring
  widths (`mrw`, `eww`, `lww`, in μm) to mm. For other parameters, or
  detrended series, it picks the power of ten that makes the best use of
  the available digits. Untick the checkbox to enter a custom power of
  ten; values that would exceed the Tucson range are rejected. The
  scaling factor is included in the default file name, so the original
  values can be recovered by dividing by it.
- **File path** for the `.rwl` file. Relative paths are resolved from
  the directory the app was launched in. If images metadata is loaded,
  series are named by short IDs derived from the data structure
  (e.g. `YAM_LASI_122_a` to `YAM122a`, see
  [`rename_for_tucson()`](https://tria-db.github.io/rxs2tria/reference/rename_for_tucson.md)).
  Otherwise, long labels are truncated by
  [`dplR::write.tucson()`](https://rdrr.io/pkg/dplR/man/write.tucson.html),
  which then saves a `_mapping.txt` file alongside the `.rwl`.

*(screenshot: export rwl modal)*

The same export can be scripted outside the app with
[`extract_rwl()`](https://tria-db.github.io/rxs2tria/reference/extract_rwl.md),
[`rename_for_tucson()`](https://tria-db.github.io/rxs2tria/reference/rename_for_tucson.md),
[`scale_for_tucson()`](https://tria-db.github.io/rxs2tria/reference/scale_for_tucson.md)
and
[`dplR::write.tucson()`](https://rdrr.io/pkg/dplR/man/write.tucson.html):

``` r

rwl <- extract_rwl(df_rings = QWA_data$rings, param = "mrw") |>
  rename_for_tucson(rxs_images, long.names = TRUE) |>
  scale_for_tucson(scaling = 0.001) # μm to mm
dplR::write.tucson(rwl, fname = "mrw.rwl", prec = 0.001, long.names = TRUE)
```

------------------------------------------------------------------------

## Output and how it fits into the workflow

The saved rings data is the `$rings` component of a `QWAdata` object,
with the manually reviewed flag columns added or updated. To finish Step
6b of
[`vignette("workflow")`](https://tria-db.github.io/rxs2tria/articles/workflow.md),
put the returned rings into your `QWAdata` object, or read the saved
files back:

``` r

QWA_data$rings <- flags_out$data$rings
# or: QWA_data <- read_QWAdata(dir = path_out, dataset_name = dataset_name)

# if the cells were not saved with the rings in the app:
write_QWAdata(QWA_data, dir = path_out, dataset_name = dataset_name, overwrite = TRUE)
```

Image comments (`img_comment`) are entered in the metadata app, so to
review them in the Comments tab, pass the `QWAmetadata` object from the
metadata app as `meta` (or load its `.json` from the folder). The app
saves `comment_handled` into the `QWAmetadata` `.json` and returns the
updated object:

``` r

QWA_meta <- flags_out$meta
```

If reviewing the data in the app reveals that one or more images need to
be re-analysed in ROXAS/ROXAS AI, use
[`update_QWAimages()`](https://tria-db.github.io/rxs2tria/reference/update_QWAimages.md)
and
[`update_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/update_QWAdata.md)
(see
[`vignette("update-combine")`](https://tria-db.github.io/rxs2tria/articles/update-combine.md))
to splice in the new results rather than reprocessing the whole dataset
– by default this resets any manual flags for the re-read images, since
they may no longer apply to the re-analysed data. Manual duplicate
selections are also replaced for all woodpiece-years overlapping a
re-read image.
