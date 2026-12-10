# The metadata Shiny app

``` r

library(rxs2tria)
```

## Overview

A TRIA submission needs metadata at every level of the sampling
hierarchy – site, tree, woodpiece, slide – plus dataset-level
information such as authors, funding, licensing, and related
publications (see
[`vignette("QWAmetadata")`](https://tria-db.github.io/rxs2tria/articles/QWAmetadata.md)
for the full list of components). Filling all of this in by hand, as
data frames or JSON, is tedious and error-prone.

The metadata Shiny app is a guided, form-based alternative: it takes the
`QWAimages` object you already built (Step 3 of
[`vignette("workflow")`](https://tria-db.github.io/rxs2tria/articles/workflow.md))
as its starting point and walks you through the remaining components tab
by tab. Along the way it offers lookup tools for organisations
([ROR](https://ror.org/)), authors ([ORCID](https://orcid.org/)) and
related publications/datasets ([DOIs](https://www.doi.org/)), and
validates your entries as you go. The output is a `QWAmetadata` object,
saved as a `.json` file – one of the three files required for every TRIA
submission.

The app reads and writes only what you explicitly load or save; the
search tools send your search terms to the respective online services
(ROR, ORCID, doi.org). Any partially completed submission can be saved
and reopened later.

------------------------------------------------------------------------

## Launching the app

``` r

QWA_meta <- launch_metadata_app(meta = rxs_images, dir = path_out)
```

This opens the app in your system’s default web browser (or the
RStudio/Positron viewer pane). Both arguments are optional: `meta` is a
`QWAimages` or `QWAmetadata` object to offer as input, `dir` the folder
to save it to. It requires a number of Suggested packages (`bslib`,
`data.tree`, `DT`, `htmlwidgets`, `httr2`, `leaflet`, `rhandsontable`,
`sf`, `shiny`, `shinyFiles`, `shinyjs`, `shinyTree`, `shinyvalidate`)
which are only needed for this app – `rxs2tria` will prompt you to
install any that are missing.

*(screenshot: app opened on the Start tab)*

------------------------------------------------------------------------

## Walking through the tabs

The app has four tabs, meant to be completed in order (a
“Next”/“Previous” button pair in each sidebar moves between them),
though you can jump back to fix earlier entries at any time.

### 1. Start

On start, the app asks for the input data (later via the **Load input
data** button in the sidebar), from one of three sources:

- **Load data passed from R session**: the object given to
  [`launch_metadata_app()`](https://tria-db.github.io/rxs2tria/reference/launch_metadata_app.md)
  (`meta`, e.g. `rxs_images` from Step 3 of
  [`vignette("workflow")`](https://tria-db.github.io/rxs2tria/articles/workflow.md)),
  shown with your call.
- **Load data from file**: choose a `QWAimages` `.csv(.gz)` file, or a
  `QWAmetadata` `.json(.gz)` file – use the latter to resume a partially
  completed submission (submission files only; TRIA dataset files are
  not supported yet).
- **Load example data**: loads the small example dataset bundled with
  the package, useful for trying out the app without your own data.

*(screenshot: input source modal)*

Only one window of the app can hold data: to work in the browser instead
of the viewer pane, open the app in a browser window and load the data
there. Loading new data overwrites what’s currently in the app, with a
confirmation prompt if you have unsaved edits.

Once loaded, the main panel shows:

- **Data structure**: an interactive tree (site \> tree \> woodpiece \>
  slide \> image) visualising the hierarchy inferred from your image
  file names, with the labels `rxs2tria` generated for each level.
- **Metadata extracted from files**: a table of everything extracted
  from the ROXAS/ROXAS AI settings and image files. Most columns are
  read-only; `only_ew` and `img_comment` can be edited directly in the
  table (which supports Excel-like copy/paste and autofill; double-click
  the fill handle to fill down to the end of the table).

*(screenshot: data structure tree and metadata table)*

**Check this tab carefully** – it is the foundation for everything that
follows. If the structure or labels look wrong, revisit Step 2
([`extract_data_structure()`](https://tria-db.github.io/rxs2tria/reference/get_structure_from_filenames.md))
in
[`vignette("workflow")`](https://tria-db.github.io/rxs2tria/articles/workflow.md)
and start over.

### 2. General

Dataset- and author-level information, in three parts:

- **Dataset information**: name, title, description, access rights
  (public or restricted, with an embargo date), licence (CC licences
  preferred; may be left empty for restricted datasets; “other” for a
  licence to be agreed with TRIA), and acknowledgements.
- **Authors & Funding**: two editable tables for authors and their
  affiliations as well as funding sources. Two search tools for ROR and
  ORCID data can help you find the relevant information.
- **Related works**: a table of related publications or datasets, with a
  lookup by DOI (citation resolved via doi.org) or TRIA dataset ID.

*(screenshot: author table with ORCID search results)*

A **validation check summary** in the sidebar lists any issues with the
entries so far (e.g. missing required fields).

### 3. Samples

Site-, tree-, woodpiece- and slide-level metadata, in one table per
level. Rows are pre-filled with the IDs and labels inferred from the
`QWAimages` or (if available) taken directly from the `QWAmetadata`
provided as input in the Start tab. The site table also drives an
interactive map: any site with valid coordinates gets a marker, which is
a quick way to spot mistyped coordinates. As in the General tab, a
**validation check summary** in the sidebar lists any issues.

*(screenshot: site map with markers)*

### 4. Summary

A combined validation check summary across all tabs – resolve (or
consciously accept) any remaining issues here.

Click **Save** in the sidebar to write the `QWAmetadata` object with
[`write_QWAmetadata()`](https://tria-db.github.io/rxs2tria/reference/write_QWAmetadata.md).
The first save opens a file dialog (also via **Save as…**) in the folder
the data was loaded from, or `dir` of
[`launch_metadata_app()`](https://tria-db.github.io/rxs2tria/reference/launch_metadata_app.md)
(else the directory the app was launched in), with the name of the
loaded `.json` file or `{ds_name}_QWAmetadata.json`; an existing file is
marked “Overwrite”. Later saves write to the same file. Optional fields
left empty in all rows are not written. A dot on the save button marks
unsaved changes.

*(screenshot: summary tab with validation table)*

Click **Quit app** (or close the browser tab) to stop the app and return
the metadata loaded last, with the edits, to R as a `QWAmetadata`
object. With unsaved changes, **Quit app** offers to save first. The
saved file keeps your edits if the app or the R session stops otherwise.

------------------------------------------------------------------------

## Output and how it fits into the workflow

The app returns a `QWAmetadata` object, and the saved `.json` file holds
the same – see
[`vignette("QWAmetadata")`](https://tria-db.github.io/rxs2tria/articles/QWAmetadata.md)
for its structure and for how to inspect, check, or edit it further in
R. If you did not assign the result of
[`launch_metadata_app()`](https://tria-db.github.io/rxs2tria/reference/launch_metadata_app.md),
run `QWA_meta <- .Last.value` straight after quitting, or read the saved
file back with:

``` r

QWA_meta <- read_QWAmetadata("path/to/example_dataset_QWAmetadata.json")
```

Within the overall data preparation workflow
([`vignette("workflow")`](https://tria-db.github.io/rxs2tria/articles/workflow.md)),
this app covers Step 3b, run after building the `QWAimages` object in
Step 3 and before (or alongside) processing the measurement data in
Steps 4-5. The resulting `.json` file is, together with the two
`QWAdata` `.csv` files, one of the three files required for every TRIA
submission
([`vignette("submission")`](https://tria-db.github.io/rxs2tria/articles/submission.md)).
From here on, use `QWA_meta$images` rather than the original `QWAimages`
object, as it contains the values entered in the app (e.g. `only_ew`,
`img_comment`). To review the image comments in the flags app, load this
`.json` as its images input (see
[`vignette("flags-app")`](https://tria-db.github.io/rxs2tria/articles/flags-app.md)).

Because partially completed submissions can be saved and reopened at any
time, you do not need to finish in one sitting – save what you have, and
load the `.json` back later to continue
(`launch_metadata_app(meta = QWA_meta)` or from file).
