# The QWAdata class

``` r

library(rxs2tria)
```

## Overview

A `QWAdata` object is a named list with two components:

- **`$cells`** — cell-level measurements, one row per cell.
- **`$rings`** — ring-level measurements and quality flags, one row per
  annual ring per image.

At least one component must be present; the other may be `NULL`. The
object does not carry ROXAS settings or hierarchical metadata — those
stay in the accompanying `QWAimages` or `QWAmetadata` object, linked to
`QWAdata` via the `image_label` key.

------------------------------------------------------------------------

## Building a QWAdata object

In normal use, `QWAdata` is built incrementally in three steps:

``` r

# Step 1: read raw ROXAS output into a QWAdata object
QWA_data <- collect_raw_data(rxs_images)

# Step 2: add derived measures and ring quality flags
QWA_data <- complete_QWAdata(QWA_data, meta = rxs_images)

# Step 3: check
check_QWAdata(QWA_data)
```

[`collect_raw_data()`](https://tria-db.github.io/rxs2tria/reference/collect_raw_data.md)
reads the cells and rings tables from all ROXAS output files referenced
in a `QWAimages` object, cleans invalid values (negatives, error codes →
`NA`), and returns a minimal `QWAdata` with raw measurements only.

[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md)
then runs the full preprocessing pipeline (see [Completing a QWAdata
object](#completing-a-qwadata-object) below) and
[`check_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/check_QWAdata.md)
checks the result.

You can also construct a `QWAdata` object directly from existing data
frames, for example after importing from another source:

``` r

QWA_data <- QWAdata(cells = df_cells, rings = df_rings)
```

The constructor enforces minimal column requirements (`image_label`,
`year`, `xpix`, `ypix` in cells; `image_label`, `year` in rings),
coerces column types, fills any year gaps in the rings sequence, and
checks for dating problems (duplicate years, future years). It warns if
`cwttan` is all-`NA` for any image, which indicates missing cell wall
thickness estimates — expected for conifers, acceptable for angiosperms.

------------------------------------------------------------------------

## What the object contains

``` r

QWA_data          # same as print(QWA_data): compact overview
summary(QWA_data) # identical output
```

[`print()`](https://rdrr.io/r/base/print.html) reports which components
are present and their dimensions, the number of woodpieces, slides, and
images, the year range, and — once the flag columns have been added — a
count of incomplete, missing, and duplicate rings.

### `$cells`

One row per cell. Columns fall into three groups:

**Identifiers**: `image_label` (links to `QWAimages`), `year`, and pixel
coordinates `xpix` / `ypix`.

**Raw measurements**: cell dimensions and wall thickness directly from
ROXAS, e.g. lumen area (`la`), lumen diameters (`drad`, `dtan`) and cell
wall thicknesses (`cwtrad`, `cwttan`).

**Derived measures** (`colType` `derived`, added by
[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md)),
e.g. total cell area (`tca`) and cell diameters (`cdrad`, `cdtan`).

**Estimate** (added by
[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md)):
`ew_lw` (earlywood / latewood classification based on Mork’s index;
depends on method choices, so always kept).

All `$cells` columns

| Column | Name | Unit | Description | Group |
|:---|:---|:---|:---|:---|
| `image_label` | Image label |  | Identifying code for the image; join key to QWAimages | Identifier |
| `year` | Year |  | Ring affiliation (calendar year of cell formation) | Identifier |
| `xpix` | X coordinate (pixel) | pixel | Cell center x coordinate in the image | Identifier |
| `ypix` | Y coordinate (pixel) | pixel | Cell center y coordinate in the image | Identifier |
| `raddistr` | Radial distance | µm | Radial distance of cell center from inner ring boundary | Measurement |
| `rraddistr` | Relative radial distance | % | Relative radial position of cell center within annual ring (0 = at proximal boundary, 99.99 = at distal boundary) | Measurement |
| `nbrno` | Neighbour count |  | Number of cells in the group the target cell is part of | Measurement |
| `nbrid` | Neighbour group ID |  | ID of all cells belonging to the same group as target cell (remains blank if target cell is solitary) | Measurement |
| `la` | Lumen area | µm² | Cell lumen area | Measurement |
| `asp` | Aspect ratio |  | Aspect of cell: Ratio between major axis and minor axis of ellipse equivalent to object | Measurement |
| `majax` | Major axis deviation | degrees | Absolute angular deviation of major cell axis from line towards the X/Y origin | Measurement |
| `kh` | Hydraulic conductivity |  | Theoretical hydraulic conductivity \[m4*s-1*MPa-1\] as approximated by Poiseuille’s law and adjusted to elliptical tubes | Measurement |
| `cwtpi` | CWT pith side | µm | Cell wall thickness on the inner (pith) side | Measurement |
| `cwtba` | CWT bark side | µm | Cell wall thickness on the bark side | Measurement |
| `cwtle` | Left CWT | µm | Cell wall thickness on the left tangential side (ROXAS: viewed from pith, ROXAS AI: as viewed in image) | Measurement |
| `cwtri` | Right CWT | µm | Cell wall thickness on the right tangential side (ROXAS: viewed from pith, ROXAS AI: as viewed in image) | Measurement |
| `cwttan` | Tangential CWT | µm | Mean tangential cell wall thickness ((cwtle + cwtri) / 2) | Measurement |
| `cwtrad` | Radial CWT | µm | Mean radial cell wall thickness ((cwtpi + cwtba) / 2) | Measurement |
| `cwtall` | CWT mean | µm | Mean of all four cell wall thicknesses. | Measurement |
| `rtsr` | Radial thickness-to-span ratio |  | Radial thickness-to-span ratio, Mork’s index | Measurement |
| `ctsr` | Circular thickness-to-span ratio |  | Circular thickness-to-span ratio: ratio between 4x single cell wall thickness (CWTall) and tracheid diameter (assuming a circle area-equivalent to the lumen area) | Measurement |
| `dh` | Hydraulic diameter | µm | Hydraulic diameter of cell (i.e. correcting for effect of elliptical shape on flow) | Measurement |
| `drad` | Radial lumen diameter | µm | Radial cell lumen diameter (measured in bark-to-pith direction, but corrected for ring inclination) | Measurement |
| `dtan` | Tangential lumen diameter | µm | Tangential cell lumen diameter (measured tangentially to pith, but corrected for ring inclination) | Measurement |
| `tb2` | Cell wall reinforcement |  | Cell wall reinforcement index ((t/b)², t is the double cell wall thickness and b the length of the same cell wall; the smaller of the radial or tangential values is selected) | Measurement |
| `cwa` | Cell wall area | µm² | Cross-sectional area of the cell wall. | Measurement |
| `rwd` | Radial wall diameter | µm | Radial wall diameter. | Measurement |
| `tca` | Total cell area | µm² | Total cross-sectional cell area (la + cwa). | Derived |
| `rwd2` | CWT-to-lumen ratio (radial) |  | Ratio of radial CWT to radial lumen diameter (cwtrad / drad). | Derived |
| `dcwt` | Cell wall density fraction |  | Fraction of total cell area occupied by cell wall (cwa / tca). | Derived |
| `cwtall_adj` | Adjusted mean CWT | µm | cwttan for earlywood-like cells (rtsr \< 1), cwtall otherwise. | Derived |
| `cdrad` | Total radial cell diameter | µm | Total radial cell diameter including walls (drad + 2 \* cwttan). | Derived |
| `cdtan` | Total tangential cell diameter | µm | Total tangential cell diameter including walls (dtan + 2 \* cwtrad). | Derived |
| `cdratio` | Cell diameter ratio |  | Ratio of total radial to total tangential cell diameter (cdrad / cdtan). | Derived |
| `sector100` | Sector (1–100) |  | Radial position bin in a 100-sector division of the ring width | Derived |
| `ew_lw` | Earlywood / latewood |  | Earlywood or latewood classification based on Mork’s index | Estimate |

### `$rings`

One row per ring per image. Columns fall into four groups:

**Identifiers**: `woodpiece_label`, `slide_label`, `image_label`,
`year`.

**Measurements**: cell count (`cno`, recounted from `$cells`), mean ring
width (`mrw`), ring area (`ra`) and further ROXAS ring measures.
**Estimates** (added by
[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md)):
earlywood and latewood widths (`eww`, `lww`, based on Mork’s index).

**Quality flags** (added by
[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md)):
logical columns described in the next section.

**Quality-control inputs** (`colType` `qc_input`): further ring flags,
`affected_tissue` and `comment`, set in the flags app (see
[`vignette("flags-app")`](https://tria-db.github.io/rxs2tria/articles/flags-app.md)).
They are never added by
[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md).

All `$rings` columns

| Column | Name | Unit | Description | Group |
|:---|:---|:---|:---|:---|
| `woodpiece_label` | Woodpiece label |  | Identifying code for the woodpiece | Identifier |
| `slide_label` | Slide label |  | Identifying code for the slide | Identifier |
| `image_label` | Image label |  | Identifying code for the image; join key to QWAimages and cells | Identifier |
| `year` | Year |  | Calendar year of the annual ring | Identifier |
| `cno` | Cell count |  | Number of cells in the ring; ROXAS output, recounted from the cells data | Measurement |
| `mrw` | Mean ring width | µm | Mean radial width of the annual ring | Measurement |
| `ra` | Ring area | mm² | Total area of the annual ring in the image (in linear samples without extrapolation to sector limits (net area), in circular samples with extrapolation to sector limits, even if outside of image) | Measurement |
| `rvgi` | Ring vessel grouping index |  | Vessel grouping index per annual rings: Mean number of cells per group (solitary cells are also considered as a group) | Measurement |
| `rvsf` | Ring vessel solitary fraction | % | Vessel solitary fraction per annual rings: Fraction of solitary cells with respect to all cells | Measurement |
| `rgsgv` | Ring group size of grouped vessels |  | Mean group size of grouped / non-solitary cells per annual rings; | Measurement |
| `aoiar` | Area of interest area | mm² | Cumulative area of all AOI’s within each annual ring | Measurement |
| `dhw` | Hydraulically weighted mean diameter | µm | Ring-level hydraulically weighted mean diameter (sum(cell_dh^(5)/sum(cell_dh)4); (Kolb & Sperry, 1998)) | Measurement |
| `dhm` | Mean hydraulic diameter | µm | Mean hydraulic diameter per ring (sum(cell_dh^(4)/cno))0.25; (Tyree & Zimmermann, 2002)) | Measurement |
| `eww` | Earlywood width | µm | Estimated earlywood width based on Mork’s index threshold | Estimate |
| `lww` | Latewood width | µm | Estimated latewood width (mrw - eww) | Estimate |
| `duplicate_ring` | Duplicate ring flag |  | TRUE if the same year appears in more than one image due to overlapping slides. | Automatic flag |
| `exclude_dupl` | Exclude duplicate flag |  | TRUE for the duplicate ring(s) not selected as the preferred source (default values derived from cell count ranking) | Automatic flag |
| `exclude_issues` | Exclude issues flag |  | TRUE for rings that should be excluded from analyses due to data quality issues (e.g. incomplete rings) | Automatic flag |
| `affected_tissue` | Affected tissue |  | Can be used to indicate whether the data quality issue(s) affect the entire or only part of the ring | Flags app |
| `incomplete_ring` | Incomplete ring flag |  | TRUE if the ring is at the inner or outer image border and the true ring boundary is not fully visible; mrw is unreliable or unavailable | Automatic flag |
| `missing_ring` | Missing ring flag |  | TRUE if (almost) no cells were detected or ring was added manually during cross-dating (e.g. a wedging ring) | Automatic flag |
| `x_dating` | Crossdating issue |  | Data quality flag: crossdating problem detected for this ring. | Flags app |
| `compression_wood` | Compression wood |  | Data quality flag: compression wood present. | Flags app |
| `orientation` | Orientation issue |  | Data quality flag: section orientation problem affecting measurements. | Flags app |
| `cracks` | Cracks |  | Technical quality flag: cracks visible in the section. | Flags app |
| `out_of_focus` | Out of focus |  | Technical quality flag: image is out of focus. | Flags app |
| `paraffin` | Paraffin |  | Technical quality flag: paraffin residue visible. | Flags app |
| `compressed_cells` | Compressed cells |  | Technical quality flag: cells are mechanically compressed. | Flags app |
| `overlapping_cells` | Overlapping cells |  | Technical quality flag: cells overlap in the image. | Flags app |
| `broken_cells` | Broken cells |  | Technical quality flag: broken or damaged cells present. | Flags app |
| `tang_incomplete` | Tangentially incomplete |  | Technical quality flag: ring is cut off at the tangential image border. | Flags app |
| `irreg_thickness` | Irregular/unequal thickness |  | Technical quality flag: irregular/unequal thickness. | Flags app |
| `air_bubbles` | Air bubble(s) |  | Technical quality flag: air bubble(s). | Flags app |
| `tyloses` | Tyloses |  | Other issue flag: tyloses present in vessels. | Flags app |
| `decay` | Decay |  | Other issue flag: wood decay visible. | Flags app |
| `other_disqual` | Other issue |  | Other issue flag: other data quality issue. | Flags app |
| `blue_ring` | Blue ring |  | Discrete feature flag: blue ring (freeze damage during cell expansion). | Flags app |
| `frost_ring` | Frost ring |  | Discrete feature flag: frost ring (freeze damage during cell wall formation). | Flags app |
| `light_ring` | Light ring |  | Discrete feature flag: light ring (absence of latewood). | Flags app |
| `iadf` | Intra-annual density fluctuation |  | Discrete feature flag: intra-annual density fluctuation. | Flags app |
| `traum_resin_ducts` | Traumatic resin ducts |  | Discrete feature flag: presence of traumatic resin ducts. | Flags app |
| `trabeculae` | Trabeculae |  | Discrete feature flag: presence of trabeculae. | Flags app |
| `blue_cells` | Blue cells |  | Discrete feature flag: blue cells. | Flags app |
| `red_cells` | Red cells |  | Discrete feature flag: red cells. | Flags app |
| `other_discrete` | Other discrete feature |  | Discrete feature flag: other discrete features. | Flags app |
| `comment` | Comment |  | Additional comments (not imported to TRIA DB) | Flags app |

------------------------------------------------------------------------

## Completing a QWAdata object

``` r

QWA_data <- complete_QWAdata(QWA_data, meta = rxs_images)
```

[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md)
runs three operations in sequence and returns a new `QWAdata` object:

1.  **Year sequence completion** — extends `$rings` to cover every year
    in the cells data (filling gaps with `cno = 0` and `FALSE` for flag
    columns), and aborts on dating problems, including ring years after
    `outmost_year` from `meta` (+1 for an incomplete outermost ring).

2.  **Derived measures and estimates** — computes the derived and
    estimate columns listed above that are not yet present.
    Already-present columns are skipped, so re-running is safe.

3.  **Ring quality flags** — adds five logical columns to `$rings`:

    | Flag | Description |
    |----|----|
    | `incomplete_ring` | Ring at the inner or outer image border; MRW unreliable or unavailable |
    | `missing_ring` | No cells detected; ring added manually during crossdating (e.g. wedging ring) |
    | `duplicate_ring` | Year appears in more than one image due to overlapping slides |
    | `exclude_dupl` | `TRUE` for the duplicate ring(s) not selected as the preferred source |
    | `exclude_issues` | Rings to exclude from analyses; initialised from `incomplete_ring` |

    Missing rings are not excluded by default, as their zero width is a
    valid measurement. To use a different rule, set `exclude_issues`
    afterwards, e.g.
    `QWA_data$rings$exclude_issues <- QWA_data$rings$incomplete_ring | QWA_data$rings$missing_ring`.
    `NA` in `exclude_dupl` and `exclude_issues` counts as `FALSE`.
    [`extract_ring_measures()`](https://tria-db.github.io/rxs2tria/reference/extract_ring_measures.md)
    returns the identifier and measurement columns without the excluded
    rings, as input for further analyses.

If you need finer control, e.g. to add derived measures without adding
flags, call
[`complete_measures()`](https://tria-db.github.io/rxs2tria/reference/complete_measures.md)
and
[`complete_flags()`](https://tria-db.github.io/rxs2tria/reference/complete_flags.md)
separately. Both add only missing columns; to recompute a column, remove
it first.

------------------------------------------------------------------------

## Checking a QWAdata object

``` r

check_QWAdata(QWA_data)
```

[`check_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/check_QWAdata.md)
returns `TRUE` invisibly if no issue was found, `FALSE` otherwise. With
`strict = TRUE`, it aborts on the first issue instead of warning.

- **Errors**: invalid object, i.e. missing, mistyped or `NA`
  identifiers, or duplicate (image, year) in `$rings`.
- **Warnings**: values violating the schema (types, ranges, allowed
  values); duplicate cell keys (image, year, `xpix`, `ypix`); gaps and
  future years; images only in `$cells` or only in `$rings`, years with
  cells but without a rings row, and `cno` not matching the number of
  cells (re-run
  [`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md)).
- **Information**: missing optional columns, extra columns, and images
  where `cwttan` is entirely `NA`.

To check the data against the images (e.g. ring years after
`outmost_year`), use
`check_consistency(meta = rxs_images, data = QWA_data)`.

------------------------------------------------------------------------

## Persisting to disk

`QWAdata` is written as two separate CSV files — one for cells, one for
rings. Provide either a directory (files are named automatically) or
explicit paths:

``` r

# Using a directory — files named {dataset_name}_QWAcells.csv.gz and
# {dataset_name}_QWArings.csv.gz
write_QWAdata(QWA_data, dir = "output/", dataset_name = "my_dataset")

# Or with explicit paths:
write_QWAdata(QWA_data,
              file_cells = "output/my_dataset_QWAcells.csv.gz",
              file_rings = "output/my_dataset_QWArings.csv.gz")

# Write only rings (e.g. after editing flags):
write_QWAdata(QWA_data, file_rings = "output/my_dataset_QWArings.csv.gz",
              overwrite = TRUE)

# Read back:
QWA_data <- read_QWAdata(dir = "output/", dataset_name = "my_dataset")

# Read only rings (avoids loading a large cells file):
QWA_data_rings <- read_QWAdata(file_rings = "output/my_dataset_QWArings.csv.gz")
```

Compression defaults to `TRUE` for
[`write_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/write_QWAdata.md)
(unlike
[`write_QWAimages()`](https://tria-db.github.io/rxs2tria/reference/write_QWAimages.md),
where it defaults to `FALSE`).
[`read_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/read_QWAdata.md)
accepts both `.csv` and `.csv.gz`.

Empty values are written as empty fields. With `drop_empty = TRUE`
(default), optional `qc_input` columns that are empty in all rows (`NA`,
or `NA`/`FALSE` for flags) are not written;
[`read_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/read_QWAdata.md)
does not re-create them. With `keep_derived = FALSE`, derived columns
are not written; recompute them with
[`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md).
Estimates (`ew_lw`, `eww`, `lww`) are always written.
