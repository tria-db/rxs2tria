# Changelog

## rxs2tria 0.1.5

- [`write_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/write_QWAdata.md)
  writes only the components given by `file_cells` / `file_rings`, or
  with `dir` the components present in `x`. `read_QWAdata(dir =)` reads
  only files named `[{dataset_name}_]QWAcells/QWArings.csv(.gz)`; the
  `write_*()` functions inform when a file name does not follow this
  pattern.
- More checks in the `check_*()` functions: duplicate and invalid
  ORCIDs, licence “other” details, additional components, negative
  values in `QWAdata`, inconsistent duplicate-ring flags.
- [`get_roxas_files()`](https://tria-db.github.io/rxs2tria/reference/get_roxas_files.md)
  and
  [`compile_supplementary()`](https://tria-db.github.io/rxs2tria/reference/compile_supplementary.md)
  handle all image formats supported by ROXAS (AI) for the original
  images.
- Fewer, grouped messages.
  [`check_QWAimages()`](https://tria-db.github.io/rxs2tria/reference/check_QWAimages.md)
  warns on images without settings or image file data and on missing or
  invalid `spatial_resolution` / `outmost_year`.
- `launch_flags_app(data, meta, profile, dir)` and
  `launch_metadata_app(meta, dir)` take the objects to edit, load from
  and save to files via ShinyFiles dialogs, and return the edited
  objects on quit.
- Both apps: unsaved-changes indicator and leave-page guard, “Save” /
  “Save as…” and “Quit app”.
- Flags app: new layout (resizable plot, column selection with flagged
  counts); multi-select species and site filters; preferred image type,
  and the annotated image opens when the original is missing; invalid or
  incomplete input is refused on load. Output contains all available
  loaded data (rings, cells, images metadata, profile).
- Metadata app: same layout as the flags app; Crossref citation search
  removed.
- Docs: new
  [`vignette("update-combine")`](https://tria-db.github.io/rxs2tria/articles/update-combine.md);
  [`vignette("QWAdata")`](https://tria-db.github.io/rxs2tria/articles/QWAdata.md)
  lists all cells and rings columns.

## rxs2tria 0.1.4

### Breaking changes

- JSON schemas are split by stage: shared definitions in
  `core/<component>.json`, overlays `submission_<component>.json` and
  `tria_<component>.json`, metadata app extensions
  `app_<component>.json`.
- `compile_resources()` and `recompile_resources()` are renamed to
  [`compile_supplementary()`](https://tria-db.github.io/rxs2tria/reference/compile_supplementary.md)
  and
  [`recompile_supplementary()`](https://tria-db.github.io/rxs2tria/reference/recompile_supplementary.md)
  ([`vignette("supplementary")`](https://tria-db.github.io/rxs2tria/articles/supplementary.md)).
- `update_QWAdata(x, meta, imgs_to_reread = NULL, ...)` synchronises the
  data with `meta` (new images added, absent ones removed);
  `imgs_to_update` is renamed to `imgs_to_reread`, also in
  [`update_QWAimages()`](https://tria-db.github.io/rxs2tria/reference/update_QWAimages.md),
  which loses `settings_date_tz`.
- [`QWAdata()`](https://tria-db.github.io/rxs2tria/reference/QWAdata.md)
  and
  [`read_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/read_QWAdata.md)
  no longer complete the ring years or add `cno` (done by
  [`complete_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/complete_QWAdata.md))
  and require `woodpiece_label` and `slide_label` in the rings.
  [`check_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/check_QWAdata.md)
  loses `meta`, see
  [`check_consistency()`](https://tria-db.github.io/rxs2tria/reference/check_consistency.md).
- `exclude_issues` is initialised from `incomplete_ring` only;
  `exclude_mode` is deprecated.
- `complete_QWAprofile()` is removed.

### New features

- `QWAmetadata` objects know their stage
  ([`is_submission()`](https://tria-db.github.io/rxs2tria/reference/is_submission.md)):
  components are aligned, checked and written with the schemas of
  submission files or TRIA dataset files.
- The `check_*()` functions are the final checks before a submission:
  they warn on issues TRIA would reject, return `TRUE`/`FALSE` invisibly
  and abort with `strict = TRUE`. New
  [`check_consistency()`](https://tria-db.github.io/rxs2tria/reference/check_consistency.md)
  checks the objects against each other.
- New
  [`update_QWAmetadata()`](https://tria-db.github.io/rxs2tria/reference/update_QWAmetadata.md),
  [`combine_QWAimages()`](https://tria-db.github.io/rxs2tria/reference/combine_QWAimages.md),
  [`combine_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/combine_QWAdata.md),
  [`combine_QWAmetadata()`](https://tria-db.github.io/rxs2tria/reference/combine_QWAmetadata.md)
  and
  [`extract_ring_measures()`](https://tria-db.github.io/rxs2tria/reference/extract_ring_measures.md).
- New
  [`scale_for_tsap()`](https://tria-db.github.io/rxs2tria/reference/scale_for_tsap.md)
  and
  [`write_tsap()`](https://tria-db.github.io/rxs2tria/reference/write_tsap.md)
  write
  [`extract_rwl()`](https://tria-db.github.io/rxs2tria/reference/extract_rwl.md)
  series as TSAP import files.
- [`calculate_sector_profiles()`](https://tria-db.github.io/rxs2tria/reference/calculate_sector_profiles.md)
  and
  [`calculate_band_profiles()`](https://tria-db.github.io/rxs2tria/reference/calculate_sector_profiles.md)
  gain `apply_exclusions` and `tissue`.
- [`write_QWAmetadata()`](https://tria-db.github.io/rxs2tria/reference/write_QWAmetadata.md),
  [`write_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/write_QWAdata.md)
  and
  [`write_QWAimages()`](https://tria-db.github.io/rxs2tria/reference/write_QWAimages.md)
  gain `drop_empty = TRUE` (app columns empty in all rows are not
  written);
  [`write_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/write_QWAdata.md)
  gains `keep_derived = TRUE`.

### Other changes

- All functions taking a QWA object abort on invalid objects (missing or
  `NA` keys, duplicate images or ring years).
- Empty values are written as `null` in JSON and as empty fields in CSV.
  Timestamps are local clock times, written as `YYYY-MM-DDTHH:MM:SS`.
- Schema `colType`s are `key`, `measure`, `derived`, `estimate`, `flag`,
  `meta_input` and `qc_input`.
- `NA` in `exclude_dupl` and `exclude_issues` counts as FALSE, so not
  excluded.
- Fixes:
  [`extract_rwl()`](https://tria-db.github.io/rxs2tria/reference/extract_rwl.md)
  includes `eww` and `lww`;
  [`QWAprofile()`](https://tria-db.github.io/rxs2tria/reference/QWAprofile.md)
  defaults to `profile_type = "sector"`.

## rxs2tria 0.1.3

- overhauled and finalised the extract rwl logic: new
  [`extract_rwl()`](https://tria-db.github.io/rxs2tria/reference/extract_rwl.md)
  with
  [`scale_for_tucson()`](https://tria-db.github.io/rxs2tria/reference/scale_for_tucson.md)
  and
  [`rename_for_tucson()`](https://tria-db.github.io/rxs2tria/reference/rename_for_tucson.md)
  (then write with
  [`dplR::write.tucson()`](https://rdrr.io/pkg/dplR/man/write.tucson.html)),
  also added an `Export rwl` button to the flags Shiny app.
- overhauled the supplementary resources handling. Supplementary
  resources info is no longer part of the `QWAmetadata` object.
  `compile_resources()`, `recompile_resources()` and
  [`check_supplementary()`](https://tria-db.github.io/rxs2tria/reference/check_supplementary.md)
  replace the existing functions. The output suppl resource manifest is
  a slim table listing and describing each file, to be submitted
  alongside the zip.
- completed the ROXAS AI metadata attributes. renamed several
  ROXAS/ROXAS AI image metadata fields for clarity/consistency
  (`dbl_cwt_threshold` -\> `cluster_dbl_cwt_threshold`, `maxrel_opp_cwt`
  -\> `opposite_cwt_ratio_limit`, `relwidth_cwt_window` -\>
  `relwidth_cwt_integration`, `comment` -\> `img_comment`,
  `rxs_created_at` -\> `meas_created_at`); backcomp:
  [`read_QWAimages()`](https://tria-db.github.io/rxs2tria/reference/read_QWAimages.md),
  [`read_QWAmetadata()`](https://tria-db.github.io/rxs2tria/reference/read_QWAmetadata.md)
  and the flags app convert old names automatically.
- new required dataset field `ds_title`;
  [`read_QWAmetadata()`](https://tria-db.github.io/rxs2tria/reference/read_QWAmetadata.md)
  falls back to `ds_name` for older files.
- [`read_QWAdata()`](https://tria-db.github.io/rxs2tria/reference/read_QWAdata.md)
  no longer has a `components` argument; pass only `file_cells` or
  `file_rings` to read a single component. With `dir`, a missing
  component now warns instead of aborting.
- [`collect_settings_data()`](https://tria-db.github.io/rxs2tria/reference/collect_settings_data.md)
  now requires the image file paths for ROXAS AI as well (to get the
  actual image file size, not always correct in ROXAS AI metadata due to
  compression).
- `img_created_at` in
  [`collect_settings_data()`](https://tria-db.github.io/rxs2tria/reference/collect_settings_data.md)
  is auto converted to datetime since it should be uniform in format.
  Now only `meas_created_at` for classical ROXAS data needs manual
  conversion.
- add vignette stubs for the Shiny apps and a new
  [`vignette("submission")`](https://tria-db.github.io/rxs2tria/articles/submission.md).

## rxs2tria 0.1.2

- [`build_QWAimages()`](https://tria-db.github.io/rxs2tria/reference/build_QWAimages.md)
  now comes with a safeguard against uncoverted datetime columns in
  `df_settings`.
- [`collect_settings_data()`](https://tria-db.github.io/rxs2tria/reference/collect_settings_data.md)
  now accepts the data structure data frame directly (`df` argument),
  auto-detects `roxas_version` from the settings file names when not
  supplied, and no longer requires the file path vectors to be passed
  individually.
- `collect_resources()` now records an MD5 `checksum` and `size_bytes`
  for each file (used to verify integrity of supplementary files on
  upload). Expanded documentation of the resources step, including a new
  `vignette("resources")`.
- New
  [`vignette("reopen-dataset")`](https://tria-db.github.io/rxs2tria/articles/reopen-dataset.md)
  documents how to re-open a downloaded TRIA dataset using the
  individual `read_*` functions.
- The flags app now accepts a `QWAmetadata` `.json` file directly as the
  images metadata input (its `$images` component is extracted), in
  addition to a `QWAimages` `.csv`.

## rxs2tria 0.1.1

- improved output of get_roxas_files to warn instead of abort for
  missing files -\> now returns a df of the fnames
- improved shiny meta app to avoid costly ht rendering on image table,
  tweaks based on FB from GvA
- QWAdata validity checks based on json schema instead of hardcoded

## rxs2tria 0.1.0

- Initial (somewhat) stable release.
