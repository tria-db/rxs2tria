# rxs2tria (development version)

* Metadata app: TRIA dataset files open for browsing only (not saved or returned to R).

# rxs2tria 0.1.5

* `write_QWAdata()` writes only the components given by `file_cells` / `file_rings`, or with `dir` the components present in `x`. `read_QWAdata(dir =)` reads only files named `[{dataset_name}_]QWAcells/QWArings.csv(.gz)`; the `write_*()` functions inform when a file name does not follow this pattern.
* More checks in the `check_*()` functions: duplicate and invalid ORCIDs, licence "other" details, additional components, negative values in `QWAdata`, inconsistent duplicate-ring flags.
* `get_roxas_files()` and `compile_supplementary()` handle all image formats supported by ROXAS (AI) for the original images.
* Fewer, grouped messages. `check_QWAimages()` warns on images without settings or image file data and on missing or invalid `spatial_resolution` / `outmost_year`.
* `launch_flags_app(data, meta, profile, dir)` and `launch_metadata_app(meta, dir)` take the objects to edit, load from and save to files via ShinyFiles dialogs, and return the edited objects on quit.
* Both apps: unsaved-changes indicator and leave-page guard, "Save" / "Save as…" and "Quit app".
* Flags app: new layout (resizable plot, column selection with flagged counts); multi-select species and site filters; preferred image type, and the annotated image opens when the original is missing; invalid or incomplete input is refused on load. Output contains all available loaded data (rings, cells, images metadata, profile).
* Metadata app: same layout as the flags app; Crossref citation search removed.
* Docs: new `vignette("update-combine")`; `vignette("QWAdata")` lists all cells and rings columns.

# rxs2tria 0.1.4

## Breaking changes

* JSON schemas are split by stage: shared definitions in `core/<component>.json`, overlays `submission_<component>.json` and `tria_<component>.json`, metadata app extensions `app_<component>.json`.
* `compile_resources()` and `recompile_resources()` are renamed to `compile_supplementary()` and `recompile_supplementary()` (`vignette("supplementary")`).
* `update_QWAdata(x, meta, imgs_to_reread = NULL, ...)` synchronises the data with `meta` (new images added, absent ones removed); `imgs_to_update` is renamed to `imgs_to_reread`, also in `update_QWAimages()`, which loses `settings_date_tz`.
* `QWAdata()` and `read_QWAdata()` no longer complete the ring years or add `cno` (done by `complete_QWAdata()`) and require `woodpiece_label` and `slide_label` in the rings. `check_QWAdata()` loses `meta`, see `check_consistency()`.
* `exclude_issues` is initialised from `incomplete_ring` only; `exclude_mode` is deprecated.
* `complete_QWAprofile()` is removed.

## New features

* `QWAmetadata` objects know their stage (`is_submission()`): components are aligned, checked and written with the schemas of submission files or TRIA dataset files.
* The `check_*()` functions are the final checks before a submission: they warn on issues TRIA would reject, return `TRUE`/`FALSE` invisibly and abort with `strict = TRUE`. New `check_consistency()` checks the objects against each other.
* New `update_QWAmetadata()`, `combine_QWAimages()`, `combine_QWAdata()`, `combine_QWAmetadata()` and `extract_ring_measures()`.
* New `scale_for_tsap()` and `write_tsap()` write `extract_rwl()` series as TSAP import files.
* `calculate_sector_profiles()` and `calculate_band_profiles()` gain `apply_exclusions` and `tissue`.
* `write_QWAmetadata()`, `write_QWAdata()` and `write_QWAimages()` gain `drop_empty = TRUE` (app columns empty in all rows are not written); `write_QWAdata()` gains `keep_derived = TRUE`.

## Other changes

* All functions taking a QWA object abort on invalid objects (missing or `NA` keys, duplicate images or ring years).
* Empty values are written as `null` in JSON and as empty fields in CSV. Timestamps are local clock times, written as `YYYY-MM-DDTHH:MM:SS`.
* Schema `colType`s are `key`, `measure`, `derived`, `estimate`, `flag`, `meta_input` and `qc_input`.
* `NA` in `exclude_dupl` and `exclude_issues` counts as FALSE, so not excluded.
* Fixes: `extract_rwl()` includes `eww` and `lww`; `QWAprofile()` defaults to `profile_type = "sector"`.

# rxs2tria 0.1.3

* overhauled and finalised the extract rwl logic: new `extract_rwl()` with `scale_for_tucson()` and `rename_for_tucson()` (then write with `dplR::write.tucson()`), also added an `Export rwl` button to the flags Shiny app.
* overhauled the supplementary resources handling. Supplementary resources info is no longer part of the `QWAmetadata` object. `compile_resources()`, `recompile_resources()` and `check_supplementary()` replace the existing functions. The output suppl resource manifest is a slim table listing and describing each file, to be submitted alongside the zip.
* completed the ROXAS AI metadata attributes. renamed several ROXAS/ROXAS AI image metadata fields for clarity/consistency (`dbl_cwt_threshold` -> `cluster_dbl_cwt_threshold`, `maxrel_opp_cwt` -> `opposite_cwt_ratio_limit`, `relwidth_cwt_window` -> `relwidth_cwt_integration`, `comment` -> `img_comment`, `rxs_created_at` -> `meas_created_at`); backcomp: `read_QWAimages()`, `read_QWAmetadata()` and the flags app convert old names automatically. 
* new required dataset field `ds_title`; `read_QWAmetadata()` falls back to `ds_name` for older files.
* `read_QWAdata()` no longer has a `components` argument; pass only `file_cells` or `file_rings` to read a single component. With `dir`, a missing component now warns instead of aborting.
* `collect_settings_data()` now requires the image file paths for ROXAS AI as well (to get the actual image file size, not always correct in ROXAS AI metadata due to compression).
* `img_created_at` in `collect_settings_data()` is auto converted to datetime since it should be uniform in format. Now only `meas_created_at` for classical ROXAS data needs manual conversion.
* add vignette stubs for the Shiny apps and a new `vignette("submission")`.

# rxs2tria 0.1.2

* `build_QWAimages()` now comes with a safeguard against uncoverted datetime 
columns in `df_settings`.
* `collect_settings_data()` now accepts the data structure data frame directly (`df` argument), auto-detects `roxas_version` from the settings file names when not supplied, and no longer requires the file path vectors to be passed individually.
* `collect_resources()` now records an MD5 `checksum` and `size_bytes` for each file (used to verify integrity of supplementary files on upload). Expanded documentation of the resources step, including a new `vignette("resources")`.
* New `vignette("reopen-dataset")` documents how to re-open a downloaded TRIA dataset using the individual `read_*` functions.
* The flags app now accepts a `QWAmetadata` `.json` file directly as the images metadata input (its `$images` component is extracted), in addition to a `QWAimages` `.csv`.

# rxs2tria 0.1.1

* improved output of get_roxas_files to warn instead of abort for missing files -> now returns a df of the fnames
* improved shiny meta app to avoid costly ht rendering on image table, tweaks based on FB from GvA
* QWAdata validity checks based on json schema instead of hardcoded

# rxs2tria 0.1.0

* Initial (somewhat) stable release.
