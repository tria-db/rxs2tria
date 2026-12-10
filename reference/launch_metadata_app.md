# Launch the metadata Shiny app

The app may be used to provide all the required and optional metadata
for a TRIA submission, see
[`vignette("metadata-app")`](https://tria-db.github.io/rxs2tria/articles/metadata-app.md).

The app asks for the input data on start: the object given in `meta`, a
file, or the example data. Only one window of the app can hold data per
R session.

The app returns the edited metadata when it is quit with "Quit app" or
by closing the browser tab. Assign the result to keep it, or use
`.Last.value` straight after the app quits. Saving to file in the app
keeps the edits if the app or the R session stops otherwise.

## Usage

``` r
launch_metadata_app(meta = NULL, dir = NULL)
```

## Arguments

- meta:

  Optional
  [QWAimages](https://tria-db.github.io/rxs2tria/reference/QWAimages.md)
  or
  [QWAmetadata](https://tria-db.github.io/rxs2tria/reference/QWAmetadata.md)
  object to open the app with.

- dir:

  Folder path to use as default value when saving the edited `meta` to
  file in the app; defaults to the working directory. Requires `meta`.

## Value

Invisibly, the
[QWAmetadata](https://tria-db.github.io/rxs2tria/reference/QWAmetadata.md)
object of the data loaded last, with the edits made in the app. `NULL`
if no data was loaded.
