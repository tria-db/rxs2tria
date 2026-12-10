# Launch the ring flags Shiny app

The app may be used to inspect the ring and cell measurement series
(cells aggregated to sector profiles), spot missing sections or dating
problems, and to flag rings with quality issues or discrete features,
see
[`vignette("flags-app")`](https://tria-db.github.io/rxs2tria/articles/flags-app.md).

The app asks for the input data on start: the objects given in `data`,
`meta` and `profile`, files, or the example data. Only one window of the
app can hold data per R session.

The app returns the edited data when it is quit with "Quit app" or by
closing the browser tab. Assign the result to keep it, or use
`.Last.value` straight after the app quits. Saving to file in the app
keeps the edits if the app or the R session stops otherwise.

## Usage

``` r
launch_flags_app(data = NULL, meta = NULL, profile = NULL, dir = NULL)
```

## Arguments

- data:

  Optional
  [QWAdata](https://tria-db.github.io/rxs2tria/reference/QWAdata.md)
  object with rings, to open the app with (the cells, if present, are
  not shown, only kept to save them).

- meta:

  Optional
  [QWAimages](https://tria-db.github.io/rxs2tria/reference/QWAimages.md)
  or
  [QWAmetadata](https://tria-db.github.io/rxs2tria/reference/QWAmetadata.md)
  object of the images (filters, image files, image comments). Requires
  `data`.

- profile:

  Optional sector
  [QWAprofile](https://tria-db.github.io/rxs2tria/reference/QWAprofile.md).
  Requires `data`.

- dir:

  Folder to save `data` to; defaults to the working directory. Requires
  `data`.

## Value

Invisibly, a list of the data loaded last: `data`, a
[QWAdata](https://tria-db.github.io/rxs2tria/reference/QWAdata.md)
object with the rings with the edited flags and, if passed in `data`,
the cells (else `NULL`); `meta`, the
[QWAimages](https://tria-db.github.io/rxs2tria/reference/QWAimages.md)
or
[QWAmetadata](https://tria-db.github.io/rxs2tria/reference/QWAmetadata.md)
object as loaded, with the `comment_handled` column if image comments
were reviewed (`NULL` if none loaded); `profile`, the
[QWAprofile](https://tria-db.github.io/rxs2tria/reference/QWAprofile.md)
as loaded (or `NULL`). `NULL` if no data was loaded.
