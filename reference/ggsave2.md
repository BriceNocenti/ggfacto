# Save a plot as image

Save a plot as image

## Usage

``` r
ggsave2(
  plot = ggplot2::last_plot(),
  dir = NULL,
  name = "Plot",
  xt = "png",
  dpi = 600,
  width = 21,
  height,
  scale = 1,
  replace = FALSE,
  open = rlang::is_interactive()
)
```

## Arguments

- plot:

  The plot, created with ggplot2.

- dir:

  The directory in which to save the file, created if needed. Default to
  the temporary directory: write `dir = getwd()` for the working
  directory, or set global option `"ggfacto.export_dir"` with
  [`options`](https://rdrr.io/r/base/options.html).

- name:

  The name of the file to save, with or without its extension.

- xt:

  The extension, i.e. the file format (`"png"`, `"svg"`, `"pdf"`...). An
  extension written in `name` wins.

- dpi:

  The resolution.

- width:

  The width in centimeters.

- height:

  The height in centimeters. By default, the graph's own ratio of height
  to width (the axes keep the same scale), or `width / 1.42` for a plain
  ggplot.

- scale:

  Multiplies the size of the text and the marks relative to the page, as
  in [`ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html):
  above 1, everything looks smaller.

- replace:

  Replace file ? By default, number added to find a new name.

- open:

  Should the file be opened at once, in the system's image viewer, from
  which it can be copied into a word processor ?

## Value

The plot, invisibly. Creates a file as a side effect, and prints its
path.
