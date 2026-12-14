# Display or save a ggbrain plot

A complete ggbrain specification displays automatically at the console
and in notebook chunks. Use `print(x)` inside loops and functions.
Printing an incomplete specification lists the missing components. Add
figure labels, themes and layouts directly to the specification. Combine
complete plots with [figure
composition](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_composition.md).
Use
[`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
to edit individual panels.

## Usage

``` r
# S3 method for class 'ggb'
plot(x, ..., newpage = is.null(vp), vp = NULL)

# S3 method for class 'ggb'
print(x, ..., newpage = is.null(vp), vp = NULL)

# S3 method for class 'ggb'
grid.draw(x, recording = TRUE)

# S3 method for class 'ggbrain_composition'
plot(x, ..., newpage = is.null(vp), vp = NULL)

# S3 method for class 'ggbrain_composition'
print(x, ...)

# S3 method for class 'ggbrain_composition'
grid.draw(x, recording = TRUE)
```

## Arguments

- x:

  A plot specification created with
  [`ggbrain()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain.md)
  or a [figure
  composition](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_composition.md).

- ...:

  Arguments passed to
  [`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md),
  such as `guides = "keep"`.

- newpage:

  Start a new page before drawing. Defaults to `is.null(vp)`.

- vp:

  Optional viewport or viewport name. Drawing returns to the caller's
  viewport when finished.

- recording:

  Whether grid should record the drawing on its display list.

## Value

[`print()`](https://rdrr.io/r/base/print.html) returns the original
specification invisibly.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns the
rendered patchwork invisibly, or `NULL` if there are no layers.
`grid.draw()` returns invisibly.

## Details

[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
accepts the specification directly as its `plot` argument. When you omit
`plot`, it saves
[`ggplot2::last_plot()`](https://ggplot2.tidyverse.org/reference/get_last_plot.html).
Both rendering and displaying a complete figure set the last plot to the
full patchwork.
[`grid::grid.draw()`](https://rdrr.io/r/grid/grid.draw.html) draws
inside the current viewport without starting a page.
