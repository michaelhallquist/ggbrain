# Draw a rendered ggbrain patchwork

Use [`grid::grid.draw()`](https://rdrr.io/r/grid/grid.draw.html) to draw
in the current viewport. For an export with a blank figure background,
also pass `bg = "transparent"` to
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
so the device does not inherit the last panel's color.

## Usage

``` r
# S3 method for class 'ggbrain_patchwork'
plot(x, newpage = is.null(vp), vp = NULL, ...)

# S3 method for class 'ggbrain_patchwork'
print(x, newpage = is.null(vp), vp = NULL, ...)

# S3 method for class 'ggbrain_patchwork'
grid.draw(x, recording = TRUE)
```

## Arguments

- x:

  A `ggbrain_patchwork` object returned by
  [`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md).

- newpage:

  Start a new page before drawing. Defaults to `is.null(vp)`.

- vp:

  Optional viewport or viewport name. Drawing returns to the caller's
  viewport when finished.

- ...:

  additional arguments. Not currently used

- recording:

  Whether grid should record the drawing on its display list.

## Value

`patchworkGrob` object, invisibly
