# Changelog

## ggbrain (development version)

- All six geoms now accept `slice_index`, `plane` and `coord` with the
  same matching rules as
  [`annotate_slice()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_slice.md).
  Only matching slices train the layer’s scales. Skipped layers keep
  their drawing order and return zero rows from
  [`ggbrain_layer_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md).

- Isolated pixels in fixed fills, translucent rasters and raster
  outlines now retain their pixel size and transparent gaps, even on
  slices without an anatomical background.

- [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
  now accepts `alpha_scale` for `aes(alpha = ...)`. Map statistics or
  categories to opacity with a ggplot2 scale shared across displayed
  slices. Inspect the input and final opacity with
  [`ggbrain_layer_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md).
  Existing literal opacity and `alpha_cutoff` mappings are unchanged.

- **Drawing order has changed.** Images, outlines, annotations and
  region labels now draw in the order you add them with `+`, including
  within reusable groups. Move labels or annotations to the end if they
  should stay above every image. Default legends follow the same order,
  with explicit guide orders taking precedence.

- `ggbrain_build(p)$layers` now includes one row per annotation call.
  Numeric indices in
  [`ggbrain_layer_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md)
  count these rows. The extractor returns zero rows on slices where an
  annotation has no marks.

- On ggplot2 3.5.x, collected legends keep their order when a layer
  first appears on a later slice. Color bars with distinct break
  positions stay separate, and hiding a directed figure legend works
  with collected guides.

- `geom_outline(method = "contour")` draws vector paths with
  configurable `linewidth` and `linetype`. Pixels that meet only at a
  corner have separate outlines. The default remains
  `method = "raster"`.

- [`annotate_crosshairs()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_crosshairs.md)
  now draws solid lines with a 6 mm clear radius around the focus, a
  line width of 0.65 and a contrasting outline of 0.15 on each side. For
  the previous style, use `linetype = "dashed"`, `gap = 0`,
  `linewidth = 0.4` and `outline_width = 0`. Crosshairs retain
  fractional display positions and center on repeated pixels after
  nearest-neighbor resizing.

- Downsampled continuous slices use the centers of the averaged bins for
  coordinate lookup and alignment of categorical overlays.

- [`subcluster_voxels()`](https://michaelhallquist.github.io/ggbrain/reference/subcluster_voxels.md)
  partitions selected 3D components by a peak-seeded watershed.
  Subcluster IDs link plots, slices, crosshairs and atlas tables to
  their original parents. A single
  [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
  can now contain several unquoted assignments.

- Default discrete scales use an HCL palette above 12 levels so larger
  cluster and atlas maps retain every category.

## ggbrain 1.0 (28Nov2026)

- [`annotate_coordinates()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_coordinates.md)
  now accepts `slice_index`, `plane`, and `coord` targeting arguments
  (matching
  [`annotate_slice()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_slice.md)
  and
  [`annotate_orientation()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_orientation.md))
  for both `"panel"` and `"caption"` placements, intersecting combined
  selectors and validating inputs eagerly.

- [`theme_figure()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md)
  (and `plot_annotation(theme = ...)`) now propagates explicit
  `legend.*` styling elements (such as `legend.text`, `legend.title`,
  `legend.key.size`, and `legend.margin`) alongside `legend.position`
  and `legend.direction` to collected legends on both standalone
  montages and composed figures with `plot_layout(guides = "collect")`,
  while leaving slice titles, captions, backgrounds, and uncollected
  (`guides = "keep"`) legends untouched.

- Multi-layer montages now default legend ordering to bottom-to-top
  layer order
  ([`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
  -\>
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  -\>
  [`geom_region_label()`](https://michaelhallquist.github.io/ggbrain/reference/geom_region_label.md),
  with mapped opacity keys immediately following their parent layer)
  instead of `ggplot2`’s hash-based tie-breaking across `ggnewscale`
  aesthetics. Explicit `order` values supplied in `guide_legend()` or
  `guide_colorbar()` remain untouched and take precedence over
  default-ordered layers, and
  [`scale_fill_bisided()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_bisided.md)
  now preserves custom `guide_colorbar()` options while keeping positive
  bars above negative bars.

- Adding
  [`ggplot2::guides()`](https://ggplot2.tidyverse.org/reference/guides.html)
  directly to a `ggbrain` specification or `ggbrain_composition` now
  raises a targeted error explaining why layer-level scales
  (`guide = ...` on `fill_scale` / `color_scale`, `show_legend = FALSE`)
  or `theme(legend.position = "none")` should be used instead.

- [`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
  now accepts per-slice character vectors for `title` and `subtitle`
  matching the number of slices (alongside scalar strings reused across
  slices and `NA_character_` entries to omit labels on individual
  slices), across explicit coordinate vectors,
  [`montage()`](https://michaelhallquist.github.io/ggbrain/reference/montage.md),
  and
  [`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
  selectors.

- Aligned
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  fixed-color and identity-scale behavior with `ggplot2`,
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md),
  and `geom_region_*()`: supplying `color_scale` without
  `aes(color = ...)` or alongside a fixed `color` now raises an error,
  `aes(color = I(...))` draws literal stroke colors without a legend
  across slices (and rejects a conflicting `color_scale`), mismatched
  continuous vs. discrete `color_scale` mappings now raise a clear
  error, and
  [`?geom_outline`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  now documents the standard `ggplot2` single-key outline legend
  patterns.

- Default montage titles now use `vjust = 1` (matching standard
  `ggplot2` themes and per-slice titles) so figure titles styled without
  an explicit `vjust` no longer crowd subtitles or top legends and align
  flush with adjacent `ggplot2` panel titles.

- Standalone montages now orient collected legends automatically when
  the figure annotation explicitly sets `legend.position` or
  `legend.direction` (for example via
  `plot_annotation(theme = theme(legend.position = "bottom"))`), both
  before and after
  [`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md).
  Explicit `guide_colorbar(direction = ...)` overrides still apply.
  Hiding the figure legend leaves slice legends available when switching
  to `guides = "keep"`.

- Cross-panel `plot_layout(guides = "collect")` now omits redundant
  slice legend backdrops when a montage’s background already matches the
  outer canvas and deduplicates matching legends shared between
  `ggbrain` montages and ordinary `ggplot2` panels (such as a
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
  fill map beside a `geom_col()` bar chart). Legends with different
  colour bar break positions, key shapes, stroke widths or contrasting
  backdrops stay separate. Automatic legend backdrops update when the
  figure background changes after
  [`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md).

- [`annotate_slice()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_slice.md)
  now supports targeting slices by anatomical `plane` (`"sagittal"`,
  `"coronal"`, `"axial"`, `"x"`, `"y"`, `"z"`) or slice `coord` (world
  coordinates such as `"x = -35.1"`, percentages such as `"x = 25%"`, or
  voxel indices such as `"k = 1"`), as well as multi-index `slice_index`
  vectors and an all-slice default when no selector is supplied.
  Combining selectors intersects them.

- Added
  [`theme_figure()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md)
  and
  [`theme_slices()`](https://michaelhallquist.github.io/ggbrain/reference/theme_figure.md)
  to style montage/figure annotations and slice panels independently
  without cross-leakage or order sensitivity, accepting either named
  [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
  elements or existing theme objects on both standalone montages and
  composed figures.

- Inspect a montage with
  [`ggbrain_build()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md)
  before drawing. Compare extracted pixels with evaluated mappings using
  [`ggbrain_slice_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md)
  and
  [`ggbrain_layer_data()`](https://michaelhallquist.github.io/ggbrain/reference/ggbrain_build.md).
  Pass the build to
  [`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
  to reuse the computed volumes, cluster memberships, slice data, and
  traced outlines. The existing `$get_slice_data()` method now extracts
  pixels without creating a figure.

- Composed figures (`a | b`, `a / b`) now hoist montage titles,
  subtitles, and captions onto each child’s outer layout cell so section
  headings align flush across rows and columns regardless of slice count
  or fixed aspect ratio.

- `plot_layout(guides = "collect")` and
  `render(..., guides = "collect")` on a `ggbrain_composition` now
  collect and deduplicate matching legends across composed montages
  (including nested groups unless a child sets
  `plot_layout(guides = "keep")`), `& theme(legend.position = ...)`
  preserves explicit `theme(legend.position = "none")` on children when
  repositioning legends, and
  `annotate_coordinates(placement = "caption")` now sits directly
  beneath its slice panels above any bottom legend.

- [`annotate_orientation()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_orientation.md)
  now anchors edge labels to the outer pixel boundaries of each slice
  rather than pixel centers and defaults to `offset = "3%"` so markers
  no longer touch or clip into the edge of the brain.

- [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  now draws hollow stroked boxes in discrete legends instead of solid
  filled squares, visually distinguishing contours from filled
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
  layers.

- Arrange complete figures with `a | b` or `a / b`, including ordinary
  ggplots on either side. Each montage keeps its titles, tags, slices
  and legends. Style the combined figure with `+` and share a theme with
  `&`. Print, save or render the composition directly.

- `annotate_crosshairs(stat = ..., n = ...)` now accepts `n` to restrict
  crosshairs to the `n` largest clusters (matching
  [`cluster_slices()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_slices.md)
  and
  [`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)),
  and
  [`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
  now accepts `subtitle` alongside `title` for per-panel subtitles.

- [`annotate_orientation()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_orientation.md)
  now supports panel-edge keywords (`show = "horizontal"` and
  `show = "vertical"`), plane filtering (`plane = "sagittal"`,
  `"coronal"`, `"axial"`, or `"x"`, `"y"`, `"z"`), and panel targeting
  (`slice_index = ...`).

- Named slice coordinates now keep each panel’s settings and orientation
  labels aligned with its image. Calculated slice indices within integer
  tolerance round to the nearest index before lookup.

- ggbrain now requires R 4.3.0 for operator dispatch and patchwork 1.3.0
  for clearing individual figure labels with `NULL`.

- Add `labs(title = ..., subtitle = ..., caption = ...)`, `ggtitle()`,
  ggplot2 themes, `plot_layout()` and `plot_annotation()` directly to a
  ggbrain specification. Shared themes apply to every slice and the
  figure. Slice-specific `theme_custom` settings take precedence. Use
  [`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
  to work with individual panels or combine complete figures.

- Complete ggbrain plots now display automatically and can be passed
  directly to
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).
  Printing an incomplete plot lists missing components. Both `render(p)`
  and `p + render()` return a visible patchwork. Assign the result to
  avoid displaying it in a console or notebook.

- All four region text and label geoms accept `color_scale` and
  `show_legend`. A custom scale uses the visible labels across all
  displayed slices. Reuse a palette with an outline or fill layer and
  set `show_legend = FALSE` on the labels to keep a single key.

- Breaking change.
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
  takes `mapping` second. Pass layer names with `name =`. Use
  expressions such as `geom_brain("atlas", aes(fill = beta / se))` to
  combine columns, aligned images, or contrasts on each displayed slice.
  Only `fill` and `alpha` can be mapped, and setting and mapping the
  same aesthetic (or supplying both fixed `fill` and `fill_scale`) now
  raises an error. Literal colors via `aes(fill = I(...))`, discrete
  `limits`, expression-based default legend titles, and cross-image
  mappings in
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  are also supported.

- Breaking change. Region text and boxed labels, including both repelled
  variants, accept `aes(label = ..., color = ...)` as their second
  argument. Label and color expressions use one row per region on each
  slice. A fixed text color can still be set outside `aes()`. Replace
  `label_column = "region"` or a positional `"region"` with
  `aes(label = region)`. Omitting the mapping uses the `label` column.

- [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  takes a mapping as its second argument. Use `color`,
  `aes(color = ...)` and `color_scale = scale_color_*()` in place of
  `outline`, `aes(outline = ...)` and `outline_scale = scale_fill_*()`.
  An explicit `group` chooses boundaries independently of stroke color.
  [`scale_color_lut()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_lut.md)
  supplies atlas colors and
  [`scale_color_bisided()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_bisided.md)
  supports signed statistics. The corresponding `colour` spellings are
  also accepted.

- Breaking change. Use `define(regions := cluster_voxels(active))` to
  name connected components and their properties. Replace
  `geom_brain_clusterized()` with `geom_brain("regions")` or map
  `fill = cluster_label` for IDs and voxel counts. Use
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  for boundaries.

- `cluster_slices("regions", n = 3, at = "peak")` selects planes
  independently of layer filters and `cluster_table(x, n = 3)`. Use
  [`cluster_table()`](https://michaelhallquist.github.io/ggbrain/reference/cluster_table.md)
  on a registered statistic to inspect clusters before or after
  rendering.

- `annotate_crosshairs(stat = "regions")` marks peaks on any displayed
  slices. It shares the selector’s `at` choices of peak, center of mass
  and nearest in-cluster voxel.

- Named and inline contrasts now use the full native voxel grid before
  slicing and display resampling. Nonlinear expressions, thresholds and
  volume summaries can produce different figures than in previous
  versions. Logical masks and conjunction labels use nearest-neighbor
  resampling.

- Bundled statistical examples now use the original 2.3 mm signed and
  absolute reward prediction-error maps in `extdata`, in both
  unthresholded and pTFCE-corrected form. Use
  `mni_template_2009c_pe_grid.nii.gz` for the matching anatomical
  underlay. The earlier 2 mm statistical examples and the duplicate
  Schaefer atlas file are no longer distributed. The 2 mm anatomy and
  `Schaefer_200_7networks_2009c_2mm.nii.gz` atlas still ship together.

- [`geom_region_text_repel()`](https://michaelhallquist.github.io/ggbrain/reference/geom_region_text_repel.md)
  and
  [`geom_region_label_repel()`](https://michaelhallquist.github.io/ggbrain/reference/geom_region_label_repel.md)
  now look for open space near each ROI and reserve space for
  neighboring labels on the slice. Set `avoid_leader_lines = TRUE` to
  also check whether another label obscures a straight leader line.
  Explicit nudges still control the starting positions.

- feature: Added
  [`read_lut()`](https://michaelhallquist.github.io/ggbrain/reference/read_lut.md)
  and
  [`scale_fill_lut()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_lut.md)
  to parse FreeSurfer, ITK-SNAP, and FSL/FSLeyes color lookup tables
  directly into tidy label tables (`value`, `label`, `r`, `g`, `b`,
  `color`) and build matching discrete `ggplot2` fill/outline scales.

- feature: atlas lookup tables supplied to `images(..., labels = ...)`
  now fully support numeric parcel/ROI columns (e.g., region-level
  effect sizes, *t*-statistics, or *p*-values) in addition to
  categorical labels. Unified scale limits, automatic default/bisided
  scale selection, `alpha_cutoff` opacity mapping, `fill_holes`,
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md),
  and contrast/subset expressions (e.g., `atlas[atlas.p_fdr < 0.05]`)
  all operate directly on joined numeric columns while preserving `NA`s
  for unmeasured parcels.

- feature:
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md)
  supports voxelwise opacity using a numeric layer column, aligned
  image, or named contrast. Set `alpha_cutoff` for transparent
  thresholding with a shared opacity key across slices. The default fade
  is quadratic. Set `alpha_power = 1` for a linear fade or choose
  another positive exponent.

- feature: display resampling now uses the voxel spacing of each
  in-plane axis and preserves generated cluster IDs.

- feature: cluster reports handle empty selections and mixed outline
  settings. Extending a rendered figure refreshes the data returned by
  slice inspection.

- feature:
  [`annotate_coordinates()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_coordinates.md)
  can put slice labels in per-panel captions. In-panel text gets edge
  padding and inward alignment at the default corner.

- feature: annotation position `"q1"` now means the 1st percentile. Use
  `"q1.0"` or `"q100"` for the 100th percentile.

- feature:
  [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
  now supports unquoted definitions such as
  `define(diff := img1 - img2)`

- feature: conjunctions can use `case_when(condition ~ "label", ...)`
  with first-match precedence

- feature: added
  [`target_resolution()`](https://michaelhallquist.github.io/ggbrain/reference/target_resolution.md)
  function to resample slices to a different resolution for display.
  This allows users to upsample images to finer resolution (e.g., show
  2.5mm data at 1mm) or downsample for faster rendering and smaller file
  sizes. Supports nearest neighbor, linear, cubic (default), and lanczos
  interpolation methods.

- feature: added
  [`annotate_orientation()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_orientation.md)
  function to add anatomical orientation labels to plots

- feature: added
  [`annotate_crosshairs()`](https://michaelhallquist.github.io/ggbrain/reference/annotate_crosshairs.md)
  function to add requested cross-hairs to relevant panels

- feature: Improve speed of `find_threads` by only decrementing neighbor
  counts for pixels identified from the initial full scan.

- feature: Move 3D connected-component labeling and cluster statistics
  into a single native traversal. This removes nested per-voxel R loops
  and repeated full-volume scans for each cluster while preserving 6-,
  18-, and 26-connectivity results.

- feature: Text colors on plots default to a color that contrasts with
  the background (allowing dark-on-light or light-on-dark plots)

- breaking change: legacy semicolon conjunctions now also use
  first-match precedence; place specific conditions first

- bugfix: preserve explicit, partial (`NA`), and functional `limits` as
  well as custom continuous and discrete `breaks` (including
  `scale_fill_lut(..., breaks = ...)`) across
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md),
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md),
  [`scale_fill_bisided()`](https://michaelhallquist.github.io/ggbrain/reference/scale_fill_bisided.md),
  and transformed or reversed scales under both `unify_scales = TRUE`
  and `unify_scales = FALSE`, while cloning scales per layer and draw so
  shared scale objects are never mutated.

- bugfix: replace regex rewriting in
  [`contrast_parser()`](https://michaelhallquist.github.io/ggbrain/reference/contrast_parser.md)
  with AST traversal so parenthesized/scaled subsets (e.g.,
  `2 * a[a > 0]`, `(a + 1)[a > 0]`), dotted image names, and string
  literals (including semicolons and image-name matches) parse
  accurately; support chained and overridden
  [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
  contrasts with transitive dependency updates, atomic rollback on
  errors, preserved categorical subset metadata, and consistent
  logical-mask handling across `case_when()`,
  [`geom_brain()`](https://michaelhallquist.github.io/ggbrain/reference/geom_brain.md),
  and
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md).

- bugfix: fix
  [`geom_outline()`](https://michaelhallquist.github.io/ggbrain/reference/geom_outline.md)
  grouping so coarse mappings (e.g., `aes(outline = network)`) merge
  adjacent parcels instead of splitting per ROI,
  `aes(outline = factor(value))` preserves discrete values, missing
  (`NA`) group values are excluded rather than outlined as a phantom
  region, `blur_edge` retains fixed `alpha` across repeated renders.

- bugfix: guard `+.ggb` (including `chooseOpsMethod.ggb` on R \>= 4.3)
  so adding unsupported `ggplot2` or `patchwork` objects before
  [`render()`](https://michaelhallquist.github.io/ggbrain/reference/render.md)
  raises an informative error instead of silently discarding the
  `ggbrain` specification, forward arguments in `+ render(...)`,
  propagate `ggbrain(base_size = ...)` to panels, keep empty outline or
  fixed-fill panels renderable, and draw to the active device in
  [`plot.ggbrain_plot()`](https://michaelhallquist.github.io/ggbrain/reference/plot.ggbrain_plot.md).

- bugfix: allow reading `trim_threads`, `fill_holes`, and
  `remove_specks` active bindings (including `trim_threads = 0`), apply
  `trim_threads` before `remove_specks` in `refine_image()`, fix
  `ggbrain_label$new()` defaults and British `colour` spelling on region
  labels, fix out-of-range annotation quantiles in `ggbrain_panel`, fix
  `winsorize_images()` on `NA`/negative values and `+.ggbrain_images`
  with empty objects, and handle empty, narrow, and constant ranges in
  [`range_breaks()`](https://michaelhallquist.github.io/ggbrain/reference/range_breaks.md)
  and
  [`integer_breaks()`](https://michaelhallquist.github.io/ggbrain/reference/integer_breaks.md).

- bugfix: clone input matrices in
  [`fill_from_edge()`](https://michaelhallquist.github.io/ggbrain/reference/fill_from_edge.md)
  and seed flood-filling along entire borders rather than only corners
  so exterior border indentations are not misclassified as interior
  holes; use C++11-compatible stack unpacking in
  [`flood_fill()`](https://michaelhallquist.github.io/ggbrain/reference/flood_fill.md);
  fix
  [`integer_mode()`](https://michaelhallquist.github.io/ggbrain/reference/integer_mode.md)
  and
  [`nn_impute()`](https://michaelhallquist.github.io/ggbrain/reference/nn_impute.md)
  for empty inputs, negative values with `demote_zeros`, and
  `ignore_zeros = FALSE`; and initialize unpopulated sparse cells to
  `NA` with index validation in
  [`df2mat()`](https://michaelhallquist.github.io/ggbrain/reference/df2mat.md).

- bugfix: fixed-color outlines of signed maps now trace both positive
  and negative regions.

- bugfix: corrected orientation labels for reversed voxel axes and
  preserved gaps between regions when trimming slice margins.

- bugfix: annotation position `"middle"` uses the midpoint of the slice
  grid, so overlays with unevenly distributed rows do not shift it.

- bugfix: avoid double calls to `refine_image()` when unifying
  categorical scales by releveling before data assignment

- bugfix: ensure `fill_holes` uses mode for categorical/labeled data
  (even with fixed outlines) and cap imputation radius for small slices

- bugfix: replace deprecated `aes_string()` with tidy-eval `aes()`
  mappings for rasters and labels

- bugfix: replace deprecated
  [`rlang::flatten()`](https://rlang.r-lib.org/reference/flatten.html)
  with internal `flatten_list_once()` helper.

- bugfix: correct row/column swap in the eastward check of
  count_neighbors.

- bugfix: switched `flood_fill` to stack-based approach to avoid
  overflow due to recursion.

- bugfix: Correct invalid 1-based indexing assumption in `nearest_pts`
  used for filling holes.

- bugfix: Refactor `nearest_pts` to exclude missing, non-finite,
  ignored-zero, and target pixels before selecting neighbors. This
  prevents invalid values from entering `nn_impute` when fewer than the
  requested number of valid neighbors are available and improves
  performance, especially for sparse images.

- Repeated rendering keeps resolved slice locations and cluster images
  local to each render.

- bugfix: Keep `ggbrain_images` metadata and nonzero-range caches
  synchronized after image addition, filtering, thresholding, and
  removal. Nested image filters are now applied correctly, and removing
  images also removes their names, labels, and other associated
  metadata.

- bugfix: Import
  [`ggplot2::geom_text()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
  and
  [`ggplot2::geom_label()`](https://ggplot2.tidyverse.org/reference/geom_text.html)
  so region text and label layers render without requiring users to
  attach ggplot2.

- bugfix: Correct convenience argument handling for
  `ggbrain(..., slices=)` and for applying `labels` or `filter` when
  [`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md)
  receives an existing `ggbrain_images` object.

- bugfix: Deep-clone layer and region-label fragments when attaching
  them to a plot, preventing reused fragments from sharing mutable R6
  state. Region-label slice data are now assigned to render-local clones
  rather than the stored plot specification.

- bugfix: Clear labels associated with old image data when an image is
  replaced under an existing name. Object-to-object additions install
  labels from the replacement object when provided.

- bugfix: Use bisided scale for all slices when `unify=TRUE` but only
  some slices have positive and negative values

- bugfix: Use square data for outlines to avoid warnings about
  misalignment

- bugfix: Always apply filter expressions passed with
  [`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md),
  not just for labeled images

- bugfix: Do not default to bisided scale for underlay when in contains
  negative values

- bugfix: conjunction labels are preserved as factor levels and
  automatically use categorical fill scales

- tests: add core vignette-style integration tests covering rendering,
  outlines, and labeled atlas slices; add tests for `refine_image` call
  count and hole filling

## ggbrain 0.9.1 (22Aug2025)

CRAN release: 2025-08-22

- updated ggplot_add methods to be compatible with ggplot2 4.0

## ggbrain 0.9.0 (18Mar2025)

CRAN release: 2025-03-20

- notice: annotate_panel is now called annotate_slice for consistency
- notice: the plot() method now works with rendered and un-rendered
  objects, always drawing to the current graphics device
- feature: Support use of label columns in contrast specification
- feature: Support use of inline factor() specification in aes() for a
  `geom_outline` or `geom_brain` layer
- feature: If layer definition uses := syntax, use the lefthand side as
  the layer name when no name is provided
- bugfix: Allow for quantile “q” specifications for label position that
  can be 1-100 (percentile) or 0-1 (quantile)
- bugfix: Do not throw error when contrast specification includes equals
  sign (logical tests)
- bugfix: Only use := syntax for naming contrasts. For compound contrast
  expressions, use = ; =
- bugfix: Pass through label_columns as attribute from inline contrast
  definitions of the form =
- bugfix: Handle fixed fill in ggbrain_layers when alpha \< 1
- bugfix: retain the order of ordered factors in labels when
  `unify_scales = TRUE`
- bugfix: copy through label columns for simple subset contrasts
- bugfix: extend background color rectangle to cover entire plot when
  legend is large
- bugfix: support ggplot2 3.5.0+, working around collision with
  ggnewscale for categorical images

## ggbrain 0.8.1 (21Mar2023)

CRAN release: 2023-03-21

- feature: `ggbrain` objects can be added together, allowing common
  parts across plots to be reused
- feature: `geom_outline` now supports dilation and erosion using the
  `dil_ero` argument
- feature: `geom_region_label*` and `geom_region_text*` now support a
  `min_px` argument that controls the minimum number of pixels on a
  slice that will result in a label. Helps reduce labeling of small
  regions
- feature: support aes(outline=, group=) for geom_outline, allowing for
  subdivision of outlines
- bugfix: add workaround for show.legend bug when there are multiple
  fill layers: <https://github.com/eliocamp/ggnewscale/issues/32>
- bugfix: switch to linewidth instead of size for borders in
  ggbrain_panel object
- bugfix: default to cyan color (with message) if geom_outline is added
  without any color information
- bugfix: correction to pass forward data.frame after `fill_holes`
  algorithm is applied
- bugfix: nn interpolation for `fill_holes` now takes the mean of
  neighbors for continuous-valued data
- bugfix: use the correct fill column when using `remove_specks` for a
  categorical image

## ggbrain 0.8 (21Oct2022)

- first public release of the package to CRAN (hooray!)
- feature: add
  [`define()`](https://michaelhallquist.github.io/ggbrain/reference/define.md)
  function to support contrast definition in ggbrain pipeline outside of
  a given layer
- feature: fixed fill colors are now supported in `geom_brain` using
  `geom_brain(fill='color_here')`
- feature:
  [`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md)
  supports a `volumes` argument so that volumes from 4-D images can be
  visualized
- feature: [`plot()`](https://rdrr.io/r/graphics/plot.default.html) on a
  ggbrain object supports `guides` argument that passes to
  `plot_layout()` in `patchwork`. Also, the default is now
  `guides="collect"`, which combines shared legends.
- feature: support `min_coord` and `max_coord` in `montage` function for
  coordinate-based ranges
- update: archive ggbrain_legacy and remove cowplot dependency
- update: `add_images()` is now
  [`images()`](https://michaelhallquist.github.io/ggbrain/reference/images.md)
  for nonredundancy
- update: `add_slices()` is now
  [`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md)
  for nonredundancy
- update: renamed `outline_size` to just `size` in `geom_outline` for
  consistency with ggplot2 logic (e.g., `geom_contour`).
- update: removed `add_slice()` in favor of
  [`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md).
  If attributes such as `bg_color` are set by
  [`slices()`](https://michaelhallquist.github.io/ggbrain/reference/slices.md),
  these will be the same for each slice in the operation.
- bugfix: properly display `geom_outline` for continuous images

## ggbrain 0.7 (23Sep2022)

- feature: abstract `fill_holes`, `trim_threads`, and `remove_specks` to
  `ggbrain_layer` – exposed in `geom_brain` and `geom_outline`. This
  allows these modifications to be made for contrast layers.
- feature: fill_holes now supported in `geom_brain` and `geom_outline`
  objects. Uses flood fill algorithm to find interior holes, then uses
  nearest neighbor imputation, taking the mode for categorical images
  and mean for continuous images.
- feature: for annotations, q syntax now allows for quantiles above 1 or
  below 0, where 2 = 200% of max and -1 is -100% of min. This allows for
  annotations to be placed outside of image boundaries.
- feature: implement Rcpp-based flood fill algorithm for finding
  interior holes on slices. Used for fill_holes.
- feature: implement Rcpp-based pixel neighbor counting algorithm to
  clean up frayed edges of outlines and fills.
- feature: switch to Rcpp mat2df function instead of reshape2::melt for
  speed. Remove reshape2 dependency
- bugfix: when geom_raster is provided with alpha and
  na.value=‘transparent’, it draws semi-transparent squares. Switched to
  na.omit() when alpha \< 1.
- bugfix: ggbrain_slices still returns data for layers that are all NA
  so that layers are not dropped from range calculations.
- bugfix: do not add a ggbrain_layer to a plot if all of its values are
  NA. Adds all_na field.
- bugfix: properly handle ggbrain_images filter when an integer vector
  is provided
- bugfix: fix simple_subset for contrast_parser when there are no
  brackets in the expression
- bugfix: correct contrast_parser for conjunctions so that both numeric
  value and label are returned. Also now use := syntax for values.
- bugfix: fully remove assumption of “label” column in categorical
  layers, fixing calculation of unique values in each categorical layer
- bugfix: convert NAs to 0s within contrast parsing so that numeric
  logical comparisons always yield TRUE/FALSE and not NA.

## ggbrain 0.6 (9Aug2022)

- feature: for labeled images, clean_specks now counts specks by
  ROI/mask value
- feature: support filter expression in add_image() to filter (subset)
  the data for a given image. Useful for thresholding or for subsetting
  an atlas to retain only certain values.
- feature: montage() function to make adding many slices in a plane easy
- feature: support plot() on ggbrain() objects so that the ggbrain
  settings can be amended prior to the render and plot steps
- feature: support overall plot aesthetics including title, base_size,
  bg_color, and text_color. These are arguments to ggbrain()
- feature: set tiny values on each slice to NA to support transparency
  at image boundaries (e.g., in ‘dead space’ on a structural)
- feature: add_slice() function adds single slice and supports
  panel-specific aesthetics such as title and text_color
- feature: contrasts that are simple subsetting operation on a labeled
  image retain labels in the contrast data
- bugfix: correct accidental resetting of unified scale limits when a
  bisided scale was empty on one side
- bugfix: correct range_breaks() for empty data
- bugfix: pass through breaks to layers regardless of whether scale or
  breaks are set first
- bugfix: cleaning specks no longer fails when a slice is empty
- bugfix: refactor outlines so that empty slices do not generate
  completely filled layer

## ggbrain 0.5.1 (2Aug2022)

- abstract geom_brain and geom_outline to different R6 classes that
  inherit from ggbrain_layer
- support blur_edge to allow for blurred outlines that are less jagged
- support clean_specks = to remove regions of this size or smaller from
  slices
- support alpha transparency in geom_brain and geom_outline layers with
  `alpha=<number>` syntax
- support control of how outlines are grouped/calculated in labeled
  images using `geom_outline(mapping=aes(group=<label_col>))`
- bugfix: allow for empty annotations in overall plot

## ggbrain 0.5 (29Jul2022)

- Initial internal release of ggbrain package
