legend_fixture <- function(signed = FALSE, ...) {
  values <- if (signed) c(-4, -2, 1, 3, -3, -1, 2, 4) else 1:8
  img <- RNifti::asNifti(array(values, c(2, 2, 2)))
  ggbrain() + images(list(stat = img)) + slices(c("k=1", "k=2")) + geom_brain("stat", ...)
}

panel_has_legend <- function(panel) {
  gt <- ggplot2::ggplotGrob(panel)
  boxes <- gt$grobs[grepl("^guide-box", gt$layout$name)]
  any(vapply(boxes, inherits, logical(1), what = "gtable"))
}

collected_count <- function(gt) {
  box <- gt$grobs[[which(gt$layout$name == "guide-box")]]
  sum(box$layout$name == "guides")
}

test_that("only repeated collected colour bars skip assembly, scoped to one draw", {
  skip_if_not_installed("ggplot2", "4.0.0")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (signed in c(FALSE, TRUE)) {
    p <- render(legend_fixture(signed))
    prepared <- collect_panel_guides(p)
    expect_true(panel_has_legend(prepared[[1]]))
    expect_false(panel_has_legend(prepared[[2]]))
    expect_true(panel_has_legend(p[[2]]))
    n <- if (signed) 2L else 1L
    expect_equal(collected_count(plot(p)), n)
    expect_equal(collected_count(plot(p)), n)
    expect_identical(ggplot2::last_plot(), p)
  }
})

test_that("per-slice scale ranges and post-render legend edits are preserved", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  local <- render(legend_fixture(unify_scales = FALSE))
  p <- render(legend_fixture())
  styled <- p
  styled[[1]] <- styled[[1]] + ggplot2::theme(legend.text = ggplot2::element_text(colour = "red"))
  reversed <- p
  reversed[[1]] <- reversed[[1]] + ggplot2::guides(fill = ggplot2::guide_colourbar(reverse = TRUE))

  for (fig in list(local, styled, reversed)) {
    reference <- patchwork::patchworkGrob(fig)
    expect_equal(collected_count(reference), 2L)
    expect_equal(collected_count(plot(fig)), collected_count(reference))
  }
  expect_equal(collected_count(plot(p)), 1L)
})

test_that("uncollected, nested and hidden guides retain ordinary drawing", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  for (mode in c("keep", "auto")) {
    p <- render(legend_fixture(), guides = mode)
    expect_identical(collect_panel_guides(p), p)
  }
  nested <- render(legend_fixture())
  child <- render(legend_fixture(), guides = "keep")
  nested[[1]] <- child
  expect_identical(collect_panel_guides(nested)[[1]], child)
  expect_equal(collected_count(plot(nested)), 1L)

  hidden <- render(legend_fixture(show_legend = FALSE))
  expect_false("guide-box" %in% plot(hidden)$layout$name)
  first_hidden <- render(legend_fixture())
  first_hidden[[1]] <- first_hidden[[1]] + ggplot2::theme(legend.position = "none")
  expect_equal(collected_count(plot(first_hidden)), 1L)
})

test_that("custom colour bars and key legends are still built for every slice", {
  skip_if_not_installed("ggplot2", "4.0.0")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  custom <- ggplot2::ggproto(NULL, ggplot2::guide_colourbar())
  for (guide in list(custom, ggplot2::guide_legend())) {
    scale <- ggplot2::scale_fill_gradient(guide = guide)
    prepared <- collect_panel_guides(render(legend_fixture(fill_scale = scale)))
    expect_true(panel_has_legend(prepared[[1]]))
    expect_true(panel_has_legend(prepared[[2]]))
  }
})

test_that("matching breaks and limits with different palettes keep both colour bars", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  p <- render(legend_fixture())
  suppressMessages(p[[1]] <- p[[1]] + ggplot2::scale_fill_gradient(
    name = "stat", limits = c(1, 8), low = "white", high = "purple"
  ))
  expect_equal(collected_count(plot(p)), 2L)
})

test_that("draw-only guide wrapping preserves draw hooks without overriding assemble", {
  p <- render(legend_fixture())
  wrapped <- collecting_guides(p[[1]]$guides, function(...) FALSE, skip_assemble = FALSE)
  expect_true("draw" %in% ls(wrapped, all.names = TRUE))
  expect_false("assemble" %in% ls(wrapped, all.names = TRUE))
})
