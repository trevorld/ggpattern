test_that("`geom_violin_pattern()` works as expected", {
    skip_on_ci()
    skip_on_cran()
    skip_if_not_installed("vdiffr")
    library("vdiffr")

    expect_doppelganger("violin", {
        ggplot(mtcars, aes(as.factor(cyl), mpg)) +
          geom_violin_pattern(aes(pattern = as.factor(cyl))) +
          theme_bw(18) +
          labs(title = "ggpattern::geom_violin_pattern()") +
          theme(
            legend.key.size  = unit(2, 'cm')
          ) +
          coord_fixed(1/15)
    })
})

test_that("deprecated `draw_quantiles` is passed on to the stat (#188)", {
    lifecycle::expect_deprecated(
        l <- geom_violin_pattern(draw_quantiles = 0.5)
    )
    expect_identical(l$stat_params$quantiles, 0.5)
    expect_identical(l$geom_params$quantile_gp$linetype, 1)

    # stats that don't accept `quantiles` don't get it
    expect_warning(
        lifecycle::expect_deprecated(
            l <- geom_violin_pattern(draw_quantiles = 0.5, stat = "identity")
        ),
        "Ignoring unknown parameters"
    )
    expect_null(l$stat_params$quantiles)
})
