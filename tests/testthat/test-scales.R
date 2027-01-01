test_that("scale errors work as expected", {
    expect_error(scale_pattern_linetype_continuous())
    expect_error(
        scale_values(scale_pattern_shape_continuous(), "pattern_shape", 1:3),
        "scale_pattern_shape_continuous.*needs a palette"
    )
    expect_error(
        scale_values(scale_pattern_shape_binned(), "pattern_shape", 1:3),
        "scale_pattern_shape_binned.*needs a palette"
    )
})

test_that("scale warns work as expected", {
    expect_warning(scale_pattern_alpha_discrete())
})

test_that("numeric pattern shapes use an ordered palette", {
    choices <- c("convex3", "convex4", "convex5")
    scale <- scale_pattern_shape_continuous(choices = choices)
    expect_equal(scale_values(scale, "pattern_shape", c(0, 0.3, 0.4, 0.7, 1, NA)),
                 c(choices[c(1, 1, 2, 3, 3)], NA))

    scale <- scale_pattern_shape_binned(choices = choices, breaks = c(1, 2))
    expect_equal(scale_values(scale, "pattern_shape", c(0, 1, 2, 10, NA)),
                 c(choices[c(1, 1, 2, 3)], NA))
})

test_that("explicit palettes take precedence over choices and theme defaults", {
    theme <- ggplot2::theme(palette.pattern_shape.continuous = function(x) {
        ifelse(x < 0.5, "convex3", "convex4")
    })
    expect_equal(scale_values(NULL, "pattern_shape", c(0, 1), theme),
                 c("convex3", "convex4"))
    expect_equal(
        scale_values(scale_pattern_shape_binned(breaks = 0.5), "pattern_shape", c(0, 1), theme),
        c("convex3", "convex4")
    )

    palette <- function(x) rep("convex6", length(x))
    scale <- scale_pattern_shape_continuous(choices = c("convex4", "convex5"), palette = palette)
    expect_equal(scale_values(scale, "pattern_shape", c(0, 1), theme),
                 rep("convex6", 2))

    scale <- scale_pattern_shape_binned(breaks = 0.5, palette = palette)
    expect_equal(scale_values(scale, "pattern_shape", c(0, 1), theme),
                 rep("convex6", 2))
})

test_that("ordinal pattern shapes accept ordered shape palettes", {
    values <- ordered(c("low", "middle", "high"), levels = c("low", "middle", "high"))
    palette <- c("convex3", "convex4", "convex5")
    scale <- scale_pattern_shape_ordinal(palette = palette)
    expect_warning(mapped <- scale_values(scale, "pattern_shape", values), NA)
    expect_equal(mapped, palette)
})

test_that("scales work as expected", {
    skip_on_ci()
    skip_on_cran()
    skip_if_not_installed("vdiffr")
    library("vdiffr")

    df <- data.frame(trt = c("a", "b", "c"),
                     outcome = c(2.3, 1.9, 3.2))
    gg <- ggplot(df, aes(trt, outcome)) + theme_bw()

    expect_doppelganger("fill_brewer_fill2_grey", {
        gg + geom_col_pattern(aes(pattern_fill=trt, pattern_fill2=trt, pattern_colour=trt),
                              fill = NA, colour='black', pattern='crosshatch') +
            scale_pattern_fill_brewer() +
            scale_pattern_fill2_grey() +
            scale_pattern_colour_brewer()
    })

    expect_doppelganger("fill2_brewer_fill_grey", {
        gg + geom_col_pattern(aes(pattern_fill=trt, pattern_fill2=trt, pattern_colour=trt),
                              fill = NA, colour='black', pattern='crosshatch') +
            scale_pattern_fill2_brewer() +
            scale_pattern_fill_grey() +
            scale_pattern_colour_grey()
    })

    expect_doppelganger("viridis_d", {
        gg + geom_col_pattern(aes(pattern_fill=trt, pattern_fill2=trt, pattern_colour=trt),
                              fill = NA, colour='black', pattern='crosshatch') +
            scale_pattern_fill2_viridis_d() +
            scale_pattern_fill_viridis_d() +
            scale_pattern_colour_viridis_d()
    })

    expect_doppelganger("shape", {
        gg + geom_col_pattern(aes(pattern_linetype=trt, pattern_shape=trt, pattern_colour=trt),
                              fill=NA, pattern='pch', pattern_density=0.5) +
            scale_pattern_colour_brewer() +
            scale_pattern_linetype() +
            scale_pattern_shape()
    })

    expect_doppelganger("missing-pattern", function() {
        df <- data.frame(x = c(1, 2, 3), y = c(1, 2, NA), fill = c("A", "B", NA))
        gg <- ggplot(df, aes(x, y, fill = fill, pattern = fill)) +
            geom_col_pattern(position = 'identity') +
            theme_bw()
        suppressWarnings(plot(gg))
    })
})
