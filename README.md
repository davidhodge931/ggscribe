
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ggscribe <a href="https://davidhodge931.github.io/ggscribe/"><img src="man/figures/logo.png" align="right" height="139" alt="ggscribe website" /></a>

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/ggscribe)](https://CRAN.R-project.org/package=ggscribe)
<!-- badges: end -->

The objective of ggscribe is to provide annotation helper functions for
publication-quality ‘ggplot2’ visualisation.

Note:

- Use the secondary axis, subtitle, or axis titles to adjust space.
- `annotate_axis_*` functions placed outside the panel require
  `clip = "off"` in the coord space.

## Examples

``` r
library(ggplot2)
library(ggrefine)
library(ggscribe)

set_theme(
  ggrefine::theme_lights() +
  theme(
    panel.widths = rep(unit(75, "mm"), 2),
    panel.heights = rep(unit(50, "mm"), 2)
  )
)

mtcars |>
  ggplot() +
  aes(x = wt, y = mpg, colour = as.factor(gear), fill = as.factor(gear)) +
  scale_colour_blend_discrete() +
  #reference lines and background
  annotate_reference_line(xintercept = 2.4) +
  annotate_reference_line(yintercept = 12)  +
  annotate_panel_shade(
    xmin = 4,
    xmax = 5,
  ) +
  #geom
  geom_point() +
  #clip = "off" is generally required for annotate_* functions
  coord_cartesian(clip = "off") +
  #top axis
  scale_x_continuous(
    sec.axis = sec_axis_text(
      breaks = c(mean(c(4, 5))),
      labels = c("Range"),
      guide = guide_sec_axis_text(
        angle = 90,
      )
    )
  ) +
  annotate_axis_bracket(
    yintercept = I(1),
    breaks = c(4, 5),
  ) +
  annotate_axis_text(
    yintercept = I(1),
    breaks = c(2.4),
    labels = c("Threshold"),
  ) +
  #right axis
  annotate_axis_text(
    xintercept = I(1),
    breaks = 12,
    labels = "Threshold",
  ) +
  #bottom axis
  annotate_axis_ticks(
    yintercept = I(0),
    breaks = 3.8,
    length = rel(-5),
  ) +
  annotate_axis_text(
    yintercept = I(0),
    breaks = 3.8,
    labels = "Threshold",
    length = rel(-5),
  ) +
  labs(x = "\nWeight") +
  #annotations fit plot
  theme(plot.background = element_rect(colour = "grey92"))
```

<img src="man/figures/README-example-1-1.png" alt="" width="100%" />

## Installation

Install from CRAN, or the development version from
[GitHub](https://github.com/davidhodge931/ggscribe).

``` r
install.packages("ggscribe")
pak::pak("davidhodge931/ggscribe")
```

## Other packages

This package is part of a group of related packages built to extend
[ggplot2](https://ggplot2.tidyverse.org).

<table>

<tr>

<td align="center">

<a href="https://davidhodge931.github.io/ggblanket/"><img src="https://raw.githubusercontent.com/davidhodge931/ggblanket/main/man/figures/logo.svg" width="120" alt="ggblanket"/></a>
</td>

<td align="center">

<a href="https://davidhodge931.github.io/ggrefine/"><img src="https://raw.githubusercontent.com/davidhodge931/ggrefine/main/man/figures/logo.svg" width="120" alt="ggrefine"/></a>
</td>

<td align="center">

<a href="https://davidhodge931.github.io/ggscribe/"><img src="https://raw.githubusercontent.com/davidhodge931/ggscribe/main/man/figures/logo.svg" width="120" alt="ggscribe"/></a>
</td>

<td align="center">

<a href="https://davidhodge931.github.io/ggwidth/"><img src="https://raw.githubusercontent.com/davidhodge931/ggwidth/main/man/figures/logo.svg" width="120" alt="ggwidth"/></a>
</td>

<td align="center">

<a href="https://davidhodge931.github.io/blends/"><img src="https://raw.githubusercontent.com/davidhodge931/blends/main/man/figures/logo.svg" width="120" alt="blends"/></a>
</td>

<td align="center">

<a href="https://davidhodge931.github.io/jumble/"><img src="https://raw.githubusercontent.com/davidhodge931/jumble/main/man/figures/logo.svg" width="120" alt="jumble"/></a>
</td>

</tr>

</table>
