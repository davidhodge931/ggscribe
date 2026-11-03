# ggscribe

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

![](reference/figures/README-example-1-1.png)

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

|  |  |  |  |  |  |
|:--:|:--:|:--:|:--:|:--:|:--:|
| [![ggblanket](https://raw.githubusercontent.com/davidhodge931/ggblanket/main/man/figures/logo.svg)](https://davidhodge931.github.io/ggblanket/) | [![ggrefine](https://raw.githubusercontent.com/davidhodge931/ggrefine/main/man/figures/logo.svg)](https://davidhodge931.github.io/ggrefine/) | [![ggscribe](https://raw.githubusercontent.com/davidhodge931/ggscribe/main/man/figures/logo.svg)](https://davidhodge931.github.io/ggscribe/) | [![ggwidth](https://raw.githubusercontent.com/davidhodge931/ggwidth/main/man/figures/logo.svg)](https://davidhodge931.github.io/ggwidth/) | [![blends](https://raw.githubusercontent.com/davidhodge931/blends/main/man/figures/logo.svg)](https://davidhodge931.github.io/blends/) | [![jumble](https://raw.githubusercontent.com/davidhodge931/jumble/main/man/figures/logo.svg)](https://davidhodge931.github.io/jumble/) |
