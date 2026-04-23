
<!-- README.md is generated from README.Rmd. Please edit that file. -->

# ggmosaicplot

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/ggmosaicplot)](https://CRAN.R-project.org/package=ggmosaicplot)
[![R-CMD-check](https://github.com/shanlong-who/ggmosaicplot/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/shanlong-who/ggmosaicplot/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Mosaic plots as a proper ggplot2 layer. `ggmosaicplot` renders the joint
distribution of multi-dimensional contingency tables inside the ggplot2
grammar — facets, scales, themes, and labels all work as you would
expect.

## Installation

From GitHub (CRAN submission pending):

``` r
# install.packages("remotes")
remotes::install_github("shanlong-who/ggmosaicplot")
```

## Example

``` r
library(ggmosaicplot)
library(ggplot2)

df <- as.data.frame(Titanic)
ggplot(df) +
  geom_mosaic(aes(x = product(Class, Sex),
                  weight = Freq, fill = Survived)) +
  scale_fill_manual(values = c(No = "grey70", Yes = "steelblue")) +
  theme_minimal() +
  labs(title = "Titanic survival by Class and Sex",
       x = NULL, y = NULL)
```

<img src="man/figures/README-example-1.png" alt="" width="100%" />

See the [Getting Started
vignette](https://shanlong-who.github.io/ggmosaicplot/articles/ggmosaicplot.html)
for the full tour, including the convenience `ggmosaic()` wrapper and
higher-dimensional partitions via `product()`.
