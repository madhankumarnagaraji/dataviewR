
<!-- README.md is generated from README.Rmd. Please edit that file -->

# dataviewR <img src="man/figures/logo.png" align="right" width="200" style="margin-left:50px;"/>

**An Interactive and Feature-Rich Data Viewer for R**

<!-- badges: start -->

[![pharmaverse](https://pharmaverse.org/shields/dataviewR.svg)](https://pharmaverse.org)
[![CRAN
status](https://www.r-pkg.org/badges/version/dataviewR)](https://CRAN.R-project.org/package=dataviewR)
[![CRAN RStudio mirror
downloads](https://cranlogs.r-pkg.org/badges/grand-total/dataviewR?color=blue)](https://r-pkg.org/pkg/dataviewR)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![DOI](https://img.shields.io/badge/DOI-10.32614/CRAN.package.dataviewR-blue.svg)](https://doi.org/10.32614/CRAN.package.dataviewR)
[![R-universe](https://madhankumarnagaraji.r-universe.dev/badges/dataviewR)](https://madhankumarnagaraji.r-universe.dev/dataviewR)
<!-- badges: end -->

`dataviewR` is a powerful Shiny-based interactive data viewer that
transforms the way you explore R data frames and tibbles. With its
intuitive interface and advanced features, it provides comprehensive
data exploration capabilities with automatic code generation for
reproducible workflows.

## ✨ Key Features

- **Interactive Data Exploration**: View any R `data.frame` or `tibble`
  or `data.table` in an elegant Shiny interface
- **Multi-Dataset Support** — View multiple datasets at once, e.g.,
  `dataviewer(iris, mtcars)`  
- **Advanced Filtering**: Apply `dplyr` compatible **Keep Rows**
  (`filter()`) and **Exclude Rows** (`filter_out()`) expressions
- **Interactive Filtering**: Enables column filtering through intuitive
  point-and-click controls, with built-in `NA` handling
- **Dynamic Column Selection**: Easily select and deselect columns with
  checkbox interface
- **Automatic Code Generation**: Generate reproducible `dplyr` code for
  all your data manipulations
- **Metadata Display**: Access detailed variable information and
  attributes
- **Import Panel**: Built-in data import functionality when no data is
  provided
- **Responsive Design**: Clean, modern interface that works across
  different screen sizes
- **Export Capabilities**: Save your filtered and selected data for
  further analysis

## 🌟 Ecosystem & Community

- **pharmaverse Ecosystem**: `dataviewR` is part of the growing
  [pharmaverse](https://pharmaverse.org) open-source clinical reporting
  ecosystem — read the introductory post, [Meet dataviewR: The View()
  You Always
  Wanted](https://pharmaverse.github.io/blog/posts/2026-03-29-meet-dataviewr-the/meet-dataviewr-the-view-you-always-wanted.html).
- **Featured at R/Pharma 2026**: Presented at the 2026 R/Pharma
  Conference (APAC Connect) — watch [Explore better with dataviewR: The
  Next Step Beyond View()](https://www.youtube.com/watch?v=TBTwtuaTqLg).

------------------------------------------------------------------------

Below is a complete tutorial about the package and its key features as
explained above

## 📦 Installation

Install the stable release from CRAN:

``` r
install.packages("dataviewR")
```

Or the latest development version from GitHub:

``` r
# install.packages("devtools")
devtools::install_github("madhankumarnagaraji/dataviewR")
```

Or from R-universe (binary builds available):

``` r
install.packages("dataviewR", 
                 repos = c("https://madhankumarnagaraji.r-universe.dev", 
                          "https://cloud.r-project.org"))
```

------------------------------------------------------------------------

## 🚀 Quick Start

``` r
library(dataviewR)

# Launch with a dataset
dataviewer(iris) # Opens the dataset in RStudio Viewer pane or default web browser

# View multiple datasets at once
dataviewer(iris, mtcars)

# or launch without data to use the import panel (foreground mode - console will be busy)
dataviewer() 
```

## Learn More

- [Get Started
  Guide](https://madhankumarnagaraji.github.io/dataviewR/articles/Introduction-to-dataviewR.html)
  — Introduction and Overview  
- [User
  Articles](https://madhankumarnagaraji.github.io/dataviewR/articles/index.html)
  — Feature demos and Tutorials  
- [Reference
  Documentation](https://madhankumarnagaraji.github.io/dataviewR/reference/index.html)

## Contributing & Support

We welcome contributions, ideas, and issue reports!  
Visit the [GitHub
repository](https://github.com/madhankumarnagaraji/dataviewR)  
or open an [issue
here](https://github.com/madhankumarnagaraji/dataviewR/issues).

## Acknowledgement

We sincerely thank the authors and maintainers of the `DT`, `shiny`,
`dplyr`, `datamods`, `testthat`, `forcats`, `purrr`, `stringr`, `callr`,
`rstudioapi`, `shinyjs`, `shinyWidgets`, `labelled`, `htmlwidgets`,
`tibble`, `writexl`, `tidyselect` packages and DataTables JavaScript
library, their work made this package possible.

## License

This package is licensed under the [MIT
License](https://madhankumarnagaraji.github.io/dataviewR/LICENSE-text.html).

*Making R data exploration more interactive and intuitive.* ✨
