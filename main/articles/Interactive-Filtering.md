# Interactive Filtering

## Interactive Filtering in dataviewR

In addition to writing expressions in **Keep Rows** and **Exclude
Rows**, `dataviewR` provides an **Interactive Filtering** feature for
point-and-click filtering. Every condition created interactively is
converted into clean, reproducible
[`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
code.

------------------------------------------------------------------------

### 1. Opening Interactive Filtering

Launch `dataviewR` with any dataset and click **Interactive Filtering**
in the top toolbar:

``` r
library(dataviewR)

dataviewer(mtcars)
```

1.  Use the **Select variables to filter** picker (with live search,
    **Select All**, and **Deselect All**) to choose one or more columns.
2.  A type-specific filter widget is built for each selected variable,
    prefixed by the data-type icon.
3.  Adjust your selections and click **Submit** to apply the filter.

Hover to watch how dataviewR helps you interactively filter a dataset
and generate reproducible code.

When at least one interactive condition is active, the **Interactive
Filtering** toolbar button highlights in **blue** with a checkmark
(`✓`).

### 2. Supported Variable Types & Filter Widgets

| Variable Type | Filter Widget |
|:---|:---|
| Numeric / Integer | Numeric range input |
| Character / Factor | Searchable multi-select dropdown |
| Logical | Inline checkboxes (`TRUE` / `FALSE`) |
| Date | Date range picker |
| Time | Searchable multi-select dropdown |
| Datetime (`POSIXct` / `POSIXt`) | Not Available. Displays a notice advising users to filter datetime columns via the **Filter** text boxes. |

#### Filtering columns containing only `NA` values

If a selected column contains only missing values (common in clinical
ADaM/SDTM datasets), then the widget displays **“All values are NA”**.

![interactive filtering showing all NA values
column](figures/only_na_values.png)

### 3. Handling Missing Values

Whenever a selected column contains at least one `NA` value, an
**Include NA values** checkbox appears beneath its filter widget and is
checked by default.

![interactive filtering showing the NA
checkbox](figures/handling_missing.png)

### 4. Applying & clearing filters

- **Submit** → Applies the filters for the selected columns.
- **Clear All** → Clears all interactive column selections, resets
  stored widget states, and removes the active interactive filter.

### 5. How interactive filtering affects the generated R code

Interactive filters are stacked alongside **Keep Rows** and **Exclude
Rows**. All three layers are applied and reflected automatically in
**Generate R Code**:

``` r
# Generated R Code
library(dplyr)
mtcars |>
  filter(mpg > 15) |>
  filter_out(cyl == 8) |>
  filter(gear >= 4 & gear <= 5) |>
  select(mpg, cyl, gear)
```

### Summary

In this article, you learned:  
- How to filter numeric, categorical, logical, and Date columns through
**Interactive Filtering**  
- How **Include NA values** defaults to checked so untouched columns
retain missing values  
- How all-`NA` columns, and unsupported datetime (`POSIXct`) columns are
handled  
- How interactive filters work with **Keep Rows** and **Exclude Rows**,
and contribute to **Generate R Code**  

### Next Article

Continue with: [Exploring Multiple
Datasets](https:/madhankumarnagaraji.github.io/dataviewR/main/articles/Multiple-Datasets.md)
