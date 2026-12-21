# Using Filter and Expressions

## Filtering & Expressions in dataviewR

`dataviewR` supports expression-based filtering through two dedicated
**`dplyr` compatible** text boxes under **Filters**:

- **Keep Rows** — evaluates expressions using
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
  to retain matching rows.
- **Exclude Rows** — evaluates expressions using
  [`dplyr::filter_out()`](https://dplyr.tidyverse.org/reference/filter.html)
  to exclude matching rows.

You can use either box on its own, combine both together, or pair them
with the point-and-click **Interactive Filtering** while keeping the
logic clean and reproducible.

------------------------------------------------------------------------

### 1. Launch dataviewR with a dataset

``` r

library(dataviewR)

dataviewer(iris)
```

Once the app opens, you’ll see the **Keep Rows** and **Exclude Rows**
text boxes where you can type any valid `dplyr` condition.

### 2. Filtering with Expressions

You can write any valid filtering condition that you would normally pass
to `dplyr::filter(...)` to retain matching rows or
`dplyr::filter_out(...)` to exclude them.

Basic comparisons

``` r

Sepal.Length > 5
```

Multiple conditions

``` r

Sepal.Length > 5 & Species == "virginica"
```

Using `%in%`

``` r

Species %in% c("setosa", "virginica")
```

Finding missing values

``` r

is.na(Petal.Width)
```

String matching

``` r

grepl("^s", Species)
```

When you click **Apply Filters**, both expressions are evaluated and the
dataset updates immediately.

A text box turns **blue** only when its filter condition is valid,
active, and applied. Otherwise, the filter is not applied. Invalid
expressions trigger a user-friendly error notification.

### 3. Applying, clearing, or resetting filters

- **Apply Filters** → checks and applies the **Keep Rows** and **Exclude
  Rows** expressions.
- **Clear Filters** → clears both text filter boxes.
- **Reset All** → resets text filters, interactive filters, and column
  selections, restoring the viewer to its initial state.

### 4. How filtering affects the generated R code

Whenever you apply filters or select a subset of columns, click
**Generate R Code** to view and copy the corresponding reproducible R
code.

``` r

# Generated R Code
library(dplyr)
iris |>
  filter(Sepal.Length > 5) |>
  filter_out(Species == "setosa") |>
  select(Sepal.Length, Sepal.Width, Species)
```

Filtering always appears before column selection in the generated R
code.

### 5. Tips for Writing Expressions

- Use `&` instead of `&&` (and `|` instead of `||`)
- Use `%in%` for selecting multiple values
- Variable names are case-sensitive
- Match comparison values to each column’s data type (numeric values for
  numeric columns, quoted strings for character/factor columns)
- Treat **Keep Rows** like
  [`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html)
  and **Exclude Rows** like
  [`dplyr::filter_out()`](https://dplyr.tidyverse.org/reference/filter.html)
- Use functions from any installed package by referencing them with the
  `::` operator on the relevant column(s). For example:
  `stringi::stri_detect_regex(Species,"setosa")`.
- If something fails, try running your expression directly in the R
  console first

### 6. Note on Quick Filter and Quick Search

The quick filter box (placed below the variable name) helps you quickly
browse values within a column. For character/factor variable(s), it
shows the distinct values of the variable(s) including the **\<NA\>**
values. For numeric variable(s), it shows an interactive draggable
slider with minimum and maximum values.

The quick search box allows you to quickly check whether a value exists
in the dataset. It searches only within variable values, not variable
names/attributes.

Quick filters and quick search update the **Filtered rows** counter
displayed above the table, but they do **not** appear in **Generated R
Code** and do **not** affect **Download CSV** / **Download Excel**
exports (which reflect **Keep Rows**, **Exclude Rows**, **Interactive
Filtering**, and column selection).

### Summary

In this article, you learned:  
- `dataviewR` supports both **Keep Rows**
([`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html))
and **Exclude Rows**
([`dplyr::filter_out()`](https://dplyr.tidyverse.org/reference/filter.html))
expression filtering  
- Expressions must be valid and compatible with `dplyr`  
- Exported code reflects your active filters and column selections  
- Quick filters help browsing in the dataset without altering generated
R code  

Expression filtering gives users full flexibility and keeps the workflow
reproducible.

### Next Article

Continue with: [Interactive
Filtering](https://madhankumarnagaraji.github.io/dataviewR/articles/Interactive-Filtering.md)
