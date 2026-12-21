# Changelog

## dataviewR 1.2.0

### 🔧 Updates

- Added **Keep Rows**
  ([`dplyr::filter()`](https://dplyr.tidyverse.org/reference/filter.html))
  and **Exclude Rows**
  ([`dplyr::filter_out()`](https://dplyr.tidyverse.org/reference/filter.html))
  filter text boxes with attached inline labels that highlight in blue
  when a validated filter is active, along with **Apply Filters** and
  **Clear Filters** buttons (deleting all text in either box also clears
  that filter immediately).

- Added an **Interactive Filtering** modal (`shinyWidgets`) for
  point-and-click filtering across numeric (`numericRangeInput`),
  categorical (`virtualSelectInput`), logical (`checkboxGroupInput`),
  and Date (`dateRangeInput`) columns:

  - Displays variable data-type icons consistent with the **Attribute
    Info** table.
  - Includes an **Include NA values** checkbox (checked by default) for
    columns with missing values.
  - Persists selected variables, widget values, and `NA` toggles when
    reopening the modal, with a **Clear All** button inside the modal.
  - Safely handles all-`NA` numeric/Date columns and displays an
    informational notice for unsupported `POSIXct`/`POSIXt` columns.
  - Combines with **Keep Rows** and **Exclude Rows** in sequence and
    reflects all active filters in **Generate R Code**.

- Replaced the **“Refresh the Data”** button with a **“Reset All”**
  button to clear text filters, interactive filters, column selections,
  and DataTables inline quick-filters, global search, and sorting in a
  single click.

- Added a code icon to the **Generate R Code** button.

- Added `shinyWidgets` to `Imports` and updated the minimum `dplyr`
  version requirement to `1.2.0` for
  [`dplyr::filter_out()`](https://dplyr.tidyverse.org/reference/filter.html).

### 🐛 Bug Fixes

- Added strict pre-evaluation type-mismatch validation and `dplyr`
  runtime validation for **Keep Rows** and **Exclude Rows** expressions,
  preventing silent zero-row coercion and ensuring invalid syntax, type
  mismatches, unknown column names, or non-logical expressions display
  clear error notifications, clear active filter state, and remove the
  blue label highlight.

- Fixed special-character handling in Interactive Filtering categorical
  selections (such as `<`, `>`, `&`, and quotes, e.g., `"<2.2204"`) so
  values are preserved verbatim without HTML entity escaping in both
  filtering and generated R code.

- Added numeric range validation in Interactive Filtering to reject
  out-of-bounds and inverted (`min > max`) ranges while keeping the
  previously applied valid filter intact.

### 📝 Documentation

- Added a new **Interactive Filtering** vignette
  (`vignettes/Interactive-Filtering.Rmd`) and added it to
  `_pkgdown.yml`.

- Added a note in `README` highlighting `dataviewR`’s inclusion in the
  `pharmaverse` ecosystem and its feature at **R/Pharma 2026**, and
  updated Key Features, Learn More and Acknowledgements sections.

- Updated all existing vignettes (`Introduction-to-dataviewR`,
  `Filtering-Expressions`, `Multiple-Datasets`, `adam-clinical-dataset`,
  and `Exporting-and-Reproducibility`) to align with **Keep Rows** /
  **Exclude Rows**, **Interactive Filtering**, **Reset All**, and full
  filtered CSV/Excel exports.

- Expanded `testthat` and `shinytest2` test coverage for
  [`filter_out()`](https://dplyr.tidyverse.org/reference/filter.html),
  Interactive Filtering, strict type/runtime filter validation, and
  **Reset All**.

## dataviewR 1.1.0

CRAN release: 2026-04-06

### 🔧 Updates

- Added pharmaverse badge in the README file as dataviewR is now a part
  of the pharmaverse set of packages.

- Now, the missing values will be shown as for character/factor
  variables and NA for all other datatypes. Also, updated the
  documentation vignettes for the same.

- select() function with all variables will not appear in the generated
  R code when all variables (columns) of a dataset are selected.

- Updated the Generated R code non-editable for the user.

- Added writexl package in the DESCRIPTION file.

- Added Total columns, Filtered rows, Selected columns counts next to
  Total rows for easy accessibility to the users.

- Increased the number of rows of the dataviewer to 500 from 10.

- In the Attribute Info table,

  - Updated the icons of integer, double and character variables.
  - Added icons for new datatypes/classes such as factor, logical, time
    and difftime (duration).
  - Added a space between the icon and the variable name.
  - Increased the size of the icons.

### 🐛 Bug Fixes

- Now, the logical values are coming in uppercase in the dataviewer.
  Earlier, because of the Javascript DT package, it was shown in
  lowercase.

- Added separate Download buttons for CSV and Excel files as the
  download button from the {DT} package is not working properly.

### 📝 Documentation

- Added writexl::write_xlsx() in the roxygen2 comments dataviewer.R file

- Updated the images and videos of the updated UI in the vignettes.

- Added “data.table” object in addition to “data.frame” and “tibble”
  objects.

- In the DESCRIPTION file, updated the minimum {shiny} version to 1.11.1
  and added “data.table” in the package description.

## dataviewR 1.0.1

CRAN release: 2026-01-16

### 🐛 Bug Fixes

- Fixed “Connection refused” errors on RStudio Server/Cloud by
  implementing smart background polling.
- Fixed a race condition where the “Clear” button occasionally failed to
  reset the data filter.
- Improved stability of background process management.

## dataviewR 1.0.0

CRAN release: 2026-01-10

### 🔧 Updates

- Added **Multi-dataset support** to the
  [`dataviewer()`](https:/madhankumarnagaraji.github.io/dataviewR/main/reference/dataviewer.md)
  function: users can now pass a list of datasets
  ([\#22](https://github.com/madhankumarnagaraji/dataviewR/issues/22)).
- Implemented **background processing** using the `callr` package. The
  [`dataviewer()`](https:/madhankumarnagaraji.github.io/dataviewR/main/reference/dataviewer.md)
  application now opens without blocking the R console
  ([\#22](https://github.com/madhankumarnagaraji/dataviewR/issues/22)).
- Added new functions to manage the background processes:
  [`list_dataviewers()`](https:/madhankumarnagaraji.github.io/dataviewR/main/reference/list_dataviewers.md),
  [`stop_dataviewer()`](https:/madhankumarnagaraji.github.io/dataviewR/main/reference/stop_dataviewer.md),
  and
  [`stop_all_dataviewers()`](https:/madhankumarnagaraji.github.io/dataviewR/main/reference/stop_all_dataviewers.md)
  ([\#26](https://github.com/madhankumarnagaraji/dataviewR/issues/26)).
- Optimized the viewing layout with a compact design for a better user
  experience
  ([\#22](https://github.com/madhankumarnagaraji/dataviewR/issues/22)).
- Added a pop-up option to the Attribute Info table
  ([\#22](https://github.com/madhankumarnagaraji/dataviewR/issues/22)).
- Updated the `README.md` and added new vignettes (“Introduction to
  dataviewR”, “Using Filter and Expressions”, “Exploring Multiple
  Datasets”, “Working with Clinical Datasets”, “Exporting data and
  Wrapping Up the Session”)
  ([\#10](https://github.com/madhankumarnagaraji/dataviewR/issues/10)).
- Created the package website via GitHub Pages
  ([\#17](https://github.com/madhankumarnagaraji/dataviewR/issues/17)).

### 🐛 Bug Fixes

- Fixed variable name handling in generated R code to support both
  conventional and non-conventional (e.g., with spaces) names
  ([\#22](https://github.com/madhankumarnagaraji/dataviewR/issues/22)).
- Minor bug fixes to improve stability and performance.

### 📝 Documentation

- Added new authors and the GitHub Pages URL to the `DESCRIPTION` file.

## dataviewR 0.1.1

CRAN release: 2025-07-21

### 🔧 Updates

- Updated the GitHub repository link in the DESCRIPTION file.
- Updated the README file with more details.
- Increased the package version number to 0.1.1.
- Updated the name of the dataset in the generated R code.

### 🐛 Bug Fixes

- Minor bug fixes to improve stability and performance.

### 📝 Documentation

- Added a `NEWS.md` file to track package changes.

## dataviewR 0.1.0

CRAN release: 2025-06-14

- Initial release
