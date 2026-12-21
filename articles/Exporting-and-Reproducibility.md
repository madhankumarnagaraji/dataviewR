# Exporting data and Wrapping Up the Session

## 1. Exporting & Reproducing the data to work further

`dataviewR` allows you to export your filtered dataset, copy rows to the
clipboard, and generate reproducible `R` code for further analysis,
model building, or visualization.

- **Download CSV / Download Excel:** Download the data in either `.csv`
  or `.xlsx` format using the available download options.
- **Copy:** Use the Copy option to copy the data currently visible on
  the page. Note that only the rows displayed on the current page are
  copied.
- **Generate R Code:** Generates reproducible `R` code reflecting the
  applied filters and column selections for further analysis.

`dataviewR` uses the `callr` package to run the shiny application in a
background process. To manage and retrieve information about active
`dataviewR` sessions, the following helper functions are available.

- `list_dataviewers` → Lists all active `dataviewR` sessions.
- `stop_dataviewer` → To stop a specific or recent `dataviewR` session.
- `stop_all_dataviewers` → To stop all active `dataviewR` sessions.

## 2. To know the session information

`list_dataviewers` provides information about the active sessions.

``` r

list_dataviewers()
```

``` text
Active background dataviewer processes:
=======================================

ID: dv_11
  Status: RUNNING
  Data: iris, mtcars
  Port: 5281
  Started: 2025-11-30 18:51:49
```

## 3. To stop `dataviewR` session(s)

To stop a recent dataviewR session user can simply use `stop_dataviewer`
function as by default it stops the recent active session.

``` r

stop_dataviewer()
```

To stop a specific or recent dataviewR session, user can use
`stop_dataviewer` by providing the id of the session.

``` r

id <- dataviewer(mtcars, iris)
stop_dataviewer(id = id)
```

the above code stops the session mentioned in id argument.

To stop all active sessions user needs to use `stop_all_dataviewers`

``` r

stop_all_dataviewers()
```
