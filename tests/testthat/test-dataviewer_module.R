library(testthat)
library(shiny)
library(dplyr)
library(labelled) # Ensure this is loaded for the metadata test

test_that("Module: Data loading and initialization", {
  # Mock data
  test_data <- mtcars
  test_data$cyl <- as.factor(test_data$cyl)

  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(test_data),
    dataset_name = reactive("mtcars")
  ), {
    # Simulate initialization inputs
    session$setInputs(columns = names(test_data))

    # Check if total rows are calculated correctly
    expect_equal(output$totalrows, format(nrow(test_data), big.mark = ","))

    # Check if total columns output matches dataset column count
    expect_equal(output$totalcols, format(ncol(test_data), big.mark = ","))

    # Check if columns matches the input we set
    expect_equal(sort(input$columns), sort(names(test_data)))
  })
})

test_that("Module: Filtering Logic", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    # Initialize inputs (submit = 0, clear = 0 mirrors initial actionButton state)
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # Set a keep-rows filter and trigger submit
    session$setInputs(filter = "cyl == 4")
    session$setInputs(submit = 1)

    # Verify the internal filtered dataframe (combined_filter_df)
    filtered_res <- combined_filter_df()
    expect_equal(nrow(filtered_res), 11)
    expect_true(all(filtered_res$cyl == 4))

    # Test Clear
    session$setInputs(clear = 1)
    session$setInputs(filter = "", filter_out = "") # Simulate browser clearing inputs

    expect_equal(nrow(combined_filter_df()), 32) # Should reset to full data
    expect_equal(input$filter, "")
  })
})

test_that("Module: Filter Out Logic", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    # Initialize inputs
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # Exclude rows using filter_out only
    session$setInputs(filter_out = "cyl == 4")
    session$setInputs(submit = 1)

    filtered_res <- combined_filter_df()
    expect_equal(nrow(filtered_res), 21)
    expect_false(any(filtered_res$cyl == 4))
    # filter_out is rendered as filter(!(...)) in generated code
    expect_match(generated_code(), "filter_out\\(cyl == 4\\)")
    expect_false(grepl("^\\s*filter\\(cyl", generated_code()))

    # Combine filter AND filter_out
    session$setInputs(filter = "mpg > 15", filter_out = "cyl == 4")
    session$setInputs(submit = 2)

    combined_res <- combined_filter_df()
    expect_true(all(combined_res$mpg > 15))
    expect_false(any(combined_res$cyl == 4))
    expect_match(generated_code(), "filter\\(mpg > 15\\)")
    expect_match(generated_code(), "filter_out\\(cyl == 4\\)")

    # Invalid filter_out should leave filter_out condition cleared
    session$setInputs(filter_out = "cyl == 'four'")
    session$setInputs(submit = 3)
    # active_filter_out_condition should be cleared; keep-rows filter unchanged
    expect_equal(active_filter_out_condition(), "")
    expect_equal(valid_filter_out_str(), "")
    expect_false(grepl("filter_out\\(", generated_code()))

    # Re-apply a valid filter_out, then test unknown column name error
    session$setInputs(filter_out = "cyl == 4")
    session$setInputs(submit = 4)
    expect_equal(active_filter_out_condition(), "cyl == 4")

    session$setInputs(filter_out = "cyll == 4")
    session$setInputs(submit = 5)
    expect_equal(active_filter_out_condition(), "")
    expect_equal(valid_filter_out_str(), "")
    expect_false(grepl("filter_out\\(", generated_code()))

    # Re-apply a valid filter_out, then test non-logical expression error
    session$setInputs(filter_out = "cyl == 4")
    session$setInputs(submit = 6)
    expect_equal(active_filter_out_condition(), "cyl == 4")

    session$setInputs(filter_out = "mpg + 1")
    session$setInputs(submit = 7)
    expect_equal(active_filter_out_condition(), "")
    expect_equal(valid_filter_out_str(), "")
    expect_false(grepl("filter_out\\(", generated_code()))
  })
})

test_that("Module: Invalid Filter Handling", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    # Initialize
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # Submit a VALID filter first to verify the reset logic works
    session$setInputs(filter = "cyl == 4")
    session$setInputs(submit = 1)
    expect_equal(nrow(combined_filter_df()), 11)
    expect_match(generated_code(), "filter\\(cyl == 4\\)")

    # Input invalid R syntax
    session$setInputs(filter = "cyl == ") # Incomplete
    session$setInputs(submit = 2)

    # active_text_condition should be cleared; combined_filter_df returns full data
    expect_equal(active_text_condition(), "")
    expect_equal(nrow(combined_filter_df()), 32)

    # The valid filter string should be cleared from the generated code
    expect_false(grepl("filter\\(cyl", generated_code()))

    # Input dangerous syntax
    session$setInputs(filter = "system('ls')")
    session$setInputs(submit = 3)
    expect_equal(active_text_condition(), "")
    expect_equal(nrow(combined_filter_df()), 32)

    # The valid filter string should remain cleared
    expect_false(grepl("filter\\(", generated_code()))

    # Re-apply a valid filter, then test nonexistent column name
    session$setInputs(filter = "cyl == 4")
    session$setInputs(submit = 4)
    expect_equal(nrow(combined_filter_df()), 11)

    session$setInputs(filter = "cyll == 4")
    session$setInputs(submit = 5)
    expect_equal(active_text_condition(), "")
    expect_equal(valid_filter_str(), "")
    expect_equal(nrow(combined_filter_df()), 32)
    expect_false(grepl("filter\\(", generated_code()))

    # Re-apply a valid filter, then test non-logical expression
    session$setInputs(filter = "cyl == 4")
    session$setInputs(submit = 6)
    expect_equal(nrow(combined_filter_df()), 11)

    session$setInputs(filter = "mpg + 1")
    session$setInputs(submit = 7)
    expect_equal(active_text_condition(), "")
    expect_equal(valid_filter_str(), "")
    expect_equal(nrow(combined_filter_df()), 32)
    expect_false(grepl("filter\\(", generated_code()))
  })
})

test_that("Module: Column Selection", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    # Initialize inputs
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    expect_equal(ncol(final_df()), 11)

    # Deselect some columns
    session$setInputs(columns = c("mpg", "cyl"))

    # Check final dataframe
    expect_equal(names(final_df()), c("mpg", "cyl"))
    expect_equal(ncol(final_df()), 2)

    # Deselect ALL columns
    session$setInputs(columns = character(0))
    expect_null(final_df())
  })
})

test_that("Module: R Code Generation", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    # Initialize
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # Case 1: No changes - neither filter() nor select() should appear in code
    code <- generated_code()
    expect_match(code, "# Generated R Code")
    expect_match(code, "library\\(dplyr\\)")
    expect_match(code, "mtcars")
    expect_false(grepl("filter", code))
    # select() must NOT appear when all columns selected
    expect_false(grepl("select", code))

    # Case 2: Keep-rows filter only
    session$setInputs(filter = "mpg > 20")
    session$setInputs(submit = 1)
    code <- generated_code()
    expect_match(code, "filter\\(mpg > 20\\)")
    expect_false(grepl("select", code)) # Still all columns, so no select()

    # Case 3: Select only (subset of columns - select() should appear)
    session$setInputs(filter = "")
    session$setInputs(submit = 2)
    session$setInputs(columns = c("mpg", "cyl"))
    code <- generated_code()
    expect_match(code, "select\\(mpg, cyl\\)")

    # Case 4: Filter AND Select
    session$setInputs(filter = "mpg > 20")
    session$setInputs(submit = 3) # Resubmit filter
    code <- generated_code()
    expect_match(code, "filter\\(mpg > 20\\)")
    expect_match(code, "select\\(mpg, cyl\\)")
    expect_match(code, "\\|>")

    # Case 5: filter_out AND select
    session$setInputs(filter = "", filter_out = "cyl == 4")
    session$setInputs(submit = 4)
    code <- generated_code()
    expect_match(code, "filter_out\\(cyl == 4\\)")
    expect_match(code, "select\\(mpg, cyl\\)")
    expect_false(grepl("^\\s*filter\\(mpg", code)) # keep-rows cleared

    # Case 6: All three filters AND select
    session$setInputs(
      filter = "mpg > 15",
      filter_out = "cyl == 8",
      inter_vars = "gear",
      ifw_gear = c(4, 5),
      ifna_gear = TRUE
    )
    session$setInputs(submit = 5, inter_submit = 1)
    code <- generated_code()
    expect_match(code, "filter\\(mpg > 15\\)")
    expect_match(code, "filter_out\\(cyl == 8\\)")
    expect_match(code, "filter\\(gear >= 4 & gear <= 5\\)")
    expect_match(code, "select\\(mpg, cyl\\)")
  })
})

test_that("Module: Row and Column Count Outputs", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    # Initialize with all columns selected, no filter
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # Total rows - always the full dataset row count
    expect_equal(output$totalrows, format(nrow(mtcars), big.mark = ","))

    # Total columns - always the full dataset column count
    expect_equal(output$totalcols, format(ncol(mtcars), big.mark = ","))

    # Selected columns - all 11 columns currently checked
    expect_equal(output$selectedcols, format(ncol(mtcars), big.mark = ","))

    # Deselect down to 3 columns - selectedcols output must update
    session$setInputs(columns = c("mpg", "cyl", "hp"))
    expect_equal(output$selectedcols, "3")

    # Total columns must remain unchanged
    # (it reflects the raw dataset, not the selection)
    expect_equal(output$totalcols, format(ncol(mtcars), big.mark = ","))
  })
})

# Note: output$filteredrows depends on input$tbl_rows_all which is a DT-specific
# input populated only in a real browser session.
# It cannot be reliably unit-tested
# via testServer() and is better covered by a shinytest2 integration test.

test_that("Module: Metadata Extraction", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(iris),
    dataset_name = reactive("iris")
  ), {
    # Initialize
    session$setInputs(
      columns    = names(iris),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # Check if meta_cols reactive works
    meta <- meta_cols()
    expect_s3_class(meta, "data.frame")

    # Check labels using labelled package logic
    labels <- labelled::var_label(meta)

    # We expect the column 'col_name' to have the label "Variable Name"
    expect_equal(labels$col_name, "Variable Name")

    # Check if raw columns exist
    expect_true("col_name" %in% names(meta))

    # Verify row content (Species row should exist)
    species_rows <- meta[grepl("Species", meta$col_name), ]
    expect_gt(nrow(species_rows), 0)
  })
})

test_that("Module: active_text_condition and active_filter_out_condition reactives", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # Both start empty
    expect_equal(active_text_condition(), "")
    expect_equal(active_filter_out_condition(), "")

    # Valid keep-rows filter stored correctly
    session$setInputs(filter = "mpg > 20")
    session$setInputs(submit = 1)
    expect_equal(active_text_condition(), "mpg > 20")
    expect_equal(active_filter_out_condition(), "") # untouched

    # Valid exclude-rows filter stored correctly
    session$setInputs(filter = "", filter_out = "cyl == 8")
    session$setInputs(submit = 2)
    expect_equal(active_text_condition(), "") # keep-rows cleared
    expect_equal(active_filter_out_condition(), "cyl == 8")

    # Clear resets both
    session$setInputs(clear = 1)
    session$setInputs(filter = "", filter_out = "")
    expect_equal(active_text_condition(), "")
    expect_equal(active_filter_out_condition(), "")
  })
})

test_that("Module: combined_filter_df applies all three filters in sequence", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # No filters - full data
    expect_equal(nrow(combined_filter_df()), 32)

    # Keep-rows only
    session$setInputs(filter = "mpg > 20", filter_out = "")
    session$setInputs(submit = 1)
    expect_true(all(combined_filter_df()$mpg > 20))

    # Keep-rows + exclude-rows combined
    session$setInputs(filter = "mpg > 15", filter_out = "cyl == 8")
    session$setInputs(submit = 2)
    res <- combined_filter_df()
    expect_true(all(res$mpg > 15))
    expect_false(any(res$cyl == 8))

    # Keep-rows + exclude-rows + interactive filter combined in sequence
    session$setInputs(
      inter_vars = "gear",
      ifw_gear = c(4, 5),
      ifna_gear = TRUE
    )
    session$setInputs(inter_submit = 1)
    res <- combined_filter_df()
    expect_true(all(res$mpg > 15))
    expect_false(any(res$cyl == 8))
    expect_true(all(res$gear >= 4 & res$gear <= 5))

    # Clear interactive filter, then test exclude-rows only
    session$setInputs(inter_clear_all = 1)
    session$setInputs(filter = "", filter_out = "gear == 3")
    session$setInputs(submit = 3)
    res <- combined_filter_df()
    expect_false(any(res$gear == 3))
    expect_equal(nrow(res), nrow(mtcars) - sum(mtcars$gear == 3))
  })
})

test_that("Module: Interactive Filtering numeric range, validation, Deselect All, and Clear All", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # Select variables in interactive picker
    session$setInputs(inter_vars = c("mpg", "cyl"))
    expect_equal(last_inter_vars(), c("mpg", "cyl"))

    # Deselect All sets input$inter_vars to NULL -> last_inter_vars() clears
    session$setInputs(inter_vars = NULL)
    expect_equal(last_inter_vars(), character(0))

    # Re-select mpg and apply a valid numeric range filter
    session$setInputs(
      inter_vars = "mpg",
      ifw_mpg = c(15, 25),
      ifna_mpg = TRUE
    )
    session$setInputs(inter_submit = 1)

    expect_equal(applied_inter_condition(), "mpg >= 15 & mpg <= 25")
    expect_true(all(combined_filter_df()$mpg >= 15 & combined_filter_df()$mpg <= 25))
    expect_match(generated_code(), "filter\\(mpg >= 15 & mpg <= 25\\)")

    # Out-of-bounds value is rejected and keeps previous valid filter intact
    session$setInputs(ifw_mpg = c(5, 25))
    session$setInputs(inter_submit = 2)
    expect_equal(applied_inter_condition(), "mpg >= 15 & mpg <= 25")

    # Inverted range (min > max) is rejected
    session$setInputs(ifw_mpg = c(25, 15))
    session$setInputs(inter_submit = 3)
    expect_equal(applied_inter_condition(), "mpg >= 15 & mpg <= 25")

    # Clear All resets picker selection and applied condition
    session$setInputs(inter_clear_all = 1)
    expect_equal(last_inter_vars(), character(0))
    expect_equal(applied_inter_condition(), "")
    expect_equal(nrow(combined_filter_df()), 32)
  })
})

test_that("Module: Reset All clears text filters, interactive filters, and triggers DT reset", {
  testServer(dataviewer_tab_server, args = list(
    get_data = reactive(mtcars),
    dataset_name = reactive("mtcars")
  ), {
    session$setInputs(
      columns    = names(mtcars),
      filter     = "",
      filter_out = "",
      submit     = 0,
      clear      = 0
    )

    # Apply keep-rows, exclude-rows, interactive filters, and column subset
    session$setInputs(
      filter     = "mpg > 15",
      filter_out = "cyl == 8",
      inter_vars = "gear",
      ifw_gear   = c(4, 5),
      ifna_gear  = TRUE,
      columns    = c("mpg", "cyl")
    )
    session$setInputs(submit = 1, inter_submit = 1)

    expect_equal(active_text_condition(), "mpg > 15")
    expect_equal(active_filter_out_condition(), "cyl == 8")
    expect_equal(applied_inter_condition(), "gear >= 4 & gear <= 5")
    expect_equal(reset_trigger(), 0L)

    # Trigger Reset All
    session$setInputs(reset_all = 1)

    expect_equal(active_text_condition(), "")
    expect_equal(active_filter_out_condition(), "")
    expect_equal(valid_filter_str(), "")
    expect_equal(valid_filter_out_str(), "")
    expect_equal(applied_inter_condition(), "")
    expect_equal(last_inter_vars(), character(0))
    expect_equal(filter_store[["gear"]], list(value = NULL, na = TRUE))
    expect_equal(reset_trigger(), 1L)
    expect_equal(nrow(combined_filter_df()), 32)

    # Simulate browser restoring cleared inputs and full column selection
    session$setInputs(filter = "", filter_out = "", columns = names(mtcars))
    code <- generated_code()
    expect_false(grepl("filter", code))
    expect_false(grepl("select", code))
  })
})
