#' @importFrom shinyWidgets pickerInput pickerOptions updatePickerInput virtualSelectInput updateVirtualSelect numericRangeInput
NULL

# Define global variables for NSE evaluation in dplyr / tidyselect
utils::globalVariables(c(
  ".data", "pos", "colname", "col_type", "col_name", "att", "value"
))

#' Internal function for data viewer tab server logic
#' @param id The module's namespace ID.
#' @param get_data A reactive expression returning the dataset.
#' @param dataset_name A reactive expression returning the dataset's name.
#' @noRd
dataviewer_tab_server <- function(id, get_data, dataset_name) {
  shiny::moduleServer(id, function(input, output, session) {
    # --------------------------------------------------
    # REMOVED: "Atomic Batch" Enter Key Handler
    # Filtering is now triggered exclusively by the Submit button.
    # --------------------------------------------------

    # Null-coalescing helper (base R < 4.4 doesn't have %||%)
    `%||%` <- function(a, b) if (!is.null(a)) a else b

    # This reactive value is now internal to the module
    last_action <- shiny::reactiveVal("load")

    # FIX: Add initialization flag
    initialized <- shiny::reactiveVal(FALSE)

    # Trigger used by Reset All to force a clean DT re-render
    reset_trigger <- shiny::reactiveVal(0L)

    # ------------------------------------------------------------------
    # Store validated filter expressions for code generation
    # ------------------------------------------------------------------
    valid_filter_str <- shiny::reactiveVal("")
    valid_filter_out_str <- shiny::reactiveVal("")

    # Toggle blue color for filter labels based on active filters
    shiny::observe({
      has_filter <- stringr::str_trim(valid_filter_str()) != ""
      has_filter_out <- stringr::str_trim(valid_filter_out_str()) != ""

      shinyjs::runjs(sprintf(
        "if (%s) { $('#%s').addClass('filter-active'); } else { $('#%s').removeClass('filter-active'); }",
        tolower(as.character(has_filter)),
        session$ns("label_filter"), session$ns("label_filter")
      ))
      shinyjs::runjs(sprintf(
        "if (%s) { $('#%s').addClass('filter-active'); } else { $('#%s').removeClass('filter-active'); }",
        tolower(as.character(has_filter_out)),
        session$ns("label_filter_out"), session$ns("label_filter_out")
      ))
    })

    # ==================================================================
    # INTERACTIVE FILTERING STATE
    # ==================================================================

    # Last submitted interactive condition (string)
    applied_inter_condition <- shiny::reactiveVal("")

    # Variables currently selected in the picker (persists across modal open/close)
    last_inter_vars <- shiny::reactiveVal(character(0))

    # Per-variable widget state store — holds the last values the user set,
    # used to restore widgets when the modal reopens.
    # Structure per variable:
    #   filter_store[[v]]$value  — numeric: c(lo, hi); categorical: character vector; logical: character vector; date: c(Date, Date)
    #   filter_store[[v]]$na     — logical: TRUE/FALSE (include NA?)
    filter_store <- shiny::reactiveValues()

    # Incremented each time the modal opens so renderUI re-executes even when
    # last_inter_vars() hasn't changed (same vars, new open → restore stored state).
    modal_open_count <- shiny::reactiveVal(0L)

    # ------------------------------------------------------------------
    # Helper: input IDs for custom filter widgets (namespaced)
    # ------------------------------------------------------------------
    w_id <- function(v) paste0("ifw_", v) # main widget input id
    na_id <- function(v) paste0("ifna_", v) # NA checkbox input id

    # ------------------------------------------------------------------
    # Helper: map categorical index keys back to exact unescaped values
    # ------------------------------------------------------------------
    decode_cat_selection <- function(val, all_vals) {
      if (is.null(val) || length(val) == 0) {
        return(character(0))
      }
      idx <- as.integer(val)
      idx <- idx[!is.na(idx) & idx >= 1L & idx <= length(all_vals)]
      all_vals[idx]
    }

    # ------------------------------------------------------------------
    # Helper: classify a column into a widget type
    # ------------------------------------------------------------------
    col_widget_type <- function(col) {
      if (inherits(col, c("POSIXct", "POSIXt"))) {
        return("unsupported")
      }
      if (inherits(col, "Date")) {
        return("date")
      }
      if (is.logical(col)) {
        return("logical")
      }
      if (is.numeric(col) || is.integer(col)) {
        return("numeric")
      }
      if (is.character(col) || is.factor(col) ||
        is.ordered(col)) {
        return("categorical")
      }
      "categorical" # fallback
    }

    # ------------------------------------------------------------------
    # Helper: map col_type to the same icon used in Attribute Info table
    # ------------------------------------------------------------------
    col_type_icon <- function(col_type) {
      ctype <- if (!is.null(col_type) && length(col_type) == 1) {
        as.character(col_type)
      } else {
        NA_character_
      }
      dplyr::case_when(
        ctype == "int" ~ intToUtf8(c(0x0023, 0xFE0F, 0x20E3)),
        ctype == "dbl" ~ intToUtf8(c(0x0023, 0xFE0F, 0x20E3)),
        ctype == "chr" ~ "\U0001F520",
        ctype == "fct" ~ "\U0001F520",
        ctype == "lgl" ~ "\U0001F501",
        ctype == "date" ~ "\U0001F4C5",
        ctype == "dttm" ~ "\U0001F4C5\U0001F552",
        ctype == "Period" ~ "\U0001F552",
        ctype == "time" ~ "\U0001F552",
        ctype == "drtn" ~ "\U0001F552",
        TRUE ~ "\U0001F520"
      )
    }

    # ------------------------------------------------------------------
    # Helper: build one filter widget + NA checkbox for a variable
    # ------------------------------------------------------------------
    make_filter_widget <- function(v, col, stored, col_type = NULL) {
      wtype <- col_widget_type(col)
      icon_char <- col_type_icon(col_type)
      na_val <- isTRUE(stored$na %||% TRUE)
      any_na <- anyNA(col)

      # Wrapper style: card-like box per variable
      card_style <- paste(
        "border: 1px solid #ddd; border-radius: 4px;",
        "padding: 10px 12px; margin-bottom: 10px;",
        "background: #fafafa;"
      )

      na_box <- if (any_na) {
        shiny::div(
          style = "margin-top: 6px;",
          shiny::checkboxInput(
            session$ns(na_id(v)),
            label = shiny::tags$span(
              style = "font-size: 12px; color: #666;",
              "Include NA values"
            ),
            value = na_val
          )
        )
      } else {
        NULL
      }

      widget <- switch(wtype,
        numeric = {
          finite_vals <- col[is.finite(col)]
          if (length(finite_vals) == 0) {
            shiny::div(
              style = "color: #777; font-style: italic; font-weight: 600; font-size: 12px;",
              "All values are NA."
            )
          } else {
            rng <- range(finite_vals)
            lo <- if (!is.null(stored$value) && length(stored$value) == 2 && !is.na(stored$value[1])) stored$value[1] else rng[1]
            hi <- if (!is.null(stored$value) && length(stored$value) == 2 && !is.na(stored$value[2])) stored$value[2] else rng[2]
            step <- if (is.integer(col)) 1 else NA
            shinyWidgets::numericRangeInput(
              inputId = session$ns(w_id(v)),
              label = NULL,
              value = c(lo, hi),
              min = rng[1],
              max = rng[2],
              step = step,
              width = "100%"
            )
          }
        },
        categorical = {
          choices <- sort(unique(as.character(col[!is.na(col)])))
          choice_map <- stats::setNames(as.character(seq_along(choices)), choices)
          # Default: nothing selected (user must actively choose values to filter).
          # stored$value is NULL only on first open (never saved); character(0) means
          # user deliberately cleared all — both render as empty selection.
          sel <- if (!is.null(stored$value)) as.character(stored$value) else character(0)
          sel_keys <- as.character(stats::na.omit(match(sel, choices)))
          shinyWidgets::virtualSelectInput(
            inputId = session$ns(w_id(v)),
            label = NULL,
            choices = choice_map,
            selected = sel_keys,
            multiple = TRUE,
            width = "100%",
            search = TRUE,
            showSelectedOptionsFirst = TRUE,
            placeholder = "Select values to keep...",
            optionsCount = 8,
            noOptionsText = "No matching values"
          )
        },
        logical = {
          choices <- c("TRUE", "FALSE")
          col_chr <- as.character(col[!is.na(col)])
          avail <- intersect(choices, unique(col_chr))
          # Default: nothing selected.
          sel <- if (!is.null(stored$value)) as.character(stored$value) else character(0)
          shiny::checkboxGroupInput(
            session$ns(w_id(v)),
            label    = NULL,
            choices  = avail,
            selected = sel,
            inline   = TRUE
          )
        },
        date = {
          if (all(is.na(col))) {
            shiny::div(
              style = "color: #777; font-style: italic; font-weight: 600; font-size: 12px;",
              "All values are NA."
            )
          } else {
            rng <- range(col, na.rm = TRUE)
            lo <- if (!is.null(stored$value) && length(stored$value) == 2 && !is.na(stored$value[1])) as.Date(stored$value[1]) else as.Date(rng[1])
            hi <- if (!is.null(stored$value) && length(stored$value) == 2 && !is.na(stored$value[2])) as.Date(stored$value[2]) else as.Date(rng[2])
            shiny::dateRangeInput(
              session$ns(w_id(v)),
              label = NULL,
              start = lo, end = hi,
              min = as.Date(rng[1]), max = as.Date(rng[2]),
              width = "100%"
            )
          }
        }
      )

      shiny::div(
        style = card_style,
        shiny::tags$div(
          shiny::tags$span(style = "font-size:18px", icon_char),
          " ",
          shiny::tags$strong(v)
        ),
        shiny::div(style = "margin-top: 6px;", widget),
        na_box
      )
    }

    # ------------------------------------------------------------------
    # Render the custom filter widget panel
    # ------------------------------------------------------------------
    output$custom_filter_ui <- shiny::renderUI({
      # Depend on modal_open_count so this re-executes on every modal open,
      # even when last_inter_vars() hasn't changed (same vars re-opened).
      modal_open_count()

      vars <- last_inter_vars()
      data <- get_data()
      if (length(vars) == 0 || is.null(data)) {
        return(shiny::div(
          style = "color: #999; font-style: italic; padding: 10px;",
          "Select variables above to build filter widgets."
        ))
      }

      # Only keep vars that exist in the data
      vars <- vars[vars %in% names(data)]
      if (length(vars) == 0) {
        return(NULL)
      }

      is_unsupported <- vapply(
        vars,
        function(v) col_widget_type(data[[v]]) == "unsupported",
        logical(1)
      )
      unsupported_vars <- vars[is_unsupported]
      supported_vars <- vars[!is_unsupported]

      unsupported_notice <- if (length(unsupported_vars) > 0) {
        shiny::div(
          style = paste(
            "border: 1px solid #bce8f1; border-radius: 4px;",
            "padding: 10px 12px; margin-bottom: 10px;",
            "background: #d9edf7; color: #31708f; font-size: 13px;"
          ),
          shiny::tags$strong(
            paste0("No filter widget for: ", paste(unsupported_vars, collapse = ", "))
          ),
          shiny::tags$br(),
          "These column(s) are not available for interactive filtering. Use the 'Filter' text box instead."
        )
      } else {
        NULL
      }

      dict_df <- class_df()
      widget_list <- lapply(supported_vars, function(v) {
        col <- data[[v]]
        # Read filter_store reactively (no isolate) so stored state is always
        # picked up when the UI rebuilds — this is what restores widget values
        # and NA toggle state on modal reopen.
        stored <- filter_store[[v]] %||% list(value = NULL, na = TRUE)
        dtype <- dict_df$col_type[match(v, dict_df$colname)]
        make_filter_widget(v, col, stored, col_type = dtype)
      })

      shiny::div(
        # overflow: visible so virtualSelectInput dropdowns are not clipped.
        # The modal itself provides scrolling when content is tall.
        style = "overflow: visible; padding-right: 4px;",
        # Inject CSS to ensure virtual-select dropdowns appear above modal overlay.
        shiny::tags$style(shiny::HTML("
          .vscomp-dropbox-container { z-index: 9999 !important; }
        ")),
        unsupported_notice,
        widget_list
      )
    })

    # ------------------------------------------------------------------
    # Persist picker selection
    # ------------------------------------------------------------------
    shiny::observeEvent(input$inter_vars,
      {
        new_vars <- input$inter_vars %||% character(0)
        old_vars <- last_inter_vars()

        # Initialise store for newly added vars
        added <- setdiff(new_vars, old_vars)
        data <- get_data()
        if (length(added) > 0 && !is.null(data)) {
          for (v in added) {
            if (is.null(shiny::isolate(filter_store[[v]]))) {
              filter_store[[v]] <- list(value = NULL, na = TRUE)
            }
          }
        }
        last_inter_vars(new_vars)
      },
      ignoreNULL = FALSE,
      ignoreInit = TRUE
    )

    # ==================================================================
    # Build the filter condition from widget inputs + NA checkboxes
    # Called at Submit time — reads live input values directly.
    #
    # Semantics (default = nothing selected, NA ON):
    #   categorical/logical, nothing selected, NA ON  → no condition for this var
    #                                                   (widget untouched = "no filter")
    #   categorical/logical, nothing selected, NA OFF → !is.na(v)   [exclude NAs]
    #   categorical/logical, some selected,    NA OFF → v %in% c(...)
    #   categorical/logical, some selected,    NA ON  → v %in% c(...) | is.na(v)
    #   categorical/logical, all selected,     NA OFF → !is.na(v)   [exclude NAs]
    #   categorical/logical, all selected,     NA ON  → no condition [show everything]
    #   numeric/date, full range, NA OFF → !is.na(v)
    #   numeric/date, full range, NA ON  → no condition
    #   numeric/date, narrowed,   NA OFF → range filter
    #   numeric/date, narrowed,   NA ON  → range filter | is.na(v)
    # ==================================================================
    build_inter_condition <- function(vars, data) {
      if (length(vars) == 0 || is.null(data)) {
        return("")
      }

      quote_vec <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
      parts <- character(0)

      for (v in vars) {
        if (!(v %in% names(data))) next
        col <- data[[v]]
        wtype <- col_widget_type(col)
        if (wtype == "unsupported") next
        val <- input[[w_id(v)]]
        nas <- if (is.null(input[[na_id(v)]])) TRUE else isTRUE(input[[na_id(v)]])
        any_na <- anyNA(col)

        part <- switch(wtype,
          numeric = {
            finite_vals <- col[is.finite(col)]
            if (length(finite_vals) == 0) {
              if (any_na && !nas) sprintf("!is.na(%s)", v) else next
            } else {
              rng <- range(finite_vals)
              if (is.null(val) || length(val) != 2) next
              lo <- as.numeric(val[1])
              hi <- as.numeric(val[2])
              if (is.na(lo)) lo <- rng[1]
              if (is.na(hi)) hi <- rng[2]
              lo_eq <- isTRUE(all.equal(lo, as.numeric(rng[1])))
              hi_eq <- isTRUE(all.equal(hi, as.numeric(rng[2])))
              if ((!lo_eq && lo < rng[1]) || (!hi_eq && hi > rng[2]) ||
                (!isTRUE(all.equal(lo, as.numeric(rng[2]))) && lo > rng[2]) ||
                (!isTRUE(all.equal(hi, as.numeric(rng[1]))) && hi < rng[1])) {
                stop(
                  sprintf(
                    "%s: Given value is outside of min & max limits (%s to %s).",
                    v, rng[1], rng[2]
                  ),
                  call. = FALSE
                )
              }
              if (!isTRUE(all.equal(lo, hi)) && lo > hi) {
                stop(
                  sprintf("%s: Minimum value cannot be greater than maximum value.", v),
                  call. = FALSE
                )
              }
              is_full <- lo_eq && hi_eq
              if (!is_full) {
                expr <- sprintf("%s >= %s & %s <= %s", v, lo, v, hi)
                if (any_na && nas) expr <- sprintf("(%s | is.na(%s))", expr, v)
                expr
              } else if (any_na && !nas) {
                sprintf("!is.na(%s)", v)
              } else {
                next
              }
            }
          },
          categorical = {
            all_vals <- sort(unique(as.character(col[!is.na(col)])))
            # NULL input means widget just mounted with nothing selected (default).
            sel <- decode_cat_selection(val, all_vals)
            is_full <- length(sel) > 0 && setequal(sel, all_vals)

            if (length(sel) == 0) {
              # Nothing selected:
              #   NA ON  → no-op (widget untouched, don't restrict)
              #   NA OFF → exclude NA rows
              if (any_na && !nas) sprintf("!is.na(%s)", v) else next
            } else if (!is_full) {
              vals_code <- if (length(sel) == 1) {
                quote_vec(sel)
              } else {
                paste0("c(", paste(quote_vec(sel), collapse = ", "), ")")
              }
              expr <- sprintf("%s %%in%% %s", v, vals_code)
              if (any_na && nas) expr <- sprintf("(%s | is.na(%s))", expr, v)
              expr
            } else if (any_na && !nas) {
              sprintf("!is.na(%s)", v)
            } else {
              next
            }
          },
          logical = {
            avail <- as.character(unique(col[!is.na(col)]))
            sel <- if (is.null(val)) character(0) else as.character(val)
            is_full <- length(avail) > 0 && setequal(sel, avail)

            if (length(sel) == 0) {
              if (any_na && !nas) sprintf("!is.na(%s)", v) else next
            } else if (!is_full) {
              bool_vals <- paste(sel, collapse = ", ")
              expr <- sprintf("%s %%in%% c(%s)", v, bool_vals)
              if (any_na && nas) expr <- sprintf("(%s | is.na(%s))", expr, v)
              expr
            } else if (any_na && !nas) {
              sprintf("!is.na(%s)", v)
            } else {
              next
            }
          },
          date = {
            if (all(is.na(col))) {
              if (any_na && !nas) sprintf("!is.na(%s)", v) else next
            } else {
              rng <- range(col, na.rm = TRUE)
              if (is.null(val) || length(val) != 2) next
              lo <- as.Date(val[1])
              hi <- as.Date(val[2])
              if (is.na(lo)) lo <- as.Date(rng[1])
              if (is.na(hi)) hi <- as.Date(rng[2])
              is_full <- isTRUE(lo <= as.Date(rng[1]) && hi >= as.Date(rng[2]))
              if (!is_full) {
                expr <- sprintf('%s >= as.Date("%s") & %s <= as.Date("%s")', v, format(lo), v, format(hi))
                if (any_na && nas) expr <- sprintf("(%s | is.na(%s))", expr, v)
                expr
              } else if (any_na && !nas) {
                sprintf("!is.na(%s)", v)
              } else {
                next
              }
            }
          }
        )

        if (!is.null(part) && nchar(trimws(part)) > 0) parts <- c(parts, part)
      }

      if (length(parts) == 0) "" else paste(parts, collapse = " & ")
    }

    # ------------------------------------------------------------------
    # Persist widget state into filter_store when modal Submit is clicked
    # (so widgets restore correctly on next modal open).
    # For categorical/logical: NULL input (nothing selected) is stored as
    # character(0) so make_filter_widget restores an empty selection, not
    # the default-empty first-open state (which is also character(0) but
    # the distinction matters for numeric/date NULL = "not yet rendered").
    # ------------------------------------------------------------------
    save_widget_state <- function(vars, data) {
      if (length(vars) == 0 || is.null(data)) {
        return()
      }
      for (v in vars) {
        if (!(v %in% names(data))) next
        col <- data[[v]]
        wtype <- col_widget_type(col)
        if (wtype == "unsupported") next
        val <- input[[w_id(v)]]
        nas <- if (is.null(input[[na_id(v)]])) TRUE else isTRUE(input[[na_id(v)]])
        if (wtype == "categorical") {
          all_vals <- sort(unique(as.character(col[!is.na(col)])))
          val <- decode_cat_selection(val, all_vals)
        }
        # For categorical/logical, NULL means nothing checked — store as character(0)
        # so the widget rebuilds with an empty selection rather than NULL (which
        # make_filter_widget would treat as "no stored value → default empty").
        if (wtype %in% c("categorical", "logical") && is.null(val)) val <- character(0)
        filter_store[[v]] <- list(value = val, na = nas)
      }
    }

    # Provide total rows output (full dataset row count)
    output$totalrows <- shiny::renderText({
      n <- 0L
      d <- get_data()
      if (!is.null(d)) try(n <- NROW(d), silent = TRUE)
      format(n, big.mark = ",")
    })

    # Provide filtered rows output (current rendered rows in DT)
    output$filteredrows <- shiny::renderText({
      n <- length(input$tbl_rows_all)
      format(n, big.mark = ",")
    })

    # Provide total columns output
    output$totalcols <- shiny::renderText({
      n <- 0L
      d <- get_data()
      if (!is.null(d)) try(n <- NCOL(d), silent = TRUE)
      format(n, big.mark = ",")
    })

    # Provide selected columns output
    output$selectedcols <- shiny::renderText({
      n <- length(input$columns)
      format(n, big.mark = ",")
    })

    # Update columns checkboxes
    shiny::observe(
      {
        shiny::req(get_data())
        columns <- names(get_data())
        select_all <- isTRUE(input$cols_all)
        shiny::updateCheckboxGroupInput(
          session, "columns",
          label = NULL,
          choices = columns,
          selected = if (select_all) columns else NULL
        )
        if (!initialized()) initialized(TRUE)
      },
      priority = 100
    )

    # Update filter placeholder
    shiny::observe({
      shiny::updateTextAreaInput(
        session, "filter",
        label = NULL,
        value = "",
        placeholder = "Enter a filter condition e.g., mpg > 20 & cyl == 6"
      )
      shiny::updateTextAreaInput(
        session, "filter_out",
        label = NULL,
        value = "",
        placeholder = "Enter a filter_out condition e.g., gear == 3"
      )
    })

    # Track last action
    shiny::observeEvent(input$submit, {
      last_action("submit")
    })

    # Clear both filter textareas and reset all conditions
    shiny::observeEvent(input$clear,
      {
        shiny::updateTextAreaInput(session, "filter", value = "")
        shiny::updateTextAreaInput(session, "filter_out", value = "")
        last_action("clear")
      },
      priority = 100
    )

    validate_filter_expression <- function(expr) {
      dangerous_patterns <- c(
        "system\\(", "shell\\(", "eval\\(",
        "source\\(", ":::", "assign\\("
      )
      if (any(sapply(dangerous_patterns, grepl, x = expr))) {
        stop("Potentially unsafe expression detected")
      }
      tryCatch(
        {
          parse(text = expr)
          TRUE
        },
        error = function(e) stop("Invalid R syntax: ", e$message)
      )
    }

    # ------------------------------------------------------------------
    # Text filter condition reactiveVals
    # ------------------------------------------------------------------
    active_text_condition <- shiny::reactiveVal("")
    active_filter_out_condition <- shiny::reactiveVal("")

    # Backspace to empty — clear immediately without Submit
    shiny::observe({
      if (identical(trimws(input$filter %||% ""), "")) {
        shiny::removeNotification(id = "filter_error")
        active_text_condition("")
        valid_filter_str("")
      }
      if (identical(trimws(input$filter_out %||% ""), "")) {
        shiny::removeNotification(id = "filter_out_error")
        active_filter_out_condition("")
        valid_filter_out_str("")
      }
    })

    # Reset All: clear text filters, interactive filters, column selection, and DT table state
    shiny::observeEvent(input$reset_all, {
      # Clear text filters
      shiny::updateTextAreaInput(session, "filter", value = "")
      shiny::updateTextAreaInput(session, "filter_out", value = "")
      active_text_condition("")
      active_filter_out_condition("")
      valid_filter_str("")
      valid_filter_out_str("")
      last_action("clear")

      shiny::removeNotification(id = "filter_error")
      shiny::removeNotification(id = "filter_out_error")
      shiny::removeNotification(id = "combined_filter_error")
      shiny::removeNotification(id = "filter_out_apply_error")
      shiny::removeNotification(id = "inter_filter_error")

      # Clear interactive filtering state and button highlight
      stored_vars <- names(shiny::reactiveValuesToList(filter_store))
      for (nm in stored_vars) {
        filter_store[[nm]] <- list(value = NULL, na = TRUE)
      }
      last_inter_vars(character(0))
      applied_inter_condition("")

      shinyjs::runjs(sprintf(
        "var btn = document.getElementById('%s');
         if (btn) {
           btn.innerHTML     = '<i class=\"fa fa-filter\"></i> Interactive Filtering';
           btn.style.backgroundColor = '';
           btn.style.color           = '';
           btn.style.borderColor     = '';
         }",
        session$ns("open_inter_modal")
      ))

      # Re-select all columns
      d <- get_data()
      if (!is.null(d)) {
        columns <- names(d)
        shiny::updateCheckboxInput(session, "cols_all", value = TRUE)
        shiny::updateCheckboxGroupInput(
          session, "columns",
          label = NULL,
          choices = columns,
          selected = columns
        )
      }

      # Force clean DT re-render to clear inline quick-filters, search, and sorting
      reset_trigger(reset_trigger() + 1L)

      shiny::showNotification(
        paste0(intToUtf8(c(0x2139, 0xFE0F)), " All filters and selections reset"),
        type = "message", duration = 2
      )
    })

    # Submit / Clear
    shiny::observeEvent(
      c(input$submit, input$clear),
      {
        if (identical(last_action(), "clear") ||
          (identical(trimws(input$filter %||% ""), "") &&
            identical(trimws(input$filter_out %||% ""), ""))) {
          shiny::removeNotification(id = "filter_error")
          shiny::removeNotification(id = "filter_out_error")
          active_text_condition("")
          active_filter_out_condition("")
          valid_filter_str("")
          valid_filter_out_str("")
          return()
        }

        has_filter <- stringr::str_trim(input$filter %||% "") != ""
        has_filter_out <- stringr::str_trim(input$filter_out %||% "") != ""

        # --- PRE-EVALUATION STRICT TYPE CHECK ---
        env <- new.env(parent = globalenv())

        get_type_group <- function(x) {
          if (is.null(x)) {
            return("null")
          }
          if (is.numeric(x)) {
            return("numeric")
          }
          if (is.character(x) || is.factor(x) || is.ordered(x)) {
            return("character/factor")
          }
          if (is.logical(x)) {
            return("logical")
          }
          if (inherits(x, c("Date", "POSIXt", "POSIXct"))) {
            return("Date/POSIXct")
          }
          class(x)[1]
        }

        make_strict_op <- function(base_op) {
          function(e1, e2) {
            if (length(e1) == 0 || length(e2) == 0 ||
              all(is.na(e1)) || all(is.na(e2))) {
              return(base_op(e1, e2))
            }
            tg1 <- get_type_group(e1)
            tg2 <- get_type_group(e2)
            if (tg1 != tg2) {
              msg <- if (length(e1) >= length(e2)) {
                sprintf("Type mismatch: you're passing a %s value to a %s variable.", tg2, tg1)
              } else {
                sprintf("Type mismatch: you're passing a %s value to a %s variable.", tg1, tg2)
              }
              stop(msg, call. = FALSE)
            }
            base_op(e1, e2)
          }
        }

        env$`==` <- make_strict_op(base::`==`)
        env$`!=` <- make_strict_op(base::`!=`)
        env$`<` <- make_strict_op(base::`<`)
        env$`>` <- make_strict_op(base::`>`)
        env$`<=` <- make_strict_op(base::`<=`)
        env$`>=` <- make_strict_op(base::`>=`)
        env$`%in%` <- function(x, table) {
          if (length(x) == 0 || length(table) == 0 ||
            all(is.na(x)) || all(is.na(table))) {
            return(base::`%in%`(x, table))
          }
          tg1 <- get_type_group(x)
          tg2 <- get_type_group(table)
          if (tg1 != tg2) {
            stop(sprintf("Type mismatch: you're passing a %s value to a %s variable.", tg2, tg1), call. = FALSE)
          }
          base::`%in%`(x, table)
        }

        # Validate keep-rows filter
        if (has_filter) {
          tryCatch(
            {
              shiny::removeNotification(id = "filter_error")
              validate_filter_expression(input$filter)
              tryCatch(
                {
                  parsed <- parse(text = input$filter)
                  for (e in parsed) base::eval(e, envir = get_data(), enclos = env)
                },
                error = function(e) {
                  if (grepl("^Type mismatch:", e$message)) stop(e$message, call. = FALSE)
                }
              )
              filter_expr <- trimws(input$filter)
              dplyr::filter(get_data(), eval(parse(text = filter_expr)))
              active_text_condition(filter_expr)
              valid_filter_str(input$filter)
            },
            error = function(e) {
              shiny::showNotification(
                paste0("Invalid filter condition: ", conditionMessage(e)),
                type = "error", duration = 5, id = "filter_error"
              )
              active_text_condition("")
              valid_filter_str("")
            }
          )
        } else {
          active_text_condition("")
          valid_filter_str("")
        }

        # Validate exclude-rows filter
        if (has_filter_out) {
          tryCatch(
            {
              shiny::removeNotification(id = "filter_out_error")
              validate_filter_expression(input$filter_out)
              tryCatch(
                {
                  parsed <- parse(text = input$filter_out)
                  for (e in parsed) base::eval(e, envir = get_data(), enclos = env)
                },
                error = function(e) {
                  if (grepl("^Type mismatch:", e$message)) stop(e$message, call. = FALSE)
                }
              )
              filter_out_expr <- trimws(input$filter_out)
              dplyr::filter_out(get_data(), eval(parse(text = filter_out_expr)))
              active_filter_out_condition(filter_out_expr)
              valid_filter_out_str(input$filter_out)
            },
            error = function(e) {
              shiny::showNotification(
                paste0("Invalid exclude condition: ", conditionMessage(e)),
                type = "error", duration = 5, id = "filter_out_error"
              )
              active_filter_out_condition("")
              valid_filter_out_str("")
            }
          )
        } else {
          active_filter_out_condition("")
          valid_filter_out_str("")
        }
      },
      ignoreInit = TRUE
    )

    # ==================================================================
    # INTERACTIVE FILTERING MODAL
    # ==================================================================

    output$inter_modal_ui <- shiny::renderUI({
      NULL
    }) # placeholder

    shiny::observeEvent(input$open_inter_modal, {
      # Invalidate the widget renderUI so it re-runs with stored state,
      # even when last_inter_vars() hasn't changed since last open.
      modal_open_count(modal_open_count() + 1L)

      shiny::showModal(shiny::modalDialog(
        title = "Interactive Filtering",
        size = "l",
        easyClose = FALSE,

        # Variable picker
        shinyWidgets::pickerInput(
          inputId = session$ns("inter_vars"),
          label = shiny::tags$strong("Select variables to filter:"),
          choices = names(get_data()),
          selected = last_inter_vars(),
          multiple = TRUE,
          width = "100%",
          options = shinyWidgets::pickerOptions(
            liveSearch            = TRUE,
            liveSearchPlaceholder = "Search variable...",
            actionsBox            = TRUE,
            selectedTextFormat    = "count > 3",
            noneSelectedText      = "- pick variables to filter -",
            countSelectedText     = "{0} variables selected"
          )
        ),
        shiny::br(),

        # Custom filter widgets (own renderUI — no datamods)
        shiny::uiOutput(session$ns("custom_filter_ui")),
        footer = shiny::tagList(
          shiny::actionButton(
            session$ns("inter_clear_all"),
            "Clear All",
            icon  = shiny::icon("times"),
            class = "btn-danger"
          ),
          shiny::actionButton(
            session$ns("inter_submit"),
            "Submit",
            icon  = shiny::icon("check"),
            class = "btn-primary"
          ),
          shiny::modalButton("Close")
        )
      ))
    })

    # -- Modal Submit --
    shiny::observeEvent(input$inter_submit, {
      vars <- last_inter_vars()
      data <- get_data()

      validation_err <- NULL
      condition <- tryCatch(
        build_inter_condition(vars, data),
        error = function(e) {
          validation_err <<- e$message
          NULL
        }
      )

      if (!is.null(validation_err)) {
        shiny::showNotification(
          validation_err,
          type = "error",
          duration = 5,
          id = "inter_filter_error"
        )
        return()
      }

      shiny::removeNotification(id = "inter_filter_error")

      # Save widget state so it restores on next open
      save_widget_state(vars, data)

      applied_inter_condition(condition)

      is_active <- nchar(condition) > 0
      shinyjs::runjs(sprintf(
        "var btn = document.getElementById('%s');
         if (btn) {
           btn.innerHTML = '%s';
           btn.style.backgroundColor = '%s';
           btn.style.color           = '%s';
           btn.style.borderColor     = '%s';
         }",
        session$ns("open_inter_modal"),
        if (is_active) {
          paste0('<i class="fa fa-filter"></i> Interactive Filtering ', intToUtf8(0x2713))
        } else {
          '<i class="fa fa-filter"></i> Interactive Filtering'
        },
        if (is_active) "#2196F3" else "",
        if (is_active) "white" else "",
        if (is_active) "#1976D2" else ""
      ))

      shiny::showNotification(
        if (is_active) {
          paste0(intToUtf8(0x2705), " Interactive filter applied")
        } else {
          paste0(intToUtf8(c(0x2139, 0xFE0F)), " No filter active")
        },
        type = "message", duration = 2
      )
    })

    # -- Modal Clear All --
    shiny::observeEvent(input$inter_clear_all, {
      # Wipe stored state for all vars
      vars_now <- last_inter_vars()
      for (nm in vars_now) filter_store[[nm]] <- list(value = NULL, na = TRUE)

      last_inter_vars(character(0))
      shinyWidgets::updatePickerInput(
        session = session, inputId = "inter_vars", selected = character(0)
      )
      applied_inter_condition("")

      shinyjs::runjs(sprintf(
        "var btn = document.getElementById('%s');
         if (btn) {
           btn.innerHTML     = '<i class=\"fa fa-filter\"></i> Interactive Filtering';
           btn.style.backgroundColor = '';
           btn.style.color           = '';
           btn.style.borderColor     = '';
         }",
        session$ns("open_inter_modal")
      ))

      shiny::showNotification(
        paste0(intToUtf8(c(0x2139, 0xFE0F)), " Interactive filter cleared"),
        type = "message", duration = 2
      )
    })

    # ==================================================================
    # COMBINED FILTER
    # Applies: (1) keep-rows text, (2) exclude-rows filter_out,
    # (3) interactive — all to raw get_data() in sequence
    # ==================================================================
    combined_filter_df <- shiny::reactive({
      shiny::req(get_data())

      text_cond <- active_text_condition()
      filter_out_cond <- active_filter_out_condition()
      inter_cond <- applied_inter_condition()

      has_text <- nchar(trimws(text_cond)) > 0
      has_filter_out <- nchar(trimws(filter_out_cond)) > 0
      has_inter <- nchar(trimws(inter_cond)) > 0

      if (!has_text && !has_filter_out && !has_inter) {
        return(get_data())
      }

      df <- get_data()

      if (has_text) {
        df <- tryCatch(
          dplyr::filter(df, eval(parse(text = text_cond))),
          error = function(e) {
            shiny::showNotification(paste0("Filter error: ", conditionMessage(e)),
              type = "error", duration = 5, id = "combined_filter_error"
            )
            df
          }
        )
      }

      if (has_filter_out) {
        df <- tryCatch(
          dplyr::filter_out(df, eval(parse(text = filter_out_cond))),
          error = function(e) {
            shiny::showNotification(paste0("Exclude filter error: ", conditionMessage(e)),
              type = "error", duration = 5, id = "filter_out_apply_error"
            )
            df
          }
        )
      }

      if (has_inter) {
        df <- tryCatch(
          dplyr::filter(df, eval(parse(text = inter_cond))),
          error = function(e) {
            shiny::showNotification(paste0("Interactive filter error: ", conditionMessage(e)),
              type = "error", duration = 5, id = "inter_filter_error"
            )
            df
          }
        )
      }

      df
    })

    # ==================================================================
    # FILTER CODE REACTIVES — for generated code output
    # ==================================================================

    filter_code <- shiny::reactive({
      cond <- active_text_condition()
      if (nchar(trimws(cond)) > 0) {
        paste0("filter(", stringr::str_squish(valid_filter_str()), ")")
      } else {
        NULL
      }
    })

    # Uses dplyr::filter_out() - available in dplyr >= 1.1.0
    filter_out_code <- shiny::reactive({
      cond <- active_filter_out_condition()
      if (nchar(trimws(cond)) > 0) {
        paste0("filter_out(", stringr::str_squish(valid_filter_out_str()), ")")
      } else {
        NULL
      }
    })

    inter_filter_code <- shiny::reactive({
      cond <- applied_inter_condition()
      if (nchar(trimws(cond)) > 0) paste0("filter(", cond, ")") else NULL
    })

    selected_cols_code <- shiny::reactive({
      selected_cols <- input$columns
      all_cols <- names(get_data())
      if (length(selected_cols) > 0 && length(selected_cols) < length(all_cols)) {
        needs_quotes <- !grepl("^([a-zA-Z]|\\.[a-zA-Z_])[a-zA-Z0-9._]*$", selected_cols)
        formatted_cols <- ifelse(needs_quotes, paste0("`", selected_cols, "`"), selected_cols)
        paste0("select(", paste(formatted_cols, collapse = ", "), ")")
      } else {
        NULL
      }
    })

    generated_code <- shiny::reactive({
      has_filter <- !is.null(filter_code())
      has_filter_out <- !is.null(filter_out_code())
      has_inter_filter <- !is.null(inter_filter_code())
      has_select <- !is.null(selected_cols_code())

      if (!has_filter && !has_filter_out && !has_inter_filter && !has_select) {
        return(paste0("# Generated R Code\nlibrary(dplyr)\n", dataset_name()))
      }

      code_lines <- c("# Generated R Code", "library(dplyr)", paste0(dataset_name(), " |>"))

      if (has_filter) {
        line <- paste0("  ", filter_code())
        if (has_filter_out || has_inter_filter || has_select) line <- paste0(line, " |>")
        code_lines <- c(code_lines, line)
      }
      if (has_filter_out) {
        line <- paste0("  ", filter_out_code())
        if (has_inter_filter || has_select) line <- paste0(line, " |>")
        code_lines <- c(code_lines, line)
      }
      if (has_inter_filter) {
        line <- paste0("  ", inter_filter_code())
        if (has_select) line <- paste0(line, " |>")
        code_lines <- c(code_lines, line)
      }
      if (has_select) {
        code_lines <- c(code_lines, paste0("  ", selected_cols_code()))
      }

      paste(code_lines, collapse = "\n")
    })

    # Show modal with generated code
    shiny::observeEvent(input$generate_code, {
      shiny::showModal(shiny::modalDialog(
        title = "Generated R Code",
        shiny::tags$textarea(
          id       = session$ns("code_output"),
          rows     = 10,
          style    = "width:100%;",
          readonly = "readonly",
          generated_code()
        ),
        shiny::br(),
        shiny::actionButton(session$ns("copy_btn"), "Copy"),
        easyClose = TRUE,
        footer = shiny::modalButton("Close")
      ))
    })

    shiny::observeEvent(input$copy_btn, {
      shinyjs::runjs(sprintf(
        "var copyText = document.getElementById('%s'); copyText.select(); document.execCommand('copy');",
        session$ns("code_output")
      ))
    })

    # ==================================================================
    # COLUMN SELECTION → FINAL DATA
    # ==================================================================
    cols_df <- shiny::reactive({
      shiny::req(length(input$columns) > 0)
      dplyr::select(combined_filter_df(), dplyr::all_of(input$columns))
    })

    final_df <- shiny::reactive({
      if (length(input$columns) == 0) {
        return(NULL)
      }
      dplyr::mutate(
        cols_df(),
        dplyr::across(
          tidyselect::where(is.character) | tidyselect::where(is.factor),
          ~ forcats::fct_drop(forcats::fct_na_value_to_level(as.factor(.x), level = "<NA>"))
        ),
        dplyr::across(
          tidyselect::where(is.logical),
          ~ forcats::fct_drop(forcats::fct_na_value_to_level(as.factor(.x)))
        )
      )
    })

    # ==================================================================
    # DOWNLOAD HANDLERS
    # ==================================================================
    output$download_csv <- shiny::downloadHandler(
      filename = function() paste0(dataset_name(), "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
      content = function(file) {
        df <- final_df() %||% data.frame()
        utils::write.csv(df, file, row.names = FALSE)
      }
    )

    output$download_excel <- shiny::downloadHandler(
      filename = function() paste0(dataset_name(), "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".xlsx"),
      content = function(file) {
        df <- final_df() %||% data.frame()
        writexl::write_xlsx(df, file)
      }
    )

    # ==================================================================
    # METADATA
    # ==================================================================
    att_cols <- shiny::reactive({
      shiny::req(get_data())
      att_list <- purrr::map(get_data(), attributes)
      if (all(purrr::map_lgl(att_list, is.null))) {
        return(tibble::tibble(colname = character(), att = character(), value = character()))
      }
      purrr::imap_dfr(att_list, function(attr, colname) {
        if (is.null(attr)) {
          return(NULL)
        }
        tibble::tibble(colname = colname, att = names(attr), value = as.character(attr))
      })
    })

    class_df <- shiny::reactive({
      shiny::req(get_data())
      dict <- tryCatch(labelled::generate_dictionary(get_data()), error = function(e) NULL)
      if (is.null(dict) || nrow(dict) == 0) {
        return(tibble::tibble(pos = integer(), colname = character(), col_type = character()))
      }
      dict |>
        dplyr::mutate(colname = .data$variable) |>
        dplyr::select(pos, colname, col_type)
    })

    meta_cols <- shiny::reactive({
      shiny::req(get_data())
      dplyr::left_join(class_df(), att_cols(), by = "colname") |>
        dplyr::mutate(col_name = dplyr::case_when(
          col_type == "int" ~ paste0("<span style='font-size:18px'>", intToUtf8(c(0x0023, 0xFE0F, 0x20E3)), "</span> ", colname),
          col_type == "dbl" ~ paste0("<span style='font-size:18px'>", intToUtf8(c(0x0023, 0xFE0F, 0x20E3)), "</span> ", colname),
          col_type == "chr" ~ paste0("<span style='font-size:18px'>", "\U0001F520", "</span> ", colname),
          col_type == "fct" ~ paste0("<span style='font-size:18px'>", "\U0001F520", "</span> ", colname),
          col_type == "lgl" ~ paste0("<span style='font-size:18px'>", "\U0001F501", "</span> ", colname),
          col_type == "date" ~ paste0("<span style='font-size:18px'>", "\U0001F4C5", "</span> ", colname),
          col_type == "dttm" ~ paste0("<span style='font-size:18px'>", "\U0001F4C5\U0001F552", "</span> ", colname),
          col_type == "Period" ~ paste0("<span style='font-size:18px'>", "\U0001F552", "</span> ", colname),
          col_type == "time" ~ paste0("<span style='font-size:18px'>", "\U0001F552", "</span> ", colname),
          col_type == "drtn" ~ paste0("<span style='font-size:18px'>", "\U0001F552", "</span> ", colname),
          TRUE ~ paste0("<span style='font-size:18px'>", "\U0001F520", "</span> ", colname)
        )) |>
        dplyr::select(pos, col_name, att, value) |>
        labelled::set_variable_labels(col_name = "Variable Name", att = "Attribute", value = "Value")
    })

    render_meta_table <- function() {
      meta_cols() |>
        dplyr::arrange(pos, att) |>
        dplyr::group_by(col_name) |>
        dplyr::mutate(col_name = ifelse(dplyr::row_number() == 1, col_name, "")) |>
        dplyr::ungroup() |>
        dplyr::select(col_name, att, value) |>
        stats::setNames(c("Variable Name", "Attribute", "Value"))
    }

    output$metainfo <- shiny::renderTable(
      {
        shiny::req(get_data())
        render_meta_table()
      },
      bordered = TRUE,
      sanitize.text.function = identity
    )

    shiny::observeEvent(input$popout_meta, {
      shiny::showModal(shiny::modalDialog(
        title = paste(dataset_name(), "- Attribute Info"),
        shiny::div(
          style = "max-height: 70vh; overflow-y: auto;",
          shiny::tableOutput(session$ns("metainfo_modal"))
        ),
        easyClose = TRUE, footer = shiny::modalButton("Close")
      ))
    })

    output$metainfo_modal <- shiny::renderTable(
      render_meta_table(),
      bordered = TRUE, sanitize.text.function = identity
    )

    # ==================================================================
    # DT TABLE
    # ==================================================================
    output$tbl <- DT::renderDT({
      reset_trigger()
      df <- final_df()
      if (is.null(df)) {
        return(DT::datatable(
          data.frame(Message = "No columns selected. Please select at least one column."),
          options = list(dom = "t", ordering = FALSE), rownames = FALSE
        ))
      }

      row_callback_js <- c(
        "function(row, data){",
        "  for(var i=0; i<data.length; i++){",
        "    if(typeof data[i] === 'boolean'){",
        "      $('td:eq('+i+')', row).html(data[i] ? 'TRUE' : 'FALSE');",
        "    }",
        "    if(data[i] === null){",
        "      $('td:eq('+i+')', row).html('NA')",
        "        .css({'color': 'black', 'font-style': 'normal'});",
        "    }",
        "  }",
        "}"
      )

      DT::datatable(
        df,
        extensions = c("Buttons", "KeyTable"),
        filter = "top",
        class = "cell-border stripe hover nowrap",
        selection = "none",
        options = list(
          pageLength = 500,
          scroller.rowHeight = "auto",
          scrollCollapse = FALSE,
          autoWidth = FALSE,
          searchHighlight = TRUE,
          keys = TRUE,
          dom = "Bfrtip",
          rowCallback = DT::JS(row_callback_js),
          buttons = list("copy"),
          drawCallback = DT::JS(sprintf("
            function(settings) {
              var tableId = '%s';
              if (window && window.ensureDTFooterMovedTop) {
                window.ensureDTFooterMovedTop(tableId);
              }
            }
          ", session$ns("tbl"))),
          initComplete = DT::JS(sprintf("
            function(settings, json) {
              var tableId = '%s';
              if (window && window.ensureDTFooterMovedTop) {
                window.ensureDTFooterMovedTop(tableId);
              }
              $(document).on(
                'focus mousedown',
                '.dataTables_wrapper input[type=\"search\"]',
                function(e) { e.stopPropagation(); }
              );
            }
          ", session$ns("tbl")))
        )
      )
    })

    shiny::observe({
      shiny::req(final_df())
      shinyjs::runjs(sprintf(
        "if(window && window.ensureDTFooterMovedTop){ %s }",
        sprintf("window.ensureDTFooterMovedTop('%s');", session$ns("tbl"))
      ))
    })

    output$row_info <- shiny::renderText({
      ""
    })
  }) # End moduleServer
}
