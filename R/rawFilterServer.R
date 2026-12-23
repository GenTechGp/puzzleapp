#' Raw Filter Tab Server
#' @param id Module ID
#' @param shared_store A reactiveValues object to share data across modules
#' @param shared_rx A list of reactive values for cross-module communication
#' @export
#' @import shiny
rawFilterServer <- function(id, shared_store, shared_rx) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    filters_df <- reactiveVal(NULL)
    dt_edits   <- reactiveVal(list())

    observeEvent(input$btn_load_raw_filters, {
      req(input$load_from_file); path <- input$load_from_file
      validate(need(file.exists(path), "File does not exist"))

      df <- tryCatch(
        read.table(path, header = FALSE, sep = "\t", quote = "", stringsAsFactors = FALSE),
        error = function(e) NULL
      )
      validate(
        need(!is.null(df), "Failed to read file"),
        need(ncol(df) == 2, "File must have exactly 2 columns")
      )

      colnames(df) <- c("Name", "Value")
      filters_df(df)
      dt_edits(list())
    })

    output$filter_table <- DT::renderDT({
      req(filters_df())
      DT::datatable(
        filters_df(),
        rownames = FALSE,
        selection = "none",
        editable = list(target = "cell", disable = list(columns = 0)), # disable first column
        options = list(paging = FALSE, searching = FALSE, info = FALSE),
        escape = TRUE
      )
    })

    observeEvent(input$filter_table_cell_edit, {
      info <- input$filter_table_cell_edit
      # DT sends 0-based column index; convert to 1-based for R data.frame
      row <- info$row
      col <- info$col + 1
      value <- info$value
      cat(sprintf("Cell edited: row=%d col=%d (1-based) value=%s\n", row, col, value))

      edits <- dt_edits()
      edits[[length(edits) + 1]] <- list(row = row, col = col, value = value)
      dt_edits(edits)
    })

    observeEvent(input$btn_apply_raw_filters, {
      req(filters_df())
      df <- filters_df()

      # Apply queued edits
      for (e in dt_edits()) {
        # coerce to the correct type of the target cell
        # df[e$row, e$col] <- DT::coerceValue(e$value, df[e$row, e$col])
        original_value <- df[[e$col]][e$row]
        coerced_value  <- DT::coerceValue(e$value, original_value)
        df[e$row, e$col] <- coerced_value
      }

      # cat("=== Applied filters (from DT input) ===\n"); print(df)

      # Update the reactive data so the table reflects changes
      filters_df(df)

      # Clear the queued edits after applying
      dt_edits(list())
      # get a data.table and pass to raw_filter_apply
      dt <- data.table::data.table(df)
      raw_filter_apply(filter_table = dt)
    })

    # Filters with the table as edited, as the Filter tab's Apply does (apply_filter_table()).
    # Unknown, renamed and retired keys are reported, and Apply still filters.
    raw_filter_apply <- function(filter_table) {
      cat("[rawFilterServer] Apply filters clicked\n")
      if (!filter_data_loaded(shared_store)) return()
      filters <- try_notify(parse_filter_notify_keys(filter_table, "Raw Filter tab"))
      if (is.null(filters)) return()
      apply_filter_table(filter_table, filters, "raw_filter_tab", context = "rawFilterServer", shared_store, shared_rx)
    }

  })
}