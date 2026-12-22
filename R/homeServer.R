#' Home Tab Server
#'
#' @param id Module ID
#' @param shared_store A reactiveValues object to share data across modules
#' @param shared_rx A list of reactive values for cross-module communication
#' @export
#' @import shiny

home_server <- function(id, shared_store, shared_rx) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    # observe({
    #   cat("[DEBUG] All input names:", names(reactiveValuesToList(input)), "\n")
    # })
    # a new reactive to store config samples from YAML or user input
    config_samples <- shiny::reactiveVal(list())
    paths <- shiny::reactiveValues(
      svlog_db = NULL,
      coverage_vaf_html = NULL,
      somalier_html = NULL,
      igv_annotation = NULL
    )
    clear_shared_store <- function() {
      shared_store$data_for_data  <- list()
      shared_store$original_data  <- list()
      shared_store$preferred_cols <- list()
      shared_store$samples <- NULL
      shared_store$pedigree <- NULL
      shared_store$panel_app_data <- NULL
      shared_store$phenotype_data <- NULL
      shared_store$vep_consequences <- NULL
      shared_store$verbose_level <- 0L
    }

    # Clear inputs
    observeEvent(input$clear_inputs, ignoreInit = TRUE, {
      showModal(modalDialog(
        title = "Clear loaded data?",
        HTML("App will restart and all loaded data will be lost.<br>
            Consider saving your session from the Filter tab.<br>
            Are you sure you want to proceed?"),
        footer = tagList(
          modalButton("Cancel"),
          actionButton(ns("confirm_restart"), "Restart", class = "btn-danger")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$confirm_restart, ignoreInit = TRUE, {
      removeModal()
      session$sendCustomMessage("set_leave_warning", list(enable = FALSE))
      session$reload()
    })

    shiny::observeEvent(input$load_yml, {
      yml_path <- NULL

      # Determine path from upload or typed input
      if (!is.null(input$yml_path) && nzchar(input$yml_path)) {
        yml_path <- input$yml_path
      }

      # Check that we have a valid path before reading
      if (!is.null(yml_path) && length(yml_path) == 1 && file.exists(yml_path)) {
        ext <- tools::file_ext(yml_path)
        #if not .yml or .yaml, show error
        if (!ext %in% c("yml", "yaml")) {
          notify("Uploaded file is not a YAML file (.yml or .yaml).", type = "error")
          return()
        }
        config <- yaml::read_yaml(yml_path)
        # For provenance only: the fields it fills can still be edited before Load Data
        shared_store$config_path <- yml_path

        samples <- sanitise_samples(config$samples)
        # Update reactiveVal to pre-fill sample inputs
        config_samples(samples)

        if (input$load_local_db) {
          # A missing local DB must not abort loading the rest of the config:
          # PanelApp/HPO are optional extras, and an unreachable path here used
          # to take the whole Load Config down with an opaque error.
          load_optional_db <- function(key, file_name) {
            tryCatch(load_local_db(key, file_name), error = function(e) {
              log_warn(sprintf("[HomeServer] local %s DB unavailable: %s", key, conditionMessage(e)))
              notify(
                sprintf("Local %s DB not loaded: %s", key, conditionMessage(e)),
                type = "warning", duration = NULL
              )
              NULL
            })
          }
          panelapp <- load_optional_db("panelapp", "all_panels.tsv")
          phenotype <- load_optional_db("phenotype", "phenotype_to_genes.txt")
          config$dependencies <- list(
            panel_app = panelapp,
            phenotype_data = phenotype
          )
        }

        paths$svlog_db <- config$paths$svlog_db %||% NULL
        paths$coverage_vaf_html <- config$paths$coverage_vaf_html %||% NULL
        paths$somalier_html <- config$paths$somalier_html %||% NULL
        paths$igv_annotation <- config$paths$igv_annotation %||% NULL
        output$other_params_text <- renderUI({
          li_list <- Filter(
            Negate(is.null),
            list(
              if (!is.null(paths$svlog_db))
                tags$li(paste("SVLog DB:", paths$svlog_db)),
              if (!is.null(paths$coverage_vaf_html))
                tags$li(paste("Coverage html:", paths$coverage_vaf_html)),
              if (!is.null(paths$somalier_html))
                tags$li(paste("Somalier html:", paths$somalier_html)),
              if (!is.null(paths$igv_annotation))
                tags$li(paste("IGV annotation:", paths$igv_annotation))
            )
          )

          if (length(li_list) > 0) {
            tags$div(
              tags$strong("Other data loaded from yaml: "),
              tags$ul(li_list)
            )
          }
        })

        # pre-fill TSV input if in single line
        if (!is.null(config$paths$snvs_vcf) && nzchar(config$paths$snvs_vcf)) {
          shiny::updateTextInput(session, "snvs_vcf", value = config$paths$snvs_vcf)
        }
        if (!is.null(config$paths$snvs_tsv) && nzchar(config$paths$snvs_tsv)) {
          shiny::updateTextInput(session, "snvs_tsv", value = config$paths$snvs_tsv)
        }
        if (!is.null(config$paths$svs_vcf) && nzchar(config$paths$svs_vcf)) {
          shiny::updateTextInput(session, "svs_vcf", value = config$paths$svs_vcf)
        }
        if (!is.null(config$paths$svs_tsv) && nzchar(config$paths$svs_tsv)) {
          shiny::updateTextInput(session, "svs_tsv", value = config$paths$svs_tsv)
        }
        if (!is.null(config$dependencies$panel_app)) {
          shiny::updateTextInput(session, "panel_app", value = config$dependencies$panel_app)
        }
        if (!is.null(config$dependencies$phenotype_data)) {
          shiny::updateTextInput(session, "phenotype_data", value = config$dependencies$phenotype_data)
        }
        if (!is.null(config$paths$work_dir) && nzchar(config$paths$work_dir)) {
          shiny::updateTextInput(session, "work_dir", value = config$paths$work_dir)
        }
        # the folder of prefiltered datasets: filled and scanned, so the dropdown is ready
        if (!is.null(config$paths$prefiltered_dir) && nzchar(trimws(config$paths$prefiltered_dir))) {
          shiny::updateTextInput(session, "prefiltered_dir", value = config$paths$prefiltered_dir)
          scan_prefiltered(config$paths$prefiltered_dir)
        }
        if (!is.null(config$paths$genome) && nzchar(config$paths$genome)) {
          log_info(paste("Setting IGV genome from YAML config:", config$paths$genome))
          shiny::updateTextInput(session, "igv_genome", value = config$paths$genome)
        }
        # Set number of Individuals based on YAML
        shiny::updateNumericInput(session, "num_individuals", value = length(config$samples))
      } else {
        notify("No valid YAML path provided.", type = "error")
      }
    })

    # Prefiltered datasets: Scan lists the run_pipeline() output folders in the
    # typed folder; picking one fills the TSV fields (Load Data then reads them)
    prefiltered <- shiny::reactiveValues(datasets = NULL, base = NULL, filled = character())
    # Lists folder's datasets in the dropdown (Scan, or Load yml's paths$prefiltered_dir)
    scan_prefiltered <- function(folder) {
      found <- tryCatch(scan_prefiltered_datasets(folder), error = function(e) {
        notify(conditionMessage(e), type = "error")
        NULL
      })
      if (is.null(found)) return()
      prefiltered$datasets <- found
      log_info(sprintf("[HomeServer] Prefiltered datasets in %s: %d", trimws(folder), nrow(found)))
      shiny::updateSelectizeInput(session, "prefiltered_dataset", choices = prefiltered_dataset_choices(found),
                                  selected = "", options = list(placeholder = if (nrow(found)) {
                                    "Pick one to fill the TSV fields below"
                                  } else "None found"))
      if (nrow(found) == 0) {
        notify(sprintf("No prefiltered datasets in %s: no folder there holds %s or %s.", trimws(folder),
                       PIPELINE_OUTPUT_FILES[["snv"]], PIPELINE_OUTPUT_FILES[["sv"]]), type = "warning")
      }
    }
    shiny::observeEvent(input$scan_prefiltered, scan_prefiltered(input$prefiltered_dir))
    shiny::observeEvent(input$prefiltered_dataset, ignoreInit = TRUE, {
      choice <- input$prefiltered_dataset
      if (!nzchar(choice)) return()
      pick <- tryCatch(
        prefiltered_pick(choice, prefiltered$datasets, list(snvs_tsv = input$snvs_tsv, svs_tsv = input$svs_tsv),
                         prefiltered$base, prefiltered$filled),
        error = function(e) { notify(conditionMessage(e), type = "error"); NULL })
      if (is.null(pick)) return()
      prefiltered$base <- pick$base
      prefiltered$filled <- pick$filled
      shiny::updateTextInput(session, "snvs_tsv", value = pick$fields$snvs_tsv)
      shiny::updateTextInput(session, "svs_tsv", value = pick$fields$svs_tsv)
      log_info(sprintf("[HomeServer] Prefiltered dataset picked: %s (SNV: %s, SV: %s)", choice,
                       pick$fields$snvs_tsv, pick$fields$svs_tsv))
      if (nzchar(pick$note)) notify(pick$note, type = "warning")
    })

    # Load Data and the prefiltered dataset picker (it only fills the TSV fields
    # Load Data reads): off while loading and after a load, as a tab loads data
    # once; back on when a load stops early
    load_controls <- c("load_data", "scan_prefiltered", "prefiltered_dataset")
    enable_load_controls <- function(on) {
      for (id in load_controls) if (on) shinyjs::enable(id) else shinyjs::disable(id)
    }

    shiny::observeEvent(input$load_data, {
      # disable load button to prevent multiple clicks
      enable_load_controls(FALSE)
      if (nzchar(input$snvs_tsv) == 0 && nzchar(input$svs_tsv) == 0) {
        notify("No data files specified to load.", type = "error")
        enable_load_controls(TRUE)
        return()
      }
      # clear_shared_store()
      if (nzchar(input$work_dir) == 0) {
        # shiny::showNotification("Please specify a working directory.", type = "error")
        # return()
        # use $HOME if unset
        shiny::updateTextInput(session, "work_dir", value = Sys.getenv("HOME"))
        shared_store$work_dir <- Sys.getenv("HOME")
      } else {
        shared_store$work_dir <- input$work_dir
      }
      shared_store$sticky_work_dir <- input$sticky_work_dir
      # Progress box for the load (closed when this handler ends, however it ends):
      # collect_inputs() names each file as it reads it, then "Preparing tables"
      progress <- shiny::Progress$new(session)
      on.exit(progress$close(), add = TRUE)
      progress$set(message = "Loading data", value = 0)
      load_start <- Sys.time()
      load_seconds <- function() as.numeric(difftime(Sys.time(), load_start, units = "secs"))
      create_work_dir(shared_store$work_dir, shared_store$sticky_work_dir)
      # Store in shared_store
      add_svlog_columns <- !is.null(paths$svlog_db)
      # todo: do a proper table schema validation
      svlog_db <- NULL
      if (!is.null(paths$svlog_db)) {
         svlog_db <- data.table::fread(paths$svlog_db)
         shared_store$svlog_db <- svlog_db
      }
      steps <- progress_steps()  # the box lists the steps done, ticked
      # Each step to the box and to the log, with the time since the box opened
      show_step <- function(detail, value, done = detail) {
        log_info(sprintf("[HomeServer] Load at %.1f s: %s", load_seconds(), detail))
        progress$set(detail = steps(detail, done), value = value)
      }
      collected <- collect_inputs(input, add_svlog_columns = add_svlog_columns, svlog_db = svlog_db,
                                  progress = show_step)
      if (length(collected$messages) > 0) {
        # stays until the user closes it, so it can be read while fixing the inputs
        for (msg in collected$messages) {
          notify(msg, type = "error", duration = NULL)
        }
        enable_load_controls(TRUE)
        return()
      }
      show_step("Preparing tables", value = 1)


      shared_store$data_for_data[["[SNV]_Boundary"]] <- collected$snv_default_dt
      shared_store$data_for_data[["[SV]_Boundary"]] <- collected$sv_default_dt
      shared_store$data_for_data[["SNV"]] <- collected$snvs_data
      shared_store$data_for_data[["SV"]] <- collected$svs_data
      shared_store$original_data[["SNV"]] <- data.table::copy(collected$snvs_data)
      shared_store$original_data[["SV"]] <- data.table::copy(collected$svs_data)
      shared_store$unplaced_flags <- NULL  # flags kept from a session belong to the data it was loaded on
      shared_store$loaded_session <- NULL

      shared_store$samples <- collected$samples
      shared_store$pedigree <- collected$pedigree
      missing_sex <- affected_samples_missing_sex(collected$samples)
      if (length(missing_sex) > 0) {
        notify(
          sprintf("Affected sample(s) with no sex set: %s.", paste(missing_sex, collapse = ", ")),
          type = "warning", duration = NULL
        )
      }
      shared_store$panel_app_genes <- collected$panel_app_data
      shared_store$phenotype_data <- collected$phenotype_data
      # Informational report only; must never block loading
      tryCatch(
        log_gene_symbol_overlap(collected$snvs_data, collected$svs_data, collected$panel_app_data, collected$phenotype_data),
        error = function(e) log_warn(sprintf("[HomeServer] gene symbol overlap report failed: %s", conditionMessage(e)))
      )
      # The paths collect_inputs() read, not the YAML's: fields can be edited after Load Config
      shared_store$provenance_inputs <- provenance_after_load(
        reference_paths = list(panel_app = input$panel_app, vep_consequences = shared_store$vep_consequences_path,
                               phenotype_data = input$phenotype_data, svlog_db = paths$svlog_db),
        case_paths = list(snvs_tsv = input$snvs_tsv, svs_tsv = input$svs_tsv),
        pedigree = collected$samples, config_path = shared_store$config_path, context = "HomeServer"
      )
      shared_store$last_applied <- NULL   # belong to the previous data, if any
      shared_store$session_check <- NULL
      remove_session_notes()  # boxes of a session loaded on the previous data
      bump_version(version_type = "applied", shared_rx = shared_rx)
      custom_genome <- NULL
      igv_genome_name <- input$igv_genome
      use_custom_genome <- FALSE
      if (!(input$igv_genome %in% .igv_genome_choices)) {
        fasta <- input$igv_genome
        index <- paste0(fasta, ".fai")
        name <- tools::file_path_sans_ext(basename(fasta))
        id <- paste0("custom_", name)
        custom_genome <-   list(
          id    = id,
          name  = name,
          fasta = fasta,
          index = index
        )
        igv_genome_name <- custom_genome$name
        use_custom_genome <- TRUE
      }
      shared_store$igv_data <- list(
        snvs_vcf = collected$snvs_vcf,
        svs_vcf = collected$svs_vcf,
        igv_genome = igv_genome_name,
        custom_genome = custom_genome,
        use_custom_genome = use_custom_genome,
        igv_annotation = paths$igv_annotation %||% NULL
      )

      shared_store$data_for_data[["[panel_app]_Boundary"]] <- collected$panel_app_default_dt
      shared_store$data_for_data[["panel_app"]] <- collected$panel_app_data

      shared_store$data_for_data[["[phenotype]_Boundary"]] <- collected$phenotype_default_dt
      shared_store$data_for_data[["phenotype"]] <- collected$phenotype_data

      stopifnot(
        !identical(
          lobstr::obj_addr(shared_store$data_for_data[["SNV"]]),
          lobstr::obj_addr(shared_store$original_data[["SNV"]])
        )
      )

      resolve_colnames <- function(selected, available) {
        unlist(sapply(selected, function(col) {
          grep(paste0("^", col, "$|^", col, "_[0-9]+$"), available, value = TRUE)
        }))
      }
      snvs_cols <- if (!is.null(shared_store$original_data[["SNV"]])) colnames(shared_store$original_data[["SNV"]]) else character(0)
      svs_cols  <- if (!is.null(shared_store$original_data[["SV"]])) colnames(shared_store$original_data[["SV"]]) else character(0)
      selected_pref_snv_cols <- resolve_colnames(input$snv_preferences, snvs_cols)
      selected_pref_sv_cols <- resolve_colnames(input$sv_preferences, svs_cols)
      log_info(paste("Selected SNV columns based on preferences:", paste(selected_pref_snv_cols, collapse = ", ")))
      log_info(paste("Selected SV columns based on preferences:", paste(selected_pref_sv_cols, collapse = ", ")))

      shared_store$preferred_cols[["SNV"]] <- selected_pref_snv_cols
      shared_store$preferred_cols[["SV"]] <- selected_pref_sv_cols
      shared_store$preferred_cols[["panel_app"]] <- input$panelapp_preferences
      shared_store$preferred_cols[["phenotype"]] <- input$phenotype_preferences
      
      if (paths$coverage_vaf_html %||% "" != "") {
        coverage_vaf_html_path <- normalizePath(paths$coverage_vaf_html %||% "", mustWork = FALSE)
        if (!is.na(coverage_vaf_html_path) && nzchar(coverage_vaf_html_path) && file.exists(coverage_vaf_html_path)) {
          coverage_html_safe_dir <- file.path(tempdir(), "coverage_html")
          log_info(paste("Copying coverage VAF HTML to safe directory:", coverage_html_safe_dir))
          if (!dir.exists(coverage_html_safe_dir)) {
            dir.create(coverage_html_safe_dir, recursive = TRUE, showWarnings = FALSE)
          }
          coverage_html_name <- basename(coverage_vaf_html_path)
          coverage_html_safe_path <- file.path(coverage_html_safe_dir, coverage_html_name)
          file.copy(coverage_vaf_html_path, coverage_html_safe_path, overwrite = TRUE)
          shared_store$html$coverage_path <- register_html_file(session, "coverage_html", coverage_html_safe_path)
          shared_store$html$coverage_path_original <- coverage_html_safe_path
        }
      }
      if (paths$somalier_html %||% "" != "") {
        somalier_html_path <- normalizePath(paths$somalier_html %||% "", mustWork = FALSE)
        if (!is.na(somalier_html_path) && nzchar(somalier_html_path) && file.exists(somalier_html_path)) {
          somalier_html_safe_dir <- file.path(tempdir(), "somalier_html")
          log_info(paste("Copying Somalier HTML to safe directory:", somalier_html_safe_dir))
          if (!dir.exists(somalier_html_safe_dir)) {
            dir.create(somalier_html_safe_dir, recursive = TRUE, showWarnings = FALSE)
          }
          somalier_html_name <- basename(somalier_html_path)
          somalier_html_safe_path <- file.path(somalier_html_safe_dir, somalier_html_name)
          file.copy(somalier_html_path, somalier_html_safe_path, overwrite = TRUE)
          shared_store$html$somalier_path <- register_html_file(session, "somalier_html", somalier_html_safe_path)
          shared_store$html$somalier_path_original <- somalier_html_safe_path
        }
      }

      msgs <- c()
      msgs <- c(msgs, paste("SNVs & Indels TSV loaded with", nrow(shared_store$original_data[["SNV"]]), "rows and", ncol(shared_store$original_data[["SNV"]]), "columns."))
      msgs <- c(msgs, paste("SVs TSV loaded with", nrow(shared_store$original_data[["SV"]]), "rows and", ncol(shared_store$original_data[["SV"]]), "columns."))

      log_info(paste(msgs, collapse = "\n"))
      notify(paste(msgs, collapse = "\n"), type = "message", duration = 30)
      notify("Data loaded! Switch to Filter, SNV/Indel, SV tabs.", type = "message", duration = 20)
      log_info(sprintf("[HomeServer] Load done in %.1f s", load_seconds()))

      shinyjs::disable("load_yml")

      # Only warn on leave in production
      if (!isTRUE(getOption("puzzleapp.dev_mode"))) {
        session$sendCustomMessage("set_leave_warning", list(enable = TRUE))
      }

      proband <- Filter(function(s) identical(s$kinship, "proband"), collected$samples)
      proband_id <- if (length(proband) > 0) proband[[1]]$sample_id else collected$samples[[1]]$sample_id
      session$sendCustomMessage("update_title", paste0("PuzzleApp-", proband_id))

      bump_version(version_type = "data", shared_rx = shared_rx)
      bump_version(version_type = "panelapp", shared_rx = shared_rx)
      bump_version(version_type = "qcplot", shared_rx = shared_rx)

    })

    output$samples_panel <- shiny::renderUI({
      n <- input$num_individuals
      if (is.null(n) || n < 1) n <- 1
      # Header row
      header_row <- shiny::fluidRow(
        shiny::column(1, shiny::strong("Sample ID")),
        shiny::column(1, shiny::strong("Kinship")),
        shiny::column(1, shiny::strong("Status")),
        shiny::column(1, shiny::strong("Sex")),
        shiny::column(1, shiny::strong("Code")),
        shiny::column(5, shiny::strong("BAM Path")),
        shiny::column(2, shiny::strong("Coverage Path"))
      )
      # Pull samples from config_samples if available
      samples <- config_samples() %||% list()
      sample_rows <- lapply(seq_len(n), function(i) {
        s <- if (!is.null(samples) && length(samples) >= i) samples[[i]] else list()
        shiny::fluidRow(
          shiny::column(1, shiny::textInput(ns(paste0("sample_id_", i)), label = shiny::span(paste("Sample ID", i), class = "sr-only"), value = s$sample_id %||% "")),
          shiny::column(1, shiny::selectInput(ns(paste0("kinship_", i)), label = shiny::span(paste("Kinship", i), class = "sr-only"), choices = v_kinships, selected = s$kinship %||% "unknown", selectize = FALSE)),
          shiny::column(1, shiny::selectInput(ns(paste0("status_", i)), label = shiny::span(paste("Status", i), class = "sr-only"), choices = v_statuses, selected = s$status %||% "unknown", selectize = FALSE)),
          shiny::column(1, shiny::selectInput(ns(paste0("sex_", i)), label = shiny::span(paste("Sex", i), class = "sr-only"), choices = v_sexes, selected = s$sex %||% "unknown", selectize = FALSE)),
          shiny::column(1, shiny::numericInput(ns(paste0("code_", i)), label = shiny::span(paste("Code", i), class = "sr-only"), value = s$code %||% i, min = 1, step = 1)),
          shiny::column(5, shiny::textInput(ns(paste0("bam_", i)), label = shiny::span(paste("BAM Path", i), class = "sr-only"), value = s$bam %||% "", width = "100%")),
          shiny::column(2, shiny::textInput(ns(paste0("coverage_", i)), label = shiny::span(paste("Coverage Path", i), class = "sr-only"), value = s$coverage %||% "", width = "100%"))
        )
      })
      shiny::tagList(header_row, sample_rows)
    })

    # Preferences management with cookies
    # Using JavaScript to read/write cookies and communicate with Shiny
    # If/when the browser sends input$cookie_prefs → dropdowns update with cookie values.
    # --- Default preferences ---
    # read from file
    colnames_dt <- fread(system.file("extdata", "db", "table_schema", "colnames.tsv", package = "puzzleapp"))

    # Helpers
    get_raw <- function(key) {
      v <- colnames_dt[name == key, value][1]
      if (length(v) == 0 || is.na(v)) return(NA_character_)
      trimws(gsub('"', "", v))
    }
    get_vec <- function(key) {
      v <- get_raw(key)
      if (is.na(v)) character(0) else trimws(strsplit(v, ";", fixed = TRUE)[[1]])
    }

    # Defaults (vectors)
    snv_default        <- get_vec("snv_default")
    sv_default         <- get_vec("sv_default")
    panelapp_default   <- get_vec("panelapp_default")
    phenotype_default  <- get_vec("phenotype_default")

    # All available columns (keep as semicolon strings to match your original structure)
    colnames_options <- data.table(
      Table    = c("SNV", "SV", "PanelApp", "Phenotype"),
      colNames = c(get_raw("SNV"), get_raw("SV"), get_raw("PanelApp"), get_raw("Phenotype"))
    )

    # --- Utility to update one dropdown ---
    update_pref_dropdown <- function(session, table_name, input_id, defaults, cookie = NULL) {
      # all available columns for this table
      colnames_string <- colnames_options$colNames[colnames_options$Table == table_name]
      colnames_vector <- unlist(strsplit(colnames_string, ";"))

      # pick either cookie values or defaults
      selected_values <- if (!is.null(cookie) && !is.null(cookie[[table_name]])) {
        log_info(paste("[HomeServer] Loaded preferences from cookie for", table_name, ":", paste(cookie[[table_name]], collapse = ", ")))
        cookie[[table_name]]
      } else {
        log_info(paste("[HomeServer] No cookie preferences found for", table_name, "- using defaults:", paste(defaults, collapse = ", ")))
        defaults
      }
      # update UI
      log_info(paste("[HomeServer] Updating", input_id, "with selected values:", paste(selected_values, collapse = ", ")))
      updateSelectizeInput(session, input_id, choices = c("", colnames_vector), selected = selected_values)
    }

    # --- Always show defaults on startup ---
    observe({
      update_pref_dropdown(session, "SNV",  "snv_preferences",  snv_default)
      update_pref_dropdown(session, "SV",       "sv_preferences",       sv_default)
      update_pref_dropdown(session, "PanelApp",  "panelapp_preferences",  panelapp_default)
      update_pref_dropdown(session, "Phenotype", "phenotype_preferences", phenotype_default)
    })

    # --- If cookie arrives, override defaults ---
    observeEvent(input$cookie_prefs, {
      log_info("[HomeServer] Received cookie_prefs from client.")
      # print(input$cookie_prefs)   # prints the full list in readable format
      # Flatten the list of lists into list of character vectors
      prefs <- lapply(input$cookie_prefs, function(x) unlist(x))
      log_info("[HomeServer] Flattened cookie_prefs:")
      for (nm in names(prefs)) {
        log_info(paste("  ", nm, ":", paste(prefs[[nm]], collapse = ", ")))
      }
      update_pref_dropdown(session, "SNV",  "snv_preferences",  snv_default, prefs)
      update_pref_dropdown(session, "SV",       "sv_preferences",       sv_default, prefs)
      update_pref_dropdown(session, "PanelApp",  "panelapp_preferences",  panelapp_default, prefs)
      update_pref_dropdown(session, "Phenotype", "phenotype_preferences", phenotype_default, prefs)
    })

    # --- Save to cookie when user clicks "Save preferences" ---
    observeEvent(input$update_preferences, {
      prefs <- list(
        SNV  = input$snv_preferences,
        SV        = input$sv_preferences,
        PanelApp  = input$panelapp_preferences,
        Phenotype = input$phenotype_preferences
      )
      log_info("[HomeServer] User clicked Save Preferences.")
      session$sendCustomMessage("set_cookie", list(
        name = "user_prefs",
        value = prefs
      ))
      notify("Saved as a browser cookie!", type = "message")
    })

    observeEvent(input$save_yml, {
      # Show save dialog
      # with a prefiltered dataset picked, the YAML keeps the full-data TSVs
      note <- prefiltered_save_note(list(snvs_tsv = input$snvs_tsv, svs_tsv = input$svs_tsv),
                                    prefiltered$base, prefiltered$filled, input$prefiltered_dir)
      shiny::showModal(shiny::modalDialog(
        title = "Save Configuration YAML",
        shiny::textInput(ns("yml_save_path"), "YAML file path:", placeholder = "e.g., config.yml", width = "100%"),
        if (nzchar(note)) shiny::helpText(note),
        footer = tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("confirm_save_yml"), "Save", class = "btn-primary")
        ),
        easyClose = TRUE
      ))
    })
    observeEvent(input$confirm_save_yml, {
      removeModal()
      n <- input$num_individuals
      samples <- lapply(seq_len(n), function(i) {
        list(
          sample_id = input[[paste0("sample_id_", i)]],
          kinship   = input[[paste0("kinship_", i)]],
          status    = input[[paste0("status_", i)]],
          sex       = input[[paste0("sex_", i)]],
          code      = input[[paste0("code_", i)]],
          bam       = input[[paste0("bam_", i)]],
          coverage  = input[[paste0("coverage_", i)]]
        )
      })
      # same pedigree rules as loading and preprocessing, so a YAML that would
      # fail there is not written
      issues <- puzzlecore_check_pedigree_sanity(samples)
      if (length(issues) > 0) {
        for (msg in issues) {
          notify(paste("Pedigree issue:", msg, "- YAML not saved."),
                 type = "error", duration = NULL)
        }
        return()
      }
      # the full-data TSVs, not a picked prefiltered dataset's (prefiltered_dir leads back to it)
      tsvs <- prefiltered_full_paths(list(snvs_tsv = input$snvs_tsv, svs_tsv = input$svs_tsv),
                                     prefiltered$base, prefiltered$filled)
      config <- list(
        samples = samples,
        paths = list(
          snvs_vcf = input$snvs_vcf,
          snvs_tsv = tsvs$snvs_tsv,
          svs_vcf  = input$svs_vcf,
          svs_tsv  = tsvs$svs_tsv,
          prefiltered_dir = trimws(input$prefiltered_dir %||% "")
        ),
        dependencies = list(
          panel_app = input$panel_app,
          phenotype_data = input$phenotype_data
        )
      )
      yml_path <- input$yml_save_path
      if (is.null(yml_path) || !nzchar(yml_path)) {
        notify(
          "Please provide a valid file path to save the YAML.",
          type = "error"
        )
        return()
      }
      yml_lines <- character()
      yaml_quote <- function(x) {
        x <- as.character(x)
        x <- gsub('"', '\\"', x, fixed = TRUE)
        paste0('"', x, '"')
      }
      ## samples
      yml_lines <- c(yml_lines, "samples:")
      for (s in config$samples) {
        yml_lines <- c(
          yml_lines,
          paste0("  - sample_id: ", yaml_quote(s$sample_id)),
          paste0("    kinship: ",   yaml_quote(s$kinship)),
          paste0("    status: ",    yaml_quote(s$status)),
          paste0("    sex: ",       yaml_quote(s$sex)),
          paste0("    code: ",      s$code),
          paste0("    bam: ",       yaml_quote(s$bam)),
          paste0("    coverage: ",  yaml_quote(s$coverage))
        )
      }
      ## paths
      yml_lines <- c(
        yml_lines,
        "paths:",
        paste0("  snvs_vcf: ", yaml_quote(config$paths$snvs_vcf)),
        paste0("  snvs_tsv: ", yaml_quote(config$paths$snvs_tsv)),
        paste0("  svs_vcf: ",  yaml_quote(config$paths$svs_vcf)),
        paste0("  svs_tsv: ",  yaml_quote(config$paths$svs_tsv)),
        # optional: written only when set
        if (nzchar(config$paths$prefiltered_dir)) paste0("  prefiltered_dir: ", yaml_quote(config$paths$prefiltered_dir))
      )
      ## dependencies
      yml_lines <- c(
        yml_lines,
        "dependencies:",
        paste0("  panel_app: ",       yaml_quote(config$dependencies$panel_app)),
        paste0("  phenotype_data: ",  yaml_quote(config$dependencies$phenotype_data))
      )
      writeLines(yml_lines, yml_path)
      notify(
        paste("Configuration saved to", yml_path),
        type = "message"
      )
    })

  }) # end moduleServer
} # end home_server
