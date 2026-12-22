.igv_genome_choices <- c("hg38", "hs1", "hg19", "chm13v1.1", "mm10", "rn6", "custom")

#' @keywords internal
prefOptsUI <- function(ns) {
  createPreferencesSection <- function(id, title) {
    selectizeInput(ns(id), title, choices = NULL, multiple = TRUE, options = list(plugins = c("drag_drop")), width = "100%")
  }
  fluidRow(
    column(12, createPreferencesSection("snv_preferences", "SNV columns")),
    column(12, createPreferencesSection("sv_preferences", "SV columns")),
    column(12, createPreferencesSection("panelapp_preferences", "PanelApp columns")),
    column(12, createPreferencesSection("phenotype_preferences", "Phenotype columns")),
    column(12, div(actionButton(ns("update_preferences"), "Save preferred columns", class = "btn-primary"), style = "margin-top: 10px; text-align: left;"))
  )
}

dbOptsUI <- function(ns) {
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(6, style = "padding: 1;", shiny::textInput(ns("panel_app"), "PanelApp DB:", placeholder = "", width = "100%")),
      shiny::column(6, style = "padding: 1;", shiny::textInput(ns("phenotype_data"), "Human Phenotype Ontology DB:", placeholder = "", width = "100%"))
    )
  )
}


# The R memory settings R_VSIZE and R_NSIZE, for a line on the Home tab. R
# reads them only when it starts (the Dockerfile sets them); larger
# values make loading large tables faster (FEAT-09).
r_memory_settings_text <- function() {
  show <- function(var, r_default) {
    value <- Sys.getenv(var)
    if (nzchar(value)) sprintf("%s = %s", var, value) else sprintf("%s not set (R default %s)", var, r_default)
  }
  sprintf("R memory settings: %s, %s", show("R_VSIZE", "6M"), show("R_NSIZE", "350k"))
}

#' Home Tab UI
#'
#' @param id Module ID
#' @return Shiny UI object
#' @export
#' @import shiny
home_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    # Progress boxes (Load Data's) at the bottom left, clear of the busy spinner
    # (bottom right, inst/app/app.R). Shiny puts them in the bottom-right
    # notification panel with the messages; only the box holding a progress bar
    # is moved, its size and margin as in that panel.
    shiny::tags$head(shiny::tags$style(shiny::HTML("
    .shiny-notification:has(.shiny-progress-notification) {
        position: fixed;
        left: 2px;
        bottom: 2px;
        width: 286px;
    }
    /* steps on their own lines, below the title (progress_steps()) */
    .shiny-progress-notification .progress-detail {
        display: block;
        white-space: pre-line;
    }
    .puzzleapp-elapsed {
        font-size: 80%;
        color: #555;
        margin-top: 2px;
    }
    "))),
    # Elapsed time in progress boxes. The server cannot update the box while it
    # reads a large table (Load Data's SNV/Indel table), so the browser counts:
    # a box gets an Elapsed line when first seen, updated every half second.
    shiny::tags$head(shiny::tags$script(shiny::HTML("
    setInterval(function() {
      document.querySelectorAll('.shiny-progress-notification .progress-text').forEach(function(box) {
        var line = box.querySelector('.puzzleapp-elapsed');
        if (!line) {
          line = document.createElement('div');
          line.className = 'puzzleapp-elapsed';
          line.dataset.start = Date.now();
          box.appendChild(line);
        }
        var s = Math.floor((Date.now() - Number(line.dataset.start)) / 1000);
        line.textContent = 'Elapsed: ' + (s < 60 ? s + ' s' : Math.floor(s / 60) + ' min ' + (s % 60) + ' s');
      });
    }, 500);
    "))),
    shiny::br(),
    shiny::fluidRow(
      shiny::column(6, style = "padding: 1;", shiny::textInput(ns("yml_path"), label = NULL, placeholder = ".yml config file path (optional)", width = "100%")),
      shiny::column(1, shiny::actionButton(ns("load_yml"), "Load yml", class = "btn-primary")),
      shiny::column(1, shiny::actionButton(ns("save_yml"), "Save to yml", class = "btn-primary")),
      shiny::column(2),
      # all tabs run in this one R process (FEAT-09: one tab's loaded data slows the others)
      shiny::column(2, shiny::actionButton(ns("open_new_session"), "Open new session in new tab", class = "btn-primary",
                                           title = "Not ideal: tabs share one R process. Better: a new puzzleapp job on another port."))
    ),

    shiny::fluidRow(
      shiny::column(3, shiny::numericInput(ns("num_individuals"), label = "Number of Individuals (set first)", value = 1, min = 1, step = 1)),
      shiny::column(9)  # empty space
    ),

    shiny::uiOutput(ns("samples_panel")),

    # A prefiltered dataset (a run_pipeline() output folder) fills the TSV fields below
    shiny::fluidRow(
      shiny::column(5, style = "padding: 1;", shiny::textInput(ns("prefiltered_dir"), "Prefiltered datasets folder:",
        placeholder = "optional: a folder of run_pipeline() output folders", width = "100%")),
      shiny::column(1, shiny::actionButton(ns("scan_prefiltered"), "Scan", class = "btn-primary", style = "margin-top: 25px;")),
      shiny::column(6, style = "padding: 1;", shiny::selectizeInput(ns("prefiltered_dataset"), "Prefiltered dataset:",
        choices = NULL, width = "100%", options = list(placeholder = "Scan a folder first")))
    ),

    shiny::fluidRow(
      shiny::column(6, style = "padding: 1;", shiny::textInput(ns("snvs_vcf"), "SNVs & Indels VCF:", width = "100%")),
      shiny::column(6, style = "padding: 1;", shiny::textInput(ns("snvs_tsv"), "SNVs & Indels TSV:", width = "100%"))
    ),
    shiny::fluidRow(
      shiny::column(6, style = "padding: 1;", shiny::textInput(ns("svs_vcf"), "SVs VCF:", width = "100%")),
      shiny::column(6, style = "padding: 1;", shiny::textInput(ns("svs_tsv"), "SVs TSV:", width = "100%"))
    ),

    shiny::fluidRow(
      shiny::column(6, style = "padding: 1;", 
      shiny::textInput(ns("work_dir"), "Working directory:", placeholder = "optional. leave blank to use $HOME dir", width = "100%"),
      shiny::checkboxInput(ns("sticky_work_dir"), "Enable shared-safe mode", value = TRUE)
      ),
      shiny::column(6, style="padding:1;",
        tags$div(class="form-group shiny-input-container", style="width:100%;",
          tags$label("IGV genome:", `for`=ns("igv_genome")),
          tags$input(id=ns("igv_genome"), type="text", value="hg38",
                     list=ns("igv_genome_list"), class="form-control",
                     autocomplete="off", placeholder="Select or type a genome..."),
          tags$datalist(id=ns("igv_genome_list"),
            lapply(.igv_genome_choices, function(g) tags$option(value=g)))
        )
      ),
      tags$script(HTML(sprintf("
        (function() {
          var el = document.getElementById('%s');
          if (!el) return;
          el.addEventListener('focus', function() {
            this._saved = this.value;
            this.value = '';
          });
          el.addEventListener('blur', function() {
            if (this.value === '') this.value = this._saved;
          });
        })();
      ", ns("igv_genome"))))
    ),
    fluidRow(
      column(12, uiOutput(ns("other_params_text")))
    ),

    shiny::br(),
    shiny::fluidRow(
      shiny::column(12, shiny::checkboxInput(ns("load_local_db"), "Load PanelApp and HPO from local DB", value = TRUE))
    ),
    shiny::div(style="display:flex;align-items:center;gap:6px;", actionButton("toggle_db", "+", style="padding:0 6px;min-width:50px;"), shiny::span("Show database options", id="toggle_db_label")),
    shiny::div(id="db_container", style="display:none;margin-top:10px;", dbOptsUI(ns)),
    shiny::tags$script(shiny::HTML("$('#toggle_db').on('click',function(){var c=$('#db_container');var b=$('#toggle_db');var l=$('#toggle_db_label');c.toggle();if(c.is(':visible')){b.text('-');l.text('Hide database options');}else{b.text('+');l.text('Show database options');}});")),
    shiny::br(),

    shiny::div(style="display:flex;align-items:center;gap:6px;", actionButton("toggle_pref", "+", style="padding:0 6px;min-width:50px;"), shiny::span("Show preferred column lists (add/remove/reorder)", id="toggle_pref_label")),
    shiny::div(id="pref_container", style="display:none;margin-top:10px;", prefOptsUI(ns)),
    shiny::tags$script(shiny::HTML("$('#toggle_pref').on('click',function(){var c=$('#pref_container');var b=$('#toggle_pref');var l=$('#toggle_pref_label');c.toggle();if(c.is(':visible')){b.text('-');l.text('Hide preferred column lists (add/remove/reorder)');}else{b.text('+');l.text('Show preferred column lists (add/remove/reorder)');}});")),
    shiny::br(),

    shiny::fluidRow(
      shiny::column(2, shiny::actionButton(ns("clear_inputs"), "Clear inputs and delete loaded data", class = "btn-danger")),
      shiny::column(2, shiny::actionButton(ns("load_data"), "Load Data", class = "btn-primary")),
      shiny::column(8)  # empty space
    ),
    shiny::helpText(r_memory_settings_text()),
    shiny::br(),
    # Feedback text
    # shiny::textOutput(ns("status")),


    shiny::tags$script(shiny::HTML(sprintf("
      (function(){
        var btn = document.getElementById('%s');
        if (!btn) return;
        btn.addEventListener('click', function(e){
          e.preventDefault();
          try {
            var url = new URL(window.location.href);
            // Remove any existing newSession to avoid duplicates
            url.searchParams.delete('newSession');
            // Add a fresh unique value
            url.searchParams.set('newSession', Date.now().toString());
            window.open(url.toString(), '_blank', 'noopener');
          } catch(err) {
            // Fallback: still open a new tab without modifying the URL
            window.open(window.location.href, '_blank', 'noopener');
          }
        }, false);
      })();
    ", ns("open_new_session")))),

    # ---- Add solid line and image at the end of the page ----
    shiny::tags$hr(style = "border: 0; border-top: 1px solid #000; margin-top: 20px;"),

    fluidRow(
      column(3),
      column(6,
        shiny::div(
          style = "margin-top: 10px; text-align: center;",
          shiny::tags$img(
            src = "puzzleapp-assets/logo.webp",
            alt = "PuzzleApp image",
            width = "684",
            height = "91",
            style = "max-width: 80%; height: auto; display: inline-block;"
          )
        )
      ),
      column(3)
    ),

    fluidRow(
      column(12, style = "margin-top: 20px; text-align: center;",
        shiny::tags$p(
          "A genomic variants explorer by",
          # opens in a new tab: leaving this page would end the session
          shiny::tags$a("Genomic Technologies Group", href = "https://github.com/GenTechGp",
                        target = "_blank", rel = "noopener noreferrer"),
          "(Google Chrome recommended)"
        )
      )
    )



  ) # end tagList


} # end home_ui
