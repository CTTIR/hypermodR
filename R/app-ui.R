.hm_app_ui <- function() {
  platform_notice <- .hm_app_platform_notice()
  unavailable <- !is.null(platform_notice)
  bslib::page_navbar(
    window_title = "hypermodR",
    title = shiny::tagList(
      .cttir_brand_logo(height = 52, mode = "dark"),
      shiny::span("hypermodR", shiny::tags$small("Spectral workbench"))
    ),
    lang = "en",
    theme = bslib::bs_theme(
      version = 5, bootswatch = "flatly", primary = "#1565c0",
      secondary = "#49647a", base_font = "system-ui",
      `web-font-path` = FALSE
    ),
    fillable = FALSE,
    header = shiny::tagList(
      shiny::tags$head(
        shiny::tags$style(shiny::HTML(.cttir_brand_text("hsi-app.css"))),
        shiny::tags$style(shiny::HTML(.cttir_brand_text("workbench.css"))),
        shiny::tags$script(shiny::HTML(.cttir_brand_text("navigation.js")))
      ),
      shiny::div(
        class = "hm-context",
        shiny::div(
          role = "status", `aria-live` = "polite",
          shiny::textOutput("status")
        ),
        bslib::input_dark_mode(id = "dark")
      ),
      if (unavailable) {
        shiny::div(class = "alert hm-platform-notice", role = "note",
                   platform_notice)
      }
    ),
    bslib::nav_panel(
      "1 \u00b7 Import",
      shiny::h1("Choose a spectral source"),
      shiny::p(
        class = "hm-intro",
        "Start with grouped observations or load a trusted R object.",
        "Review the source before choosing an endpoint and model."
      ),
      bslib::layout_columns(
        bslib::card(
          bslib::card_header("Synthetic study"),
          shiny::p(
            "Predict a continuous response from repeated measurements.",
            "Keep each subject in a single fold."
          ),
          shiny::tags$dl(
            class = "hm-example",
            shiny::div(shiny::tags$dt("Subjects"), shiny::tags$dd("12")),
            shiny::div(shiny::tags$dt("Spectra"), shiny::tags$dd("96")),
            shiny::div(shiny::tags$dt("Bands"), shiny::tags$dd("8"))
          ),
          shiny::actionButton(
            "example", "Open synthetic example", class = "btn-primary"
          )
        ),
        bslib::card(
          bslib::card_header("Saved dataset or sequence"),
          shiny::p(
            "Select one trusted HMDataset or HMSequence file.",
            "The upload limit is 50 MiB."
          ),
          shiny::fileInput(
            "source", "Trusted dataset RDS", accept = ".rds", width = "100%"
          ),
          shiny::actionButton("import", "Import selected source")
        )
      ),
      bslib::card(
        bslib::card_header("Source summary"),
        shiny::textOutput("summary")
      )
    ),
    bslib::nav_panel(
      "2 \u00b7 Quality & geometry",
      bslib::layout_columns(
        col_widths = c(8, 4),
        bslib::card(
          bslib::card_header("Source preview"),
          shiny::p(
            "Up to 12 spectra and 128 bands, or the first 64 by 64 pixels",
            "of the first band and frame. No calibration, pooling or",
            "resampling is applied."
          ),
          shiny::plotOutput("spectra")
        ),
        bslib::card(
          bslib::card_header("Measurement details"),
          shiny::verbatimTextOutput("geometry"),
          shiny::checkboxInput(
            "qc",
            "I reviewed units, calibration, finite bands and geometry",
            FALSE
          )
        )
      ),
      shiny::tableOutput("frames")
    ),
    bslib::nav_panel(
      "3 \u00b7 Regions & task",
      bslib::layout_columns(
        bslib::card(
          bslib::card_header("Spatial support"),
          shiny::p(
            "Use the observation table directly or pool each image or",
            "frame after checking eligible pixels and uniform references.",
            "Prepare ROI masks and annotations through the R API before",
            "import."
          ),
          shiny::verbatimTextOutput("annotation"),
          shiny::actionButton(
            "pool", "Explicitly mean-pool each complete image/frame"
          )
        ),
        bslib::card(
          bslib::card_header("Prediction task"),
          shiny::selectInput(
            "type", "Endpoint type", c("regression", "classification")
          ),
          shiny::selectInput("outcome", "Reference column", character()),
          shiny::selectInput(
            "groups", "Independent grouping column", character()
          ),
          shiny::textInput(
            "reference", "Reference limitations / development role",
            "Development only; reference credibility is not established"
          )
        )
      )
    ),
    bslib::nav_panel(
      "4 \u00b7 Model & runtime",
      bslib::layout_columns(
        bslib::card(
          bslib::card_header("Spectral model"),
          shiny::selectInput("model", "Compatible spectral model", character()),
          shiny::textAreaInput(
            "parameters", "Engine parameters (JSON object)", "{}", rows = 3
          ),
          shiny::checkboxInput(
            "scale", "Fit centering/scaling on training data only", FALSE
          ),
          shiny::numericInput("seed", "Reproducibility seed", 42, min = 0),
          shiny::p(
            "Candidates are scientifically unqualified. Native images",
            "and time series require their separate tensor APIs."
          )
        ),
        bslib::card(
          bslib::card_header("Local execution"),
          shiny::selectInput(
            "backend_route", "Execution runtime",
            c(
              `R engines` = "r",
              `Admitted installed CPU reference` = "reference"
            )
          ),
          shiny::fileInput(
            "backend_receipt", "Trusted installed hm_backend receipt RDS",
            accept = ".rds"
          ),
          shiny::numericInput(
            "memory", "Memory per process (MiB, 4096 minimum for references)",
            1024, min = 256
          ),
          shiny::numericInput(
            "timeout", "Elapsed time limit (seconds)", 60, min = 1
          ),
          shiny::textInput(
            "artifact_root", "Persistent learned-artifact run directory",
            file.path(tools::R_user_dir("hypermodR", "cache"), "workbench-runs")
          )
        )
      ),
      shiny::div(
        class = "hm-actions",
        shiny::actionButton(
          "configure", "Validate and reserve configuration",
          class = "btn-primary"
        ),
        shiny::p(
          "Local CPU with one numerical thread. A successful run does",
          "not establish clinical usefulness."
        )
      ),
      bslib::card(
        bslib::card_header("Model catalogue"),
        shiny::tableOutput("catalogue")
      ),
      bslib::card(
        bslib::card_header("Optional CPU runtime setup"),
        shiny::p(
          "Resolve metadata over the network, review every license,",
          "then install the admitted plan. Each action starts a separate",
          "process."
        ),
        shiny::textInput(
          "python", "Existing Python 3.11 / 3.12 executable", "/usr/bin/python3"
        ),
        shiny::actionButton(
          "resolve", "Resolve CPU reference metadata (network)",
          disabled = unavailable
        ),
        shiny::verbatimTextOutput("runtime"),
        shiny::checkboxInput(
          "terms", "I reviewed every resolved artifact license and notice",
          FALSE
        ),
        shiny::actionButton(
          "install", "Admit reviewed CPU plan and install",
          disabled = unavailable
        )
      )
    ),
    bslib::nav_panel(
      "5 \u00b7 Run",
      bslib::card(
        bslib::card_header("Review the configured workflow"),
        shiny::p(
          "This run uses the first fold of a three-fold grouped split",
          "without tuning. Check limits under Model & runtime."
        ),
        shiny::verbatimTextOutput("configuration"),
        shiny::div(
          class = "hm-actions",
          shiny::actionButton(
            "run", "Run configured workflow",
            class = "btn-primary", disabled = unavailable
          ),
          shiny::actionButton("cancel", "Cancel owned job")
        )
      )
    ),
    bslib::nav_panel(
      "6 \u00b7 Compare",
      bslib::card(
        bslib::card_header("Held-out development metrics"),
        shiny::p(
          "Editing a configuration retains earlier results and marks them",
          "as stale. Only current results can be exported."
        ),
        shiny::tableOutput("metrics"),
        shiny::plotOutput("result_plot", height = "300px"),
        shiny::actionButton(
          "compare", "Compare two retained runs on common cases"
        ),
        shiny::verbatimTextOutput("comparison")
      )
    ),
    bslib::nav_panel(
      "7 \u00b7 Export",
      bslib::card(
        bslib::card_header("Reproduction bundle"),
        shiny::p(
          "The bundle contains configuration, aggregate metrics, identity",
          "and reproduction code. To reproduce the run, supply the original",
          "admitted dataset. Private objects are opt-in."
        ),
        shiny::checkboxInput(
          "private",
          "Include private fitted objects and observation identities",
          FALSE
        ),
        shiny::uiOutput("export_action")
      )
    )
  )
}
