# Sys.setlocale("LC_ALL", "English_United States.1252")
# Sys.setenv(LANG = "en_US.UTF-8")
# Sys.setlocale("LC_ALL", "C.UTF-8")  
# options(encoding = "UTF-8")
# options(rsconnect.http.timeout = 600)
# rsconnect::deployApp()

# ----------------------------- qry4ms -----------------------------------------
library(shiny)
library(DT)
library(ggplot2)
library(shinythemes)
library(shinyWidgets)
library(shinyjs)
library(shinyBS)
library(Spectra)
library(MsBackendMgf)
library(MetaboCoreUtils)
library(plotly)
library(enviPat)
library(shinycssloaders)
library(Rdisop)
library(InterpretMSSpectrum)
library(MsCoreUtils)
library(ggrepel)
library(Spec2Annot)
library(data.table)

data(isotopes, package = "enviPat")

# ----------------------------- UI -----------------------------------------
package_link <- function(name) {
  urls <- c(
    nontarget = "https://cran.r-project.org/web/packages/nontarget/index.html",
    enviPat = "https://cran.r-project.org/web/packages/enviPat/index.html",
    InterpretMSSpectrum = "https://cran.r-project.org/web/packages/InterpretMSSpectrum/index.html",
    MsCoreUtils = "https://bioconductor.org/packages/release/bioc/html/MsCoreUtils.html",
    MetaboCoreUtils = "https://bioconductor.org/packages/release/bioc/html/MetaboCoreUtils.html",
    Rdisop = "https://bioconductor.org/packages/release/bioc/html/Rdisop.html",
    MS1FA = "https://github.com/RuibingS/MS1FA_RShiny_dashboard",
    MetaboCensoR = "https://github.com/plyush1993/MetaboCensoR",
    Spec2Annot = "https://github.com/odisce/Spec2Annot"
  )
  tags$a(name, href = urls[[name]], target = "_blank", rel = "noopener noreferrer")
}

ui <- fluidPage(
  useShinyjs(),
  
  tags$head(tags$style(HTML("
    /* 1. Make tabs wrap into several lines */
    .nav-tabs {
      display: flex;
      flex-wrap: wrap;
      border-bottom: none;
    }
    .nav-tabs > li {
      margin-bottom: 5px; /* Space between rows */
    }
    .nav-tabs > li > a {
      font-size: 20px !important; /* Adjusted size for better wrapping */
      font-weight: bold !important;
      padding: 10px 20px !important; /* Smaller padding to fit more per line */
      margin-right: 5px;
      border: 1px solid #ddd !important;
      border-radius: 4px !important;
    }
    .nav-tabs > li.active > a {
      background-color: #0066cc !important;
      color: white !important;
    }
    
    /* Shrink the box to fit the content and reduce padding */
.highlight-mini {
  background-color: #FFFFFF;
  border: 1px solid #ccc;
  color: black;
  padding: 5px 10px;
  border-radius: 6px;
  font-weight: bold;
  display: inline-block; /* This makes the box only as wide as the text */
  margin-top: 5px;
  box-shadow: 1px 1px 3px rgba(0,0,0,0.1);
}

/* Reduce spacing between lines in the mass error panels */
.mass-err-label {
  margin-bottom: 2px;
  font-size: 13px;
  color: #555;
}
    
    /* Footer and other existing styles */
    .app-footer { position: fixed; left:0; right:0; bottom:0; text-align:center; 
                  font-size:12px; opacity:0.75; padding:8px; background: rgba(255,255,255,0.8);
                  border-top: 1px solid #ddd; z-index: 9999; }
    body { padding-bottom: 45px; }
  "))),
  
tags$head(tags$style(HTML("
  .app-footer { position: fixed; left:0; right:0; bottom:0; 
                text-align:center; font-size:12px; opacity:0.75;
                padding:8px; background: rgba(255,255,255,0.8);
                border-top: 1px solid #ddd; z-index: 9999; }
  body { padding-bottom: 45px; }
  
    .progress.shiny-file-input-progress {
      height: 22px !important;        /* Makes the bar thicker */
      margin-top: 10px !important;    /* Adds space above the bar */
      border-radius: 6px !important;  /* Rounded corners */
      background-color: #f5f5f5;      /* Background of the empty bar */
    }
    
    .progress.shiny-file-input-progress .progress-bar {
      line-height: 22px !important;   /* Centers the text vertically */
      font-size: 14px !important;     /* Larger 'Upload complete' text */
      font-weight: bold !important;
      background-color: #0066cc !important; /* Matches your header color */
    }
    /* ---------------------------------------- */
  
"))),

tags$head(
  tags$title("qry4ms"),
  tags$link(rel = "icon", type = "image/png",
            href = "https://raw.githubusercontent.com/plyush1993/qry4ms/main/inst/www/qry4ms.png")
),

div(
  class = "app-footer",
  HTML('Created by: Ivan Plyushchenko &nbsp;|&nbsp;
       <a href="https://github.com/plyush1993/qry4ms" target="_blank">GitHub repository</a>')
),
  
div(
  style = "
    width: 100%;
    display: flex;
    align-items: center;
    justify-content: center;
    margin-bottom: 20px;
  ",
  
  tags$img(
    src = 'https://raw.githubusercontent.com/plyush1993/qry4ms/main/inst/www/qry4ms.png',
    height = '150px',
    style = 'margin-right: 20px;'
  ),
  
  div(
    style = '
      font-size: 32px;
      font-weight: 900;
      color: #0066cc;
      text-align: center;
    ',
    "Making query for MS1/MS2 data"
  )
),
  
  tags$head(tags$style(HTML("
    .shiny-output-error-validation {
      color: #000 !important;
      font-size: 18px !important;
      font-weight: 800 !important;
      padding: 12px;
    }
    .highlight {
      background-color: #FFFFFF;
      border: 2px solid black;
      color: black;
      padding: 8px;
      border-radius: 8px;
      font-weight: bold;
    }
  "))),
  
  theme = shinytheme("flatly"), 
  setBackgroundColor(color = c("azure", "azure"), gradient = "linear", direction = "bottom"),
  
  sidebarLayout(
    sidebarPanel(
      h4("General settings"),
      radioButtons("plot_engine", "Plot Style:", 
                   choices = c("Static" = "static", "Interactive" = "plotly"), 
                   inline = TRUE),
      conditionalPanel(
        condition = "input.plot_engine == 'static'",
        numericInput(
          "spectrum_label_n",
          "Number of labeled peaks (per spectrum):",
          value = 10, min = 0, step = 1
        )
      ),
      textInput("compound_name", "Compound name / file basename:",
                value = "Compound_X"),
      numericInput("parent_mass", "Parent mass (m/z):",
                   value = 270.144073, min = 0, step = 0.0001),
      numericInput("charge", "Charge:",
                   value = 1, step = 1),
      
      hr(),
      h4("MS1 spectrum input"),
      radioButtons(
        "ms1_input_type", "MS1 input type:",
        choices = c("Paste text" = "paste", "Upload txt/csv/tsv" = "upload"),
        selected = "paste"
      ),
      conditionalPanel(
        "input.ms1_input_type == 'paste'",
        tags$small("Paste two columns: m/z intensity, separated by space or tab, one peak per line."),
        textAreaInput("ms1_text", NULL, rows = 8, placeholder = "e.g.\n270.1440 12345\n269.1402 5678")
      ),
      conditionalPanel(
        "input.ms1_input_type == 'upload'",
        fileInput("ms1_file", "Upload MS1 file:",
                  accept = c(".txt", ".csv", ".tsv"))
      ),
      h4("MS1 filtering"),
      checkboxInput("filter_ms1",
                    "Enable MS1 filtering (parent mass +/- tolerance)",
                    value = FALSE),

      conditionalPanel(
        "input.filter_ms1 == true",
        numericInput("ms1_tol",
                     "MS1 tolerance around parent mass (+/- Da):",
                     value = 10, min = 0, step = 1)
      ),
      checkboxInput("filter_ms1_pct",
              "Filter MS1 by relative intensity (%)",
              value = FALSE),
     conditionalPanel(
              "input.filter_ms1_pct == true",
           numericInput("ms1_pct",
               "Keep MS1 peaks ≥ this % of max MS1 intensity:",
               value = 1, min = 0, max = 100, step = 1)
         ),
      
      hr(),
      h4("MS2 spectrum input"),
      radioButtons(
        "ms2_input_type", "MS2 input type:",
        choices = c("Paste text" = "paste", "Upload txt/csv/tsv" = "upload"),
        selected = "paste"
      ),
      conditionalPanel(
        "input.ms2_input_type == 'paste'",
        tags$small("Paste two columns: m/z intensity, separated by space or tab, one peak per line."),
        textAreaInput("ms2_text", NULL, rows = 8, placeholder = "e.g.\n150.0712 5000\n120.0550 3000")
      ),
      conditionalPanel(
        "input.ms2_input_type == 'upload'",
        fileInput("ms2_file", "Upload MS2 file:",
                  accept = c(".txt", ".csv", ".tsv"))
      ),
      
     h4("MS2 filtering"),
      checkboxInput("filter_ms2",
                    "Filter MS2 by m/z (<= parent mass + tolerance)",
                    value = FALSE),

      conditionalPanel(
        "input.filter_ms2 == true",
        numericInput("ms2_tol",
                     "MS2 tolerance above parent mass (Da):",
                     value = 10, min = 0, step = 1)
      ),
      
      checkboxInput("filter_ms2_pct",
                    "Filter MS2 by relative intensity (%)",
                    value = FALSE),
      conditionalPanel(
        "input.filter_ms2_pct == true",
        numericInput("ms2_pct",
                     "Keep peaks ≥ this % of max MS2 intensity:",
                     value = 1, min = 0, max = 100, step = 1)
      ),
      
      hr(),
      h4("Reference Spectra"),
      tags$small("Upload reference spectrum as txt/csv/tsv with m/z and intensity."),
      fileInput("spectra_file", "", accept = c(".csv", ".txt", ".tsv")),
     
      hr(),
      downloadButton("download_ms", "Download .ms file", class = "btn-success"),
     br(), br(),
     downloadButton("download_mgf", "Download .mgf file", class = "btn-success")
    ),
    
        mainPanel(
        tabsetPanel(
        tabPanel("MS1 spectrum",
                 uiOutput("ms1_plot_ui")%>% withSpinner(color="#0066cc"), 
                 br(), br(),  
                 DTOutput("ms1_table")                      
        ),
        tabPanel("MS2 spectrum",
                 uiOutput("ms2_plot_ui")%>% withSpinner(color="#0066cc"), 
                 br(), br(),  
                 DTOutput("ms2_table")
        ),
        tabPanel("Mirror & Similarity",
        br(),
         # Custom CSS to fix the alignment and spacing
         tags$head(
           tags$style(HTML("
             .inline-input .form-group { display: flex; align-items: center; margin-bottom: 5px; }
             .inline-input label { margin-right: 10px; margin-bottom: 0; white-space: nowrap; min-width: 90px; }
             .stats-box { min-width: 120px !important; }
             .sim-container { display: flex; justify-content: space-around; align-items: center; }
           "))
         ),
         wellPanel(
           fluidRow(
             # Column 1: Source and PPM
             column(3, 
       radioButtons(
         "mirror_source",
         "Use MS2:",
         choices = c("Filtered" = "filtered", "Raw" = "raw"),
         inline = TRUE
       ),

       radioButtons(
         "sim_tol_unit",
         "Match tolerance unit:",
         choices = c("ppm" = "ppm", "Da" = "da"),
         selected = "ppm",
         inline = TRUE
       ),

       conditionalPanel(
         condition = "input.sim_tol_unit == 'ppm'",
         numericInput(
           "sim_ppm",
           "Match Tol (ppm):",
           value = 10,
           min = 0,
           step = 1
         )
       ),

       conditionalPanel(
         condition = "input.sim_tol_unit == 'da'",
         numericInput(
           "sim_da",
           "Match Tol (Da):",
           value = 0.01,
           min = 0,
           step = 0.001
         )
       ),
       prettyCheckbox(
         "mirror_highlight_matches",
         "Highlight matched peaks",
         value = FALSE,
         shape = "curve",
         status = "primary",
    animation = "pulse"
       )
),
             # Column 2: Weights and Stats (Fixed Labels)
             column(4, class = "inline-input",
                    numericInput("sim_m", "m (mz weight):", value = 0, step = 0.1),
                    numericInput("sim_n", "n (int weight):", value = 0.5, step = 0.1),
                    div(style="display:flex; align-items:center;",
                        tags$b("Matched/Total: ", style="margin-right:10px;"),
                        div(class = "highlight-mini stats-box", textOutput("match_stats", inline = TRUE))
                    )
             ),
             actionButton(inputId = "btn", 
                label = "?", 
                class = "btn-primary btn-s"),
          bsTooltip("btn", 
          title = paste0("<b>For Dot Product calculation via <em>", as.character(package_link("MsCoreUtils")), "</em> package</b><br>Most commonly m = 0 and n = 0.5 are used<br>NIST Library Search uses m = 3 and n = 0.6<br>MassBank uses m = 2 and n = 0.5<br>"), "right", trigger = "click", options = list(container = "body")
          ),
             # Column 3 & 4: Scores (Closer together)
             column(5,
                    div(class = "sim-container",
                        div(style="text-align:center;",
                            div(tags$b("GNPS Score")),
                            div(class = "highlight-mini", style="border-color: #104E8B; width: 80px;", textOutput("sim_gnps"))
                        ),
                        div(style="text-align:center;",
                            div(tags$b("Dot Product")),
                            div(class = "highlight-mini", style="border-color: #8B1A1A; width: 80px;", textOutput("sim_dot"))
                        )
                    )
             )
           ),
          tags$small("Calculation is based on the ", package_link("MsCoreUtils"), " R package.")
         ),
         uiOutput("mirror_plot_ui") %>% withSpinner(color="#0066cc"),
        ),
        tabPanel("Raw .ms", verbatimTextOutput("preview_ms")),
        tabPanel("Mass & Pattern",
                 br(),
                 wellPanel(
                   fluidRow(
                     column(3, textInput("envipat_formula", "Formula:", value = "C15H10O7")),
                     column(3, selectInput("envipat_adduct", "Select Adduct:",
            choices = list(
              "Positive Adducts" = c(
                "[M+H]+"     = "[M+H]+",
                "[M+Na]+"    = "[M+Na]+",
                "[M+K]+"     = "[M+K]+",
                "[M+NH4]+"   = "[M+NH4]+",
                "M+"         = "M+",
                "[M+2H]2+"   = "[M+2H]2+",
                "[2M+H]+"    = "[2M+H]+",
                "[M+2Na]2+"  = "[M+2Na]2+",
                "[M+2K]2+"   = "[M+2K]2+",
                "[M+H+K]2+"  = "[M+H+K]2+",
                "[M+H+Na]2+" = "[M+H+Na]2+",
                "[M+ACN+H]+" = "[M+ACN+H]+"
              ),
              "Negative Adducts" = c(
                "[M-H]-"     = "[M-H]-",
                "[M+Cl]-"    = "[M+Cl]-",
                "[M+Br]-"    = "[M+Br]-",
                "M-"         = "M-",
                "[M-2H]2-"   = "[M-2H]2-",
                "[2M-H]-"    = "[2M-H]-",
                "[M+FA-H]-"  = "[M+FA-H]-",  
                "[M+Hac-H]-" = "[M+Hac-H]-"
              )
            ))),
                     column(3, numericInput("envipat_threshold", "Rel. Abundance Threshold (%):", 
                                            value = 0.1, min = 0, step = 0.1)),
                     column(3, actionButton("calc_envipat", "Run", 
                                            class = "btn-info", 
                                            style = "margin-top: 25px; width: 100%; font-weight: bold;"))
                   ),
                   tags$small("Note: Type standard element symbols (e.g., C6H12O6). Case sensitive. Calculation is based on the ", package_link("enviPat"), " R package.")
                 ),
                 fluidRow(
                   column(12, 
                     div(style = "display: flex; align-items: center; justify-content: center; margin-bottom: 15px;",
                         tags$b("Monoisotopic m/z: ", style = "margin-right: 10px; font-size: 18px; color: #2c3e50;"),
                         textInput("mono_mass_out", label = NULL, value = "", width = "150px"),
                         actionButton("copy_mass", "Copy", icon = icon("clipboard"), 
                                      style = "margin-left: 10px; margin-bottom: 15px; background-color: #2c3e50; color: white;")
                     )
                   )
                 ),
                 plotlyOutput("envipat_plot", height = "500px") %>% withSpinner(),
                 br(),
                 DTOutput("envipat_table")
        ),
        tabPanel("Adduct Calculator",
         br(),
         wellPanel(
  radioButtons(
    "input_type", "Parent mass is:",
    choices = c(
      "Adduct (M+H / M-H)" = "adduct",
      "Neutral mass (M)" = "neutral"
    ),
    inline = TRUE
  ),

  radioButtons(
    "adduct_source", "Adduct list:",
    choices = c(
      "MetaboCoreUtils" = "metabocoreutils",
      "MetaboCensoR" = "metabocensor",
      "Custom CSV" = "custom"
    ),
    selected = "metabocensor",
    inline = TRUE
  ),

  conditionalPanel(
    condition = "input.adduct_source == 'custom'",

    fileInput(
      "custom_adduct_file",
      "Upload adduct list (CSV):",
      accept = ".csv"
    ),

    helpText(
      "Required columns: Name, Charge, Mult, Mass. ",
      "Optional column: Ion_mode (positive or negative).",
      HTML("<i class='fa fa-info-circle'></i> Check examples in <a href='https://github.com/plyush1993/MetaboCensoR/blob/main/AdductLists.md' target='_blank'>GitHub</a>.")
    )
  ),

  conditionalPanel(
    condition = "input.adduct_source == 'metabocoreutils'",
    helpText("Adducts are calculated using ", package_link("MetaboCoreUtils"), ".")
  ),

  conditionalPanel(
    condition = "input.adduct_source == 'metabocensor'",

    helpText(
      package_link("MetaboCensoR"), " combines adduct lists from ",
      package_link("nontarget"), ", ", package_link("enviPat"), ", ",
      package_link("MetaboCoreUtils"), " and ", package_link("MS1FA"), "."
    )
  ),

  helpText(
    "Parent mass and charge are defined in the left sidebar. ",
    "Use +1 for positive mode and -1 for negative mode."
  )
),
         fluidRow(
           column(12, 
                  div(style = "display: flex; align-items: center; justify-content: center; margin-bottom: 15px;",
                      tags$b("Calculated Neutral Mass (M): ", style = "margin-right: 10px; font-size: 18px; color: #2c3e50;"),
                      textInput("neutral_mass_display", label = NULL, value = "", width = "150px"),
                      actionButton("copy_neutral_mass", "Copy", icon = icon("clipboard"), 
                                   style = "margin-left: 10px; margin-bottom: 15px; background-color: #2c3e50; color: white;")
                  )
           )
         ),
         DTOutput("adduct_table") %>% withSpinner()
),

tabPanel(
  "Formula Finder",

  br(),

  h3(
    class = "highlight",
    "Find Formula by Accurate Mass"
  ),

  br(),

  wellPanel(

    radioButtons(
      "rdisop_input_type",
      "Input mass is:",
      choices = c(
        "Neutral mass (M)" = "neutral",
        "Adduct ([M+H]+ / [M-H]-)" = "adduct"
      ),
      selected = "neutral",
      inline = TRUE
    ),

    fluidRow(

      column(
        3,
        numericInput(
          "rdisop_mass",
          "Mass / m/z:",
          value = 180.063388,
          step = 0.0001
        )
      ),

      column(
        3,
        numericInput(
          "rdisop_ppm",
          "PPM Tolerance:",
          value = 5,
          min = 0.1,
          step = 0.1
        )
      ),

      column(
        6,
        textInput(
          "rdisop_elements_custom",
          "Allowed Elements (comma separated):",
          value = "C, H, N, O"
        )
      )
    ),

    helpText(
      tagList(
        "Charge for adduct input is defined in the left sidebar. ",
        "Only +1 for [M+H]+ and -1 for [M-H]- are supported. ",
        "Calculation is based on the ", package_link("Rdisop"), " R package."
      )
    ),

    br(),

    div(
      style = "text-align: center;",

      actionButton(
        "run_rdisop",
        "Generate Formulas",
        class = "btn-info",
        width = "30%"
      )
    )
  ),

  DTOutput("rdisop_table") %>%
    withSpinner(color = "#0066cc"),

  tags$hr(
    style = paste0(
      "border-top: 3px solid #0066cc;",
      "margin-top: 35px;",
      "margin-bottom: 30px;"
    )
  ),

  h3(
    class = "highlight",
    "Find Formula by Isotopic Pattern"
  ),

  br(),

  wellPanel(
    fluidRow(
      column(
        4,
        numericInput(
          "rdisop_iso_ppm",
          "PPM Tolerance:",
          value = 5,
          min = 0.1,
          step = 0.1
        )
      ),

      column(
        8,
        textInput(
          "rdisop_iso_elements_custom",
          "Allowed Elements (comma separated):",
          value = "C, H, N, O"
        )
      )
    ),

    div(
      class = "alert alert-warning",

      style = paste0(
        "font-size: 15px;",
        "font-weight: 600;",
        "margin-top: 10px;",
        "margin-bottom: 12px;"
      ),

      tags$b("Important: "),

      paste0(
        "this calculation uses the current filtered MS1 spectrum from ",
        "the left sidebar. Use the MS1 m/z and relative-intensity filters ",
        "to keep only one suspected isotopic pattern, such as M, M+1 and ",
        "M+2. Remove unrelated compounds, other adducts, fragments and ",
        "noise peaks before running the prediction."
      )
    ),

    helpText(
      tagList(
        "Charge is taken from the left sidebar. ",
        "Use Charge = 0 to allow ", package_link("Rdisop"), " charge auto-detection. ",
        "Calculation is based on the ", package_link("Rdisop"), " R package."
      )
    ),

    br(),

    div(
      style = "text-align: center;",

      actionButton(
        "run_rdisop_iso",
        "Generate Formulas",
        class = "btn-info",
        width = "45%"
      )
    )
  ),

  h4(
    "Current Filtered MS1 Used for Prediction",
    style = "
      font-weight: bold;
      color: #2c3e50;
      margin-top: 20px;
    "
  ),

  DTOutput("rdisop_iso_ms1_table") %>%
    withSpinner(color = "#0066cc"),

  br(),

  h4(
    "Formula Candidates from Isotopic Pattern",
    style = "
      font-weight: bold;
      color: #2c3e50;
      margin-top: 20px;
    "
  ),

  DTOutput("rdisop_iso_table") %>%
    withSpinner(color = "#0066cc")
),

tabPanel("Interpret MS1",
  br(),
  conditionalPanel("input.ims_tab == 'loss'",
    wellPanel(
      tags$b(textOutput("ims_status", inline = TRUE)),
      helpText("Set Charge in the sidebar to +1 for positive ESI or -1 for negative ESI. "),
      fluidRow(
        column(5, selectInput("ims_source", "Neutral loss list",
          c("InterpretMSSpectrum (ESI)" = "esi", "MetaboCensoR" = "mc", "Custom CSV" = "csv"), selected = "mc")),
        column(3, numericInput("ims_tol", "Loss tolerance (mDa)", 2, min = 0.001, step = 0.1)),
        column(4, conditionalPanel("input.ims_source == 'csv'",
          fileInput("ims_csv", "MetaboCensoR-format CSV", accept = ".csv")))),
      conditionalPanel("input.ims_source == 'esi'",
        helpText(package_link("InterpretMSSpectrum"), " uses its positive ESI list in both modes.")),
      conditionalPanel("input.ims_source != 'esi'",
        helpText(package_link("MetaboCensoR"), " format requires Accurate Mass, Neutral Loss, Formula, Pos and Neg. ", HTML("<i class='fa fa-info-circle'></i> Check examples in <a href='https://github.com/plyush1993/MetaboCensoR/blob/main/NeutralLossesLists.md' target='_blank'>GitHub</a>."),
                 "Use + to include and - to exclude a loss in each mode. Use singly charged differences only. ",
                 "Masses use the precision supplied in the list.")),
      helpText("2 mDa = 0.002 Da. Rerun after changing inputs.")
    )
  ),
  tabsetPanel(id = "ims_tab",
    tabPanel("Adducts", value = "adduct",
br(),
         wellPanel(
           fluidRow(
             column(4, 
                    p(tags$b("About:"), "This algorithm evaluates provided MS1 specta clusters to propose the most likely neutral mass and identifies adducts/isotopes automatically. Calculation is based on the ", package_link("InterpretMSSpectrum"), " R package."),
             ),
             column(3, 
                    radioButtons("fm_ionmode", "Ion Mode:", 
                                 choices = c("Positive" = "positive", "Negative" = "negative"), 
                                 inline = TRUE)
             ),
             column(2, 
                    numericInput("fm_ppm", "PPM Tol:", value = 5, min = 0.1, step = 1)
             ),
             column(2, 
                    numericInput("fm_abs", "Da Tol:", value = 0.01, min = 0.000001, step = 0.001)
             ),
             column(2, 
                    div(style = "text-align: center;", actionButton("run_findmain", "Run", 
                                 class = "btn-info", style = "margin-top:25px; width:100%; font-weight:bold;"))
             )
           )
         ),
         fluidRow(
           column(12, 
                  h4("Proposed Adducts & Neutral Mass"),
                  plotOutput("fm_plot_main", height = "400px") %>% withSpinner(color="#0066cc")
           )
         ),
         hr(),
         h4("Calculation Summary"),
         DTOutput("fm_summary_table")
),

    tabPanel("Neutral losses", value = "loss",
      br(),
      p("Compare all MS1 peak pairs independently of formula prediction. ",
        "Assumes the same singly charged ion type. A mass match alone does not establish fragmentation."),
      actionButton("ims_match", "Find neutral losses", class = "btn-info"),
      br(), br(),
      textOutput("ims_count"),
      helpText("Error (mDa) = 1000 × (higher m/z − lower m/z − reference mass)."),
      DTOutput("ims_pairs") %>% withSpinner(color = "#0066cc")
    )
  )
),
  tabPanel("Annotate MS2",
    br(),
    wellPanel(
      p("Find candidate elemental formulas for MS2 peaks with ",
        package_link("Spec2Annot"), "."),
      fluidRow(
        column(6, textInput("annot_formula", "Neutral precursor formula (optional)",
                            placeholder = "e.g. C10H12N5O6P", width = "100%")),
        column(3, numericInput("annot_ppm", "Tolerance (ppm)",
                               value = 5, min = 0.1, step = 0.1, width = "100%")),
        column(3, actionButton("run_annot_ms2", "Annotate MS2",
                               class = "btn-info",
                               style = "margin-top:25px; width:100%; font-weight:bold;"))
      ),
      helpText("Providing a neutral formula limits the elements and atom counts ",
               "searched and can speed up annotation. Leave it blank if unknown. ",
               "For a formula-constrained search, ", package_link("Spec2Annot"),
               " assumes [M+H]+ or [M-H]-."),
      tags$b(textOutput("annot_ms2_status", inline = TRUE)),
      helpText("Set polarity with the sign of Charge in the sidebar. ",
               "Fragment ions are treated as singly charged.")
    ),
    h4("Candidate fragment formulas"),
    textOutput("annot_ms2_summary"),
    helpText("Slashes separate candidates in the same order across columns. ",
             "A blank formula means no match within tolerance."),
    DTOutput("annot_ms2_table") %>% withSpinner(color = "#0066cc")
  ),

  tabPanel("Mass Error",
         br(),
         fluidRow(
           # Panel A: Range Calculator
           column(6, 
                  wellPanel(
                    style = "border-left: 5px solid #0066cc; padding: 15px;",
                    h4("1. Tolerance Range Calculator"),
                    fluidRow(
  column(6, numericInput("range_m", "Target m/z:", value = 270.14407, step = 0.0001)),
  column(
    6,
    radioButtons(
      "range_tol_unit",
      "Tolerance unit:",
      choices = c("ppm" = "ppm", "Da" = "da"),
      selected = "ppm",
      inline = TRUE
    ),

    conditionalPanel(
      condition = "input.range_tol_unit == 'ppm'",
      numericInput("range_ppm", "Tolerance (ppm):", value = 5, min = 0)
    ),

    conditionalPanel(
      condition = "input.range_tol_unit == 'da'",
      numericInput("range_da", "Tolerance (Da):", value = 0.01, min = 0, step = 0.001)
    )
  )
),
                    hr(style = "margin: 10px 0;"),
                    # Tightened outputs
                    div(class = "mass-err-label", tags$b("Lower Bound:")),
                    div(class = "highlight-mini", textOutput("res_lower", inline = TRUE)),
                    
                    div(class = "mass-err-label", style="margin-top:10px;", tags$b("Upper Bound:")),
                    div(class = "highlight-mini", textOutput("res_upper", inline = TRUE)),
                    
                    div(class = "mass-err-label", style="margin-top:10px;", tags$b("Total Delta (Da):")),
                    div(class = "highlight-mini", style="border-color: #0066cc;", textOutput("res_delta", inline = TRUE))
                  )
           ),
           # Panel B: PPM Error Calculator
           column(6, 
                  wellPanel(
                    style = "border-left: 5px solid #e74c3c; padding: 15px;",
                    h4("2. Specific Mass Error"),
                    numericInput("obs_mass", "Observed m/z:", value = 270.14407, step = 0.0001),
                    numericInput("theo_mass", "Theoretical m/z:", value = 270.14352, step = 0.0001),
                    radioButtons(
  "err_unit",
  "Error unit:",
  choices = c("ppm" = "ppm", "Da" = "da"),
  selected = "ppm",
  inline = TRUE
),
                    hr(style = "margin: 10px 0;"),
                    div(style = "text-align: center;",
                        div(class = "mass-err-label", tags$b("Calculated Error:")),
                        div(class = "highlight-mini", 
                            style = "border: 2px solid #e74c3c; font-size: 18px;", 
                            textOutput("res_ppm_err", inline = TRUE)
                        )
                    )
                  )
           )
         )
)


      )
    )
  )
)

# ----------------------------- Server -------------------------------------
server <- function(input, output, session) {
  
  download_base_name <- reactive({
  nm <- trimws(as.character(input$compound_name))

  if (is.null(nm) || !length(nm) || is.na(nm) || !nzchar(nm)) {
    nm <- "Compound_X"
  }

  # Replace characters that Windows does not allow in filenames
  gsub('[<>:"/\\\\|?*]', "_", nm)
})
  
 parse_spectrum <- function(input_type, text_value, file_input, label = "MS") {

    if (input_type == "paste") {
      validate(
        need(
          !is.null(text_value) && nzchar(trimws(text_value)),
          paste0("No ", label, " spectrum provided. Please paste m/z and intensity values.")
        )
      )
      con <- textConnection(text_value)
      on.exit(close(con), add = TRUE)
      df <- tryCatch(
        read.table(con, header = FALSE, fill = TRUE),
        error = function(e) NULL
      )
    } else {
      validate(
        need(
          !is.null(file_input),
          paste0("No ", label, " file uploaded. Please upload a txt/csv/tsv file.")
        )
      )
      
      # Check file extension to route to the correct reader
      ext <- tolower(tools::file_ext(file_input$name))
      
      df <- tryCatch({
        if (ext == "csv") {
          read.csv(file_input$datapath, header = FALSE)
        } else {
          read.table(file_input$datapath, header = FALSE, fill = TRUE)
        }
      }, error = function(e) NULL)
    }
    
    validate(
      need(!is.null(df), paste0("Unable to read ", label, " spectrum. Check file format.")),
      need(ncol(df) >= 2, paste0(label, " spectrum must have at least 2 columns: m/z and intensity."))
    )
    
    df <- df[, 1:2, drop = FALSE]
    colnames(df) <- c("mz", "intensity")
    
    # Force to numeric (this safely removes accidental text headers by turning them into NAs)
    df$mz <- suppressWarnings(as.numeric(df$mz))
    df$intensity <- suppressWarnings(as.numeric(df$intensity))
    
    # Drop any rows that became NA (headers, empty lines, text artifacts)
    df <- df[!is.na(df$mz) & !is.na(df$intensity), , drop = FALSE]
    
    validate(
      need(nrow(df) > 0, paste0(label, " spectrum is empty or invalid. Ensure numeric m/z and intensity values."))
    )
    
    return(df)
  }

  ms1_data <- reactive({
    parse_spectrum(input$ms1_input_type, input$ms1_text, input$ms1_file, label = "MS1")
  })
  
  ms2_data <- reactive({
    parse_spectrum(input$ms2_input_type, input$ms2_text, input$ms2_file, label = "MS2")
  })
  
ms1_filtered <- reactive({
  df <- ms1_data()
  
  if (isTRUE(input$filter_ms1)) {
    req(input$parent_mass)
    
    tol <- input$ms1_tol
    if (is.null(tol) || is.na(tol) || tol < 0) tol <- 0
    
    center <- input$parent_mass
    lower  <- max(0, center - tol)
    upper  <- center + tol
    
    df <- df[df$mz >= lower & df$mz <= upper, , drop = FALSE]
  }
  
  if (isTRUE(input$filter_ms1_pct) && nrow(df) > 0) {
    pct <- input$ms1_pct
    if (is.null(pct) || is.na(pct) || pct < 0) pct <- 0
    if (pct > 100) pct <- 100
    
    max_int <- max(df$intensity, na.rm = TRUE)
    thr <- max_int * pct / 100
    
    df <- df[df$intensity >= thr, , drop = FALSE]
  }
  
  validate(
    need(
      nrow(df) > 0,
      "MS1 filtering removed all peaks. Try relaxing the m/z tolerance or % intensity threshold, or disable MS1 filters."
    )
  )
  
  df
})
  
  ms2_filtered <- reactive({
    df <- ms2_data()
    
    if (isTRUE(input$filter_ms2)) {
      req(input$parent_mass)
      
      tol <- input$ms2_tol
      if (is.null(tol) || is.na(tol) || tol < 0) tol <- 0
      
      max_mz <- input$parent_mass + tol
      df <- df[df$mz <= max_mz, , drop = FALSE]
    }
    
    if (isTRUE(input$filter_ms2_pct) && nrow(df) > 0) {
      pct <- input$ms2_pct
      if (is.null(pct) || is.na(pct) || pct < 0) pct <- 0
      if (pct > 100) pct <- 100
      
      max_int <- max(df$intensity, na.rm = TRUE)
      thr <- max_int * pct / 100
      
      df <- df[df$intensity >= thr, , drop = FALSE]
    }
    
    validate(
      need(
        nrow(df) > 0,
        "MS2 filtering removed all peaks. Try lowering the % threshold or tolerance, or disable MS2 filters."
      )
    )
    
    df
  })

  lib_ms2_data <- reactive({
  validate(
    need(input$spectra_file,
         "Upload a reference MS2 file (txt/csv/tsv) in the sidebar.")
  )
  
  # Check file extension
  ext <- tolower(tools::file_ext(input$spectra_file$name))
  
  df <- tryCatch({
    if (ext == "csv") {
      read.csv(input$spectra_file$datapath, header = FALSE)
    } else if (ext == "tsv") {
      read.delim(input$spectra_file$datapath, header = FALSE)
    } else {
      # Fallback for .txt or other formats (handles spaces/tabs dynamically)
      read.table(input$spectra_file$datapath, header = FALSE, fill = TRUE)
    }
  }, error = function(e) NULL)
  
  validate(
    need(!is.null(df), "Unable to read reference MS2 file. Check the format."),
    need(ncol(df) >= 2, "Reference file must have at least 2 columns: m/z and intensity.")
  )
  
  # Grab the first two columns blindly (ignoring whatever the user named them)
  df <- df[, 1:2, drop = FALSE]
  colnames(df) <- c("mz", "intensity")
  
  # Force numeric and eat the headers/text
  df$mz        <- suppressWarnings(as.numeric(df$mz))
  df$intensity <- suppressWarnings(as.numeric(df$intensity))
  
  # Drop rows that became NA
  df <- df[!is.na(df$mz) & !is.na(df$intensity), , drop = FALSE]
  
  validate(
    need(nrow(df) > 0, "Reference MS2 spectrum is empty or invalid. Ensure numeric m/z and intensity values.")
  )
  
  return(df)
})

  top_label_peaks <- function(df, intensity_col = "intensity") {
  n <- input$spectrum_label_n
  if (is.null(n) || !is.finite(n)) n <- 10L
  n <- max(0L, as.integer(n))

  idx <- order(abs(df[[intensity_col]]), decreasing = TRUE)
  df[head(idx, n), , drop = FALSE]
}  
  
  mirror_data_prep <- reactive({
  df_s <- ms2_for_mirror()
  validate(need(nrow(df_s) > 0, "MS2 spectrum has no peaks to show in mirror plot."))
  df_ref <- lib_ms2_data()
  
  max_s   <- max(df_s$intensity,   na.rm = TRUE)
  max_ref <- max(df_ref$intensity, na.rm = TRUE)
  validate(
    need(is.finite(max_s)   && max_s   > 0, "MS2 intensities are zero or NA."),
    need(is.finite(max_ref) && max_ref > 0, "Reference MS2 intensities are zero or NA.")
  )
  
  df_s$rel   <- 100 * df_s$intensity   / max_s
  df_ref$rel <- 100 * df_ref$intensity / max_ref
  df_ref$rel <- -df_ref$rel
  
  df_s$type   <- "Sample"
  df_ref$type <- "Reference"
  
  if (!"rt" %in% colnames(df_ref)) df_ref$rt <- NA
  if (!"rt" %in% colnames(df_s)) df_s$rt <- NA
  
  rbind(
    df_s[, c("mz", "intensity", "rt", "rel", "type")],
    df_ref[, c("mz", "intensity", "rt", "rel", "type")]
  )
})
    
  output$mirror_plot <- renderPlot({
  df_s <- ms2_for_mirror()
  validate(
    need(nrow(df_s) > 0, "MS2 spectrum has no peaks to show in mirror plot.")
  )
  
  df_s$mz        <- suppressWarnings(as.numeric(df_s$mz))
  df_s$intensity <- suppressWarnings(as.numeric(df_s$intensity))
  df_s <- df_s[is.finite(df_s$mz) & is.finite(df_s$intensity), , drop = FALSE]
  validate(
    need(nrow(df_s) > 0, "MS2 spectrum is empty after cleaning (NA / non-numeric values removed).")
  )
  
  df_ref <- lib_ms2_data()
  
  max_s   <- max(df_s$intensity,   na.rm = TRUE)
  max_ref <- max(df_ref$intensity, na.rm = TRUE)
  
  validate(
    need(is.finite(max_s)   && max_s   > 0, "MS2 intensities are zero or NA."),
    need(is.finite(max_ref) && max_ref > 0, "Reference MS2 intensities are zero or NA.")
  )
  
  df_s$rel   <- 100 * df_s$intensity   / max_s
  df_ref$rel <- 100 * df_ref$intensity / max_ref
  
  df_ref$rel <- -df_ref$rel
  
  df_s$type   <- "Sample"
  df_ref$type <- "Reference"
  
  df_all <- rbind(df_s, df_ref)
  
  p <- ggplot(df_all, aes(x = mz, xend = mz, y = 0, yend = rel, color = type)) +
    geom_segment(size = 0.8) +
    scale_color_manual(
      name   = "Spectrum",
      values = c(
        "Sample"   = "#104E8B",
        "Reference" = "#8B1A1A"
      )
    ) +
    scale_y_continuous(
      "Relative intensity (%)",
      labels = function(x) abs(x)
    ) +
    labs(
      x = "m/z",
      title = "Mirror spectrum"
    ) +
    theme_minimal(base_size = 16) +
    theme(
      legend.position = "bottom")
  
  p
})

  ms_file_text <- reactive({
    df1 <- ms1_filtered()
    df2 <- ms2_filtered()
    
    validate(
      need(nrow(df1) > 0, "Cannot generate .ms file: MS1 spectrum is empty."),
      need(nrow(df2) > 0, "Cannot generate .ms file: MS2 spectrum is empty.")
    )
    
    req(input$compound_name, input$parent_mass, input$charge)
    
    ms1_lines <- apply(df1, 1, function(r) paste(r[1], r[2]))
    ms2_lines <- apply(df2, 1, function(r) paste(r[1], r[2]))
    
    lines <- c(
      paste0(">compound ", input$compound_name),
      paste0(">parentmass ", input$parent_mass),
      paste0(">charge ", input$charge),
      ">ms1",
      ms1_lines,
      ">ms2",
      ms2_lines
    )
    paste(lines, collapse = "\n")
  })
  
  # --- UI RENDERING SWITCHES ---
  output$ms1_plot_ui <- renderUI({
    if (input$plot_engine == "plotly") plotlyOutput("ms1_plot_plotly", height = "300px")
    else plotOutput("ms1_plot_static", height = "300px")
  })
  
  output$ms2_plot_ui <- renderUI({
    if (input$plot_engine == "plotly") plotlyOutput("ms2_plot_plotly", height = "300px")
    else plotOutput("ms2_plot_static", height = "300px")
  })
  
  output$mirror_plot_ui <- renderUI({
    if (input$plot_engine == "plotly") plotlyOutput("mirror_plot_plotly", height = "600px")
    else plotOutput("mirror_plot_static", height = "600px")
  })

  # --- MS1 PLOTS ---
  output$ms1_plot_static <- renderPlot({
    df <- ms1_filtered()
    validate(need(nrow(df) > 0, "No MS1 peaks to plot."))
    ggplot(df, aes(x = mz, y = intensity)) +
      geom_segment(aes(xend = mz, y = 0, yend = intensity)) +
      ggrepel::geom_text_repel(
        data = top_label_peaks(df),
  aes(label = sprintf("%.4f", mz)),
  size = 3.5,
  box.padding = 0.4,
  point.padding = 0.2,
  min.segment.length = 0,
  max.overlaps = Inf,
  nudge_y = 0.04 * max(df$intensity),
  ylim = c(0, NA),
  seed = 123,
  show.legend = FALSE
) +
scale_y_continuous(
  expand = expansion(mult = c(0.02, 0.18))
) +
      labs(x = "m/z", y = "Intensity", title = "MS1 spectrum") +
      theme_minimal(base_size = 16)
  })
  
  output$ms1_plot_plotly <- renderPlotly({
    df <- ms1_filtered()
    validate(need(nrow(df) > 0, "No MS1 peaks to plot."))
    
    df$mz <- as.numeric(df$mz)
    df$intensity <- as.numeric(df$intensity)
    
    df$hover_txt <- paste0("<b>m/z:</b> ", round(df$mz, 4), "<br><b>Int:</b> ", round(df$intensity, 1))
    
    plot_ly(df) %>%
      add_segments(x = ~mz, xend = ~mz, y = 0, yend = ~intensity, line = list(color = "#2c3e50"), hoverinfo="none") %>%
      add_markers(x = ~mz, y = ~intensity, text = ~hover_txt, hoverinfo = "text", marker = list(color = "#e74c3c", size = 4)) %>%
      layout(title = "MS1 spectrum", xaxis = list(title = "m/z", tickformat=".4f"), yaxis = list(title = "Intensity"), showlegend = FALSE, hovermode = "closest")
  })

  # --- MS2 PLOTS ---
  output$ms2_plot_static <- renderPlot({
    df <- ms2_filtered()
    validate(need(nrow(df) > 0, "No MS2 peaks to plot."))
    ggplot(df, aes(x = mz, y = intensity)) +
      geom_segment(aes(xend = mz, y = 0, yend = intensity)) +
      ggrepel::geom_text_repel(
        data = top_label_peaks(df),
  aes(label = sprintf("%.4f", mz)),
  size = 3.5,
  box.padding = 0.4,
  point.padding = 0.2,
  min.segment.length = 0,
  max.overlaps = Inf,
  nudge_y = 0.04 * max(df$intensity),
  ylim = c(0, NA),
  seed = 123,
  show.legend = FALSE
) +
scale_y_continuous(
  expand = expansion(mult = c(0.02, 0.18))
) +
      labs(x = "m/z", y = "Intensity", title = "MS2 spectrum") +
      theme_minimal(base_size = 16)
  })
  
  output$ms2_plot_plotly <- renderPlotly({
    df <- ms2_filtered()
    validate(need(nrow(df) > 0, "No MS2 peaks to plot."))
    
    df$mz <- as.numeric(df$mz)
    df$intensity <- as.numeric(df$intensity)
    
    df$hover_txt <- paste0("<b>m/z:</b> ", round(df$mz, 4), "<br><b>Int:</b> ", round(df$intensity, 1))
    
    plot_ly(df) %>%
      add_segments(x = ~mz, xend = ~mz, y = 0, yend = ~intensity, line = list(color = "#2c3e50"), hoverinfo="none") %>%
      add_markers(x = ~mz, y = ~intensity, text = ~hover_txt, hoverinfo = "text", marker = list(color = "#e74c3c", size = 4)) %>%
      layout(title = "MS2 spectrum", xaxis = list(title = "m/z", tickformat=".4f"), yaxis = list(title = "Intensity"), showlegend = FALSE, hovermode = "closest")
  })

  # --- MIRROR PLOT PREPARATION (Shared between static and plotly) ---
  ms2_for_mirror <- reactive({
    if (is.null(input$mirror_source) || input$mirror_source == "filtered") {
      ms2_filtered()
    } else {
      ms2_data()
    }
  })
  
  sim_match_tolerance <- reactive({
  unit <- input$sim_tol_unit

  if (is.null(unit) || !nzchar(unit)) {
    unit <- "ppm"
  }

  if (identical(unit, "da")) {
    da <- suppressWarnings(as.numeric(input$sim_da))

    if (is.null(da) || !is.finite(da) || da < 0) {
      da <- 0.01
    }

    list(
      tolerance = da,
      ppm = 0,
      label = paste0(da, " Da")
    )

  } else {
    ppm <- suppressWarnings(as.numeric(input$sim_ppm))

    if (is.null(ppm) || !is.finite(ppm) || ppm < 0) {
      ppm <- 10
    }

    list(
      tolerance = 0,
      ppm = ppm,
      label = paste0(ppm, " ppm")
    )
  }
})
  
  mirror_match_flags <- reactive({
  req(ms2_for_mirror(), lib_ms2_data())

  df_s <- ms2_for_mirror()
  df_ref <- lib_ms2_data()

  samp_mz <- suppressWarnings(as.numeric(df_s$mz))
  ref_mz  <- suppressWarnings(as.numeric(df_ref$mz))

  tol <- sim_match_tolerance()

  # sample peak matched to reference?
  s_to_r <- MsCoreUtils::closest(
    samp_mz,
    ref_mz,
    tolerance = tol$tolerance,
    ppm = tol$ppm
  )

  # reference peak matched to sample?
  r_to_s <- MsCoreUtils::closest(
    ref_mz,
    samp_mz,
    tolerance = tol$tolerance,
    ppm = tol$ppm
  )

  list(
    sample_matched = !is.na(s_to_r),
    ref_matched    = !is.na(r_to_s)
  )
})
  
  mirror_data_prep <- reactive({
  df_s <- ms2_for_mirror()
  validate(need(nrow(df_s) > 0, "MS2 spectrum has no peaks to show in mirror plot."))
  df_ref <- lib_ms2_data()

  max_s   <- max(df_s$intensity,   na.rm = TRUE)
  max_ref <- max(df_ref$intensity, na.rm = TRUE)

  validate(
    need(is.finite(max_s)   && max_s   > 0, "MS2 intensities are zero or NA."),
    need(is.finite(max_ref) && max_ref > 0, "Reference MS2 intensities are zero or NA.")
  )

  df_s$rel   <- 100 * df_s$intensity   / max_s
  df_ref$rel <- 100 * df_ref$intensity / max_ref
  df_ref$rel <- -df_ref$rel

  df_s$type   <- "Sample"
  df_ref$type <- "Reference"

  if (!"rt" %in% colnames(df_ref)) df_ref$rt <- NA
  if (!"rt" %in% colnames(df_s)) df_s$rt <- NA

  # default: all fully visible
  df_s$alpha_val   <- 1
  df_ref$alpha_val <- 1

  # optional highlighting
  if (isTRUE(input$mirror_highlight_matches)) {
    m <- mirror_match_flags()

    df_s$alpha_val   <- ifelse(m$sample_matched, 1.0, 0.2)
    df_ref$alpha_val <- ifelse(m$ref_matched,    1.0, 0.2)
  }

  rbind(
    df_s[, c("mz", "intensity", "rt", "rel", "type", "alpha_val")],
    df_ref[, c("mz", "intensity", "rt", "rel", "type", "alpha_val")]
  )
})

  # --- MIRROR PLOTS ---
  output$mirror_plot_static <- renderPlot({
  df_all <- mirror_data_prep()

  ggplot(
    df_all,
    aes(
      x = mz, xend = mz,
      y = 0, yend = rel,
      color = type, alpha = alpha_val
    )
  ) +
    geom_segment(size = 0.8) +
    ggrepel::geom_text_repel(
      data = top_label_peaks(
  df_all[df_all$type == "Sample", , drop = FALSE],
  intensity_col = "rel"
),
      aes(
        x = mz, y = rel,
        label = sprintf("%.4f", mz),
        color = type, alpha = alpha_val
      ),
      inherit.aes = FALSE,
      size = 3.5,
      box.padding = 0.4,
      point.padding = 0.2,
      min.segment.length = 0,
      max.overlaps = Inf,
      nudge_y = 4,
      ylim = c(0, NA),
      seed = 123,
      show.legend = FALSE
    ) +
    ggrepel::geom_text_repel(
      data = top_label_peaks(
  df_all[df_all$type == "Reference", , drop = FALSE],
  intensity_col = "rel"
),
      aes(
        x = mz, y = rel,
        label = sprintf("%.4f", mz),
        color = type, alpha = alpha_val
      ),
      inherit.aes = FALSE,
      size = 3.5,
      box.padding = 0.4,
      point.padding = 0.2,
      min.segment.length = 0,
      max.overlaps = Inf,
      nudge_y = -4,
      ylim = c(NA, 0),
      seed = 123,
      show.legend = FALSE
    ) +
    scale_color_manual(
      name = "Spectrum",
      values = c("Sample" = "#104E8B", "Reference" = "#8B1A1A")
    ) +
    scale_alpha_identity() +
    scale_y_continuous(
      "Relative intensity (%)",
      labels = abs,
      expand = expansion(mult = c(0.18, 0.18))
    ) +
    labs(
      x = "m/z",
      title = paste0(
        "Mirror spectrum | match tolerance: ",
        sim_match_tolerance()$label
      )
    ) +
    theme_minimal(base_size = 16) +
    theme(legend.position = "bottom")
})
  
  output$mirror_plot_plotly <- renderPlotly({
  df_all <- mirror_data_prep()

  df_all$mz <- as.numeric(df_all$mz)
  df_all$intensity <- as.numeric(df_all$intensity)
  df_all$rel <- as.numeric(df_all$rel)

  df_s <- df_all[df_all$type == "Sample", ]
  df_ref <- df_all[df_all$type == "Reference", ]

  df_s$hover_txt <- paste0(
    "<b>m/z:</b> ", round(df_s$mz, 4),
    "<br><b>Rel Int:</b> ", round(df_s$rel, 1), "%",
    "<br><b>Abs Int:</b> ", round(df_s$intensity, 1)
  )

  df_ref$hover_txt <- paste0(
    "<b>m/z:</b> ", round(df_ref$mz, 4),
    "<br><b>Rel Int:</b> ", round(abs(df_ref$rel), 1), "%",
    "<br><b>Abs Int:</b> ", round(df_ref$intensity, 1)
  )

  if (isTRUE(input$mirror_highlight_matches)) {
    df_s_full <- df_s[df_s$alpha_val == 1.0, , drop = FALSE]
    df_s_fade <- df_s[df_s$alpha_val < 1.0, , drop = FALSE]

    df_r_full <- df_ref[df_ref$alpha_val == 1.0, , drop = FALSE]
    df_r_fade <- df_ref[df_ref$alpha_val < 1.0, , drop = FALSE]
  } else {
    df_s_full <- df_s
    df_s_fade <- df_s[0, , drop = FALSE]

    df_r_full <- df_ref
    df_r_fade <- df_ref[0, , drop = FALSE]
  }

  add_trace_block <- function(p, dat, col, nm, opacity = 1) {
    if (!nrow(dat)) return(p)

    p %>%
      add_segments(
        data = dat,
        x = ~mz, xend = ~mz,
        y = 0, yend = ~rel,
        line = list(color = col, width = 2),
        opacity = opacity,
        hoverinfo = "none",
        name = nm,
        showlegend = FALSE
      ) %>%
      add_markers(
        data = dat,
        x = ~mz,
        y = ~rel,
        marker = list(color = col, size = 4),
        opacity = opacity,
        text = ~hover_txt,
        hoverinfo = "text",
        name = nm,
        showlegend = FALSE
      )
  }

  p <- plot_ly()

  p <- add_trace_block(p, df_s_fade, "#104E8B", "Sample", opacity = 0.2)
  p <- add_trace_block(p, df_r_fade, "#8B1A1A", "Reference", opacity = 0.2)

  p <- add_trace_block(p, df_s_full, "#104E8B", "Sample", opacity = 1.0)
  p <- add_trace_block(p, df_r_full, "#8B1A1A", "Reference", opacity = 1.0)

  p %>%
    layout(
      title = paste0("Mirror spectrum | match tolerance: ", sim_match_tolerance()$label),
      xaxis = list(title = "m/z"),
      yaxis = list(
        title = "Relative intensity (%)",
        tickmode = "array",
        tickvals = seq(-100, 100, 25),
        ticktext = abs(seq(-100, 100, 25))
      ),
      hovermode = "closest"
    )
})
  
  output$ms1_table <- renderDT({
    df <- ms1_filtered()
    validate(
      need(nrow(df) > 0, "No MS1 peaks to show in table.")
    )
    
    datatable(
      df,
      extensions = c("Buttons"),
      rownames  = FALSE,
      options   = list(
        dom = "Blfrtip",
        pageLength = 10,
        lengthMenu = list(
          c(10, 50, 100, -1),
          c("10", "50", "100", "All")
        ),
        buttons = list(
          list(
            extend = "copy",
            text   = "Copy",
            title  = NULL,
            header = FALSE,
            exportOptions = list(
              modifier = list(page = "all")
            )
          ),
          list(
            extend = "copy",
            text   = "Copy", 
            title  = NULL,
            header = FALSE,
            exportOptions = list(
              modifier = list(page = "all")
            ),
            customize = JS("function(data) { return data.replace(/\\t/g, ' ').trim(); }")
          ),
          list(
            extend = "csvHtml5",
            text   = "Download CSV",
            filename = JS(
              "function() {
                 var base = $('#compound_name').val() || 'compound';
                 return base + '_MS1';
               }"
            ),
            exportOptions = list(
              modifier = list(page = "all")
            )
          )
        )
      )
    )
  }, server = FALSE)
  
  output$ms2_table <- renderDT({
    df <- ms2_filtered()
    validate(
      need(nrow(df) > 0, "No MS2 peaks to show in table.")
    )
    
    datatable(
      df,
      extensions = c("Buttons"),
      rownames  = FALSE,
      options   = list(
        dom = "Blfrtip",
        pageLength = 10,
        lengthMenu = list(
          c(10, 50, 100, -1),
          c("10", "50", "100", "All")
        ),
        buttons = list(
          list(
            extend = "copy",
            text   = "Copy",
            title  = NULL,
            header = FALSE,
            exportOptions = list(
              modifier = list(page = "all")
            )
          ),
          list(
            extend = "copy",
            text   = "Copy", 
            title  = NULL,
            header = FALSE,
            exportOptions = list(
              modifier = list(page = "all")
            ),
            customize = JS("function(data) { return data.replace(/\\t/g, ' ').trim(); }")
          ),
          list(
            extend = "csvHtml5",
            text   = "Download CSV",
            filename = JS(
              "function() {
                 var base = $('#compound_name').val() || 'compound';
                 return base + '_MS2';
               }"
            ),
            exportOptions = list(
              modifier = list(page = "all")
            )
          )
        )
      )
    )
  }, server = FALSE)
  
  output$preview_ms <- renderText({
    ms_file_text()
  })
  
  output$download_ms <- downloadHandler(
    filename = function() {
      nm <- input$compound_name
      if (is.null(nm) || !nzchar(nm)) nm <- "compound"
      paste0(nm, ".ms")
    },
    content = function(file) {
      txt <- ms_file_text()
      writeLines(txt, file)
    }
  )
  
 output$download_mgf <- downloadHandler(
    filename = function() {
      nm <- input$compound_name
      if (is.null(nm) || !nzchar(nm)) nm <- "compound"
      paste0(nm, ".mgf")
    },
    content = function(file) {
      df1 <- ms1_filtered()
      df2 <- ms2_filtered()
      
      if (!is.data.frame(df1) || nrow(df1) == 0) {
        stop("Cannot generate MGF: MS1 spectrum is empty.")
      }
      if (!is.data.frame(df2) || nrow(df2) == 0) {
        stop("Cannot generate MGF: MS2 spectrum is empty.")
      }
      
      sp_df <- S4Vectors::DataFrame(
        msLevel         = c(1L, 2L),
        rtime           = c(NA_real_, NA_real_),
        precursorMz     = c(as.numeric(input$parent_mass), as.numeric(input$parent_mass)),
        precursorCharge = c(as.integer(input$charge), as.integer(input$charge)),
        TITLE           = c(paste0(input$compound_name, "_MS1"), paste0(input$compound_name, "_MS2")),
        FEATURE_ID      = c(input$compound_name, input$compound_name) 
      )
      
      sp_df$mz <- list(df1$mz, df2$mz)
      sp_df$intensity <- list(df1$intensity, df2$intensity)
      
      sps <- Spectra::Spectra(sp_df)
      
      Spectra::export(
        sps,
        MsBackendMgf::MsBackendMgf(),
        file = file
      )
    }
  )
  
  observe({
    ms1_ok <- tryCatch({
      df1 <- ms1_filtered()
      nrow(df1) > 0
    }, error = function(e) {
      FALSE
    })
    
    ms2_ok <- tryCatch({
      df2 <- ms2_filtered()
      nrow(df2) > 0
    }, error = function(e) {
      FALSE
    })
    
    ms_ok <- tryCatch({
      ms_file_text()
      TRUE
    }, error = function(e) {
      FALSE
    })
    
    valid_ms <- ms1_ok && ms2_ok && ms_ok
    valid_mgf <- ms1_ok && ms2_ok
    
    if (valid_ms) {
      shinyjs::enable("download_ms")
    } else {
      shinyjs::disable("download_ms")
    }
    
    if (valid_mgf) {
      shinyjs::enable("download_mgf")
    } else {
      shinyjs::disable("download_mgf")
    }
    
  })
  
  # envipat
  envipat_results <- reactive({
  req(input$envipat_formula, input$envipat_adduct)
  data("isotopes", package = "enviPat", envir = environment())
    
  base_formula <- trimws(input$envipat_formula)
  adduct <- input$envipat_adduct
  threshold <- input$envipat_threshold

  validate(need(nzchar(base_formula), "Please enter a valid chemical formula."))
  checked_base <- enviPat::check_chemform(isotopes, base_formula)
  validate(
    need(checked_base$warning == FALSE, 
         paste("Invalid chemical formula:", checked_base$new_formula))
  )
  
  safe_formula <- checked_base$new_formula
  
  if (adduct == "[M+H]+") {
    form_adj <- enviPat::mergeform(safe_formula, "H1"); charge <- 1
  } else if (adduct == "[M+Na]+") {
    form_adj <- enviPat::mergeform(safe_formula, "Na1"); charge <- 1
  } else if (adduct == "[M+K]+") {
    form_adj <- enviPat::mergeform(safe_formula, "K1"); charge <- 1
  } else if (adduct == "[M+NH4]+") {
  form_adj <- enviPat::mergeform(safe_formula, "N1H4"); charge <- 1
  } else if (adduct == "[M+ACN+H]+") {
  form_adj <- enviPat::mergeform(safe_formula, "C2H4N1"); charge <- 1
  } else if (adduct == "M+") {
    form_adj <- safe_formula; charge <- 1
  } else if (adduct == "[M-H]-") {
    validate(need(grepl("H", safe_formula), "No Hydrogen to lose!"))
    form_adj <- enviPat::subform(safe_formula, "H1"); charge <- -1
  } else if (adduct == "[M+Cl]-") {
    form_adj <- enviPat::mergeform(safe_formula, "Cl1"); charge <- -1
  } else if (adduct == "[M+Br]-") {
    form_adj <- enviPat::mergeform(safe_formula, "Br1"); charge <- -1
  } else if (adduct == "M-") {
    form_adj <- safe_formula; charge <- -1
  } else if (adduct == "[M-2H]2-") {
    validate(need(grepl("H", safe_formula), "No Hydrogen to lose!"))
    form_adj <- enviPat::subform(safe_formula, "H2"); charge <- -2
  } else if (adduct == "[2M-H]-") {
    form_adj <- enviPat::multiform(safe_formula, 2)
    form_adj <- enviPat::subform(form_adj, "H1"); charge <- -1
  } else if (adduct == "[M+2H]2+") {
    form_adj <- enviPat::mergeform(safe_formula, "H2"); charge <- 2
  } else if (adduct == "[2M+H]+") {
    form_adj <- enviPat::multiform(safe_formula, 2)
    form_adj <- enviPat::mergeform(form_adj, "H1"); charge <- 1
  } else if (adduct == "[M+2Na]2+") {
    form_adj <- enviPat::mergeform(safe_formula, "Na2"); charge <- 2
  } else if (adduct == "[M+2K]2+") {
    form_adj <- enviPat::mergeform(safe_formula, "K2"); charge <- 2
  } else if (adduct == "[M+H+K]2+") {
    form_adj <- enviPat::mergeform(safe_formula, "H1K1"); charge <- 2
  } else if (adduct == "[M+FA-H]-") {
  form_adj <- enviPat::mergeform(safe_formula, "C1H1O2"); charge <- -1
  } else if (adduct == "[M+Hac-H]-") {
  form_adj <- enviPat::mergeform(safe_formula, "C2H3O2"); charge <- -1
  } else if (adduct == "[M+H+Na]2+") {
    form_adj <- enviPat::mergeform(safe_formula, "H1Na1"); charge <- 2
  } else { 
    stop("Adduct not supported.") 
  }
  
  checked_form <- enviPat::check_chemform(isotopes, form_adj)
  m_theory <- checked_form$monoisotopic_mass
  theoretical_mz <- (m_theory - (charge * 0.00054858)) / abs(charge)
  
  validate(need(!checked_form$warning, "Invalid chemical formula."))
  
  pattern <- enviPat::isopattern(isotopes, checked_form$new_formula, threshold = threshold, plotit = FALSE, verbose = FALSE, emass = 0.00054858, charge = charge) # , emass = 0.00054858, charge = charge, algo = 1
  iso_df <- as.data.frame(pattern[[1]])
  
  # --- ELECTRON & ADDUCT CORRECTION ---
  #iso_df$mz_adduct <- (iso_df$`m/z` - (charge * mass_electron)) / abs(charge)
  iso_df$mz_adduct <- iso_df$`m/z`
  iso_df$abundance_pct <- iso_df$abundance
  
  # Return everything needed for plot, table, and UI update
  # Define mono: min(iso_df$mz_adduct) OR checked_form$monoisotopic_mass
  list(df = iso_df, mono = theoretical_mz, base = base_formula, add = adduct)
}) %>% bindEvent(input$calc_envipat)
  
  output$envipat_plot <- renderPlotly({
  res <- envipat_results()
  updateTextInput(session, "mono_mass_out", value = sprintf("%.6f", res$mono))
  
  plot_ly(res$df) %>%
    add_segments(
      x = ~mz_adduct, xend = ~mz_adduct,
      y = 0, yend = ~abundance_pct,
      line = list(color = "#2c3e50", width = 2),
      showlegend = FALSE, hoverinfo = "none"
    ) %>%
    add_markers(
      x = ~mz_adduct, y = ~abundance_pct,
      marker = list(color = "#e74c3c", size = 8),
      text = ~paste0("<b>m/z:</b> ", round(mz_adduct, 5), "<br>",
                     "<b>Rel. Abundance:</b> ", round(abundance_pct, 2), "%"),
      hoverinfo = "text", name = "Isotopologue"
    ) %>%
    layout(
      title = list(text = paste0("<b>Theoretical Isotopic Pattern</b><br>",
                                 "Formula: ", res$base, " | Adduct: ", res$add, "<br>",
                                 "Monoisotopic m/z: ", round(res$mono, 4)), font = list(size = 14)),
      xaxis = list(title = "<b>m/z</b>", zeroline = FALSE, tickformat = ".4f"),
      yaxis = list(title = "<b>Relative Abundance (%)</b>", range = c(0, 105), zeroline = TRUE),
      hovermode = "closest", plot_bgcolor = "white", paper_bgcolor = "white"
    )
})
  
  output$envipat_table <- renderDT({
  datatable(envipat_results()$df, 
            extensions = 'Buttons',
            rownames = FALSE,
            options = list(dom = 'Bfrtip', buttons = c('copy', 'csv', 'excel'))) %>%
    formatRound(columns = names(envipat_results()$df), digits = 5)
})
  
  observeEvent(input$copy_mass, {
    req(input$mono_mass_out) # Make sure there is actually a number to copy
    
    # Run a quick JavaScript command to select and copy the text
    shinyjs::runjs("
      var copyText = document.getElementById('mono_mass_out');
      copyText.select();
      document.execCommand('copy');
    ")
    
    # Pop up a temporary success message in the bottom right corner!
    showNotification("Monoisotopic mass copied to clipboard!", type = "message", duration = 3)
  })
  
  # Reactive to calculate the neutral mass (M)
  # 1. Update the reactive to also update the UI display
  neutral_mass <- reactive({
      req(input$parent_mass, input$charge)
    
      parent_mass <- suppressWarnings(
        as.numeric(input$parent_mass)
      )
    
      charge_value <- suppressWarnings(
        as.integer(input$charge)
      )
    
      validate(
        need(
          is.finite(parent_mass) && parent_mass > 0,
          "Parent mass must be a positive numeric value."
        ),
        need(
          is.finite(charge_value) &&
            charge_value %in% c(-1L, 1L),
          paste0(
            "Adduct Calculator supports only charge +1 or -1. ",
            "Use +1 for positive mode and -1 for negative mode."
          )
        )
      )
    
      m_val <- if (identical(input$input_type, "neutral")) {
    
        parent_mass
    
      } else {
    
        add_type <- if (charge_value == 1L) {
          "[M+H]+"
        } else {
          "[M-H]-"
        }
    
        as.numeric(
          MetaboCoreUtils::mz2mass(
            parent_mass,
            add_type
          )
        )
      }
    
      validate(
        need(
          is.finite(m_val) && m_val > 0,
          "Unable to calculate a valid neutral mass."
        )
      )
    
      updateTextInput(
        session,
        "neutral_mass_display",
        value = sprintf("%.6f", m_val)
      )
    
      m_val
    })

  # 2. Add the Copy Logic for the Adduct Tab
  observeEvent(input$copy_neutral_mass, {
    req(input$neutral_mass_display)
    
    # Use shinyjs to select and copy
    shinyjs::runjs("
      var copyText = document.getElementById('neutral_mass_display');
      copyText.select();
      document.execCommand('copy');
    ")
    
    showNotification("Neutral mass copied to clipboard!", type = "message", duration = 3)
  })

  # --- Read MetaboCensoR or custom adduct list ---
adduct_list <- reactive({

  req(input$adduct_source, input$charge)

  if (input$adduct_source == "metabocensor") {

    path <- "https://raw.githubusercontent.com/plyush1993/qry4ms/refs/heads/main/inst/www/adducts.csv"

  } else if (input$adduct_source == "custom") {

    validate(
      need(
        !is.null(input$custom_adduct_file),
        "Please upload an adduct list."
      )
    )

    path <- input$custom_adduct_file$datapath

  } else {
    return(NULL)
  }

  df <- tryCatch(
    read.csv(
      path,
      stringsAsFactors = FALSE,
      check.names = FALSE,
      fileEncoding = "UTF-8-BOM"
    ),
    error = function(e) NULL
  )

  validate(
    need(!is.null(df), "Unable to read the adduct CSV file.")
  )

  names(df) <- trimws(names(df))

  required_cols <- c("Name", "Charge", "Mult", "Mass")

  validate(
    need(
      all(required_cols %in% names(df)),
      "Adduct CSV must contain Name, Charge, Mult and Mass columns."
    )
  )

  df$Name <- trimws(as.character(df$Name))
  df$Charge <- suppressWarnings(as.numeric(df$Charge))
  df$Mult <- suppressWarnings(as.numeric(df$Mult))
  df$Mass <- suppressWarnings(as.numeric(df$Mass))

  # Remove invalid definitions
  df <- df[
    !is.na(df$Name) &
      nzchar(df$Name) &
      is.finite(df$Charge) &
      df$Charge != 0 &
      is.finite(df$Mult) &
      df$Mult > 0 &
      is.finite(df$Mass),
    , drop = FALSE
  ]

  # Select polarity
  pol <- if (input$charge > 0) "positive" else "negative"

  if ("Ion_mode" %in% names(df)) {

    df$Ion_mode <- tolower(trimws(as.character(df$Ion_mode)))

    df <- df[df$Ion_mode %in% pol, , drop = FALSE]

  } else {

    df <- df[
      sign(df$Charge) == sign(input$charge),
      , drop = FALSE
    ]
  }

  validate(
    need(
      nrow(df) > 0,
      paste0("No valid adducts found for ", pol, " mode.")
    )
  )

  df
})
  
  # Generate the Adduct Table with custom sorting
  output$adduct_table <- renderDT({
    req(input$parent_mass, input$charge)
    
    m <- neutral_mass()
    pol <- if (input$charge > 0) "positive" else "negative"
    
    req(input$adduct_source)

if (input$adduct_source == "metabocoreutils") {

  # --- Original MetaboCoreUtils calculation ---

  adds <- MetaboCoreUtils::adductNames(polarity = pol)

  res_matrix <- MetaboCoreUtils::mass2mz(
    m,
    adduct = adds
  )

  # Number of molecules
  mult_raw <- gsub("^\\[(\\d+)?M.*", "\\1", adds)

  mult <- suppressWarnings(as.numeric(mult_raw))
  mult[mult_raw == "" | is.na(mult)] <- 1

  # Absolute charge
  z_raw <- gsub("^.*\\](\\d+)?[+-]$", "\\1", adds)

  z_val <- suppressWarnings(as.numeric(z_raw))
  z_val[z_raw == "" | is.na(z_val)] <- 1

  df_adducts <- data.frame(
    Adduct = adds,
    mz = as.numeric(res_matrix[1, ]),
    z = z_val,
    n = mult,
    stringsAsFactors = FALSE
  )

} else {

  # --- MetaboCensoR or custom adduct list ---

  add_def <- adduct_list()

  df_adducts <- data.frame(
    Adduct = add_def$Name,

    mz = (add_def$Mult * m) /
      abs(add_def$Charge) + add_def$Mass,

    z = abs(add_def$Charge),
    n = add_def$Mult,

    stringsAsFactors = FALSE
  )
}

# Remove nonphysical m/z values
df_adducts <- df_adducts[
  is.finite(df_adducts$mz) & df_adducts$mz > 0,
  , drop = FALSE
]

# Sort by number of molecules, charge and m/z
df_adducts <- df_adducts[
  order(df_adducts$n, df_adducts$z, df_adducts$mz),
  , drop = FALSE
]
    
    datatable(
    df_adducts,
    extensions = 'Buttons', # Added
    colnames = c("Adduct Type", "Calculated m/z", "Charge (z)", "Molecules (n)"),
    rownames = FALSE,
    options = list(
      dom = 'Bfrtip',        # Changed from '<"top"f>rt<"bottom"lp>'
      buttons = list(
  list(
    extend = "copy",
    text = "Copy"
  ),
  list(
    extend = "csvHtml5",
    text = "Download CSV",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_adducts_table';
       }"
    )
  ),
  list(
    extend = "excelHtml5",
    text = "Download Excel",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_adducts_table';
       }"
    )
  )
),
      pageLength = 20, 
      columnDefs = list(list(className = 'dt-center', targets = 1:2))
    ),
    # ... (keep your caption) ...
  ) %>% formatRound(columns = "mz", digits = 6)
    
  }, server = FALSE)
  
  # --- Rdisop: Formula Finder Logic ---

rdisop_results <- eventReactive(input$run_rdisop, {

  req(
    input$rdisop_mass,
    input$rdisop_elements_custom
  )

  input_mass <- suppressWarnings(
    as.numeric(input$rdisop_mass)
  )

  validate(
    need(
      is.finite(input_mass) && input_mass > 0,
      "Mass must be a positive numeric value."
    )
  )

  # Convert the supplied adduct m/z to neutral mass when requested
  neutral_mass_rdisop <- if (
    identical(
  input$rdisop_input_type,
  "adduct"
)
  ) {

    charge_value <- suppressWarnings(
      as.integer(input$charge)
    )

    validate(
      need(
        is.finite(charge_value) && charge_value != 0,
        "Set Charge to +1 for [M+H]+ or -1 for [M-H]-."
      ),
      need(
        abs(charge_value) == 1,
        paste0(
          "Formula Finder currently supports only singly charged ",
          "[M+H]+ or [M-H]- input."
        )
      )
    )

    adduct_type <- if (charge_value > 0) {
      "[M+H]+"
    } else {
      "[M-H]-"
    }

    as.numeric(
      MetaboCoreUtils::mz2mass(
        input_mass,
        adduct_type
      )
    )

  } else {

    input_mass
  }

  validate(
    need(
      is.finite(neutral_mass_rdisop) &&
        neutral_mass_rdisop > 0,
      "Unable to calculate a valid neutral mass."
    )
  )

  # Parse allowed elements
  elem_vec <- strsplit(
    input$rdisop_elements_custom,
    ","
  )[[1]]

  elem_vec <- trimws(elem_vec)
  elem_vec <- elem_vec[nzchar(elem_vec)]

  elem_list <- tryCatch(
    {
      Rdisop::initializeElements(elem_vec)
    },
    error = function(e) {
      showNotification(
        paste0(
          "Invalid element symbol detected. ",
          "Use standard symbols such as C, H, N, O, Cl, Fe, or Br."
        ),
        type = "error"
      )

      NULL
    }
  )

  req(elem_list)

  # Rdisop always receives the neutral mass
  res <- Rdisop::decomposeMass(
    neutral_mass_rdisop,
    ppm = input$rdisop_ppm,
    elements = elem_list
  )

  validate(
    need(
      !is.null(res$formula) &&
        length(res$formula) > 0,
      paste0(
        "No formulas found within this tolerance ",
        "and element set."
      )
    )
  )

  df <- data.frame(
    Formula = res$formula,
    ExactMass = res$exactmass,
    Error_PPM = abs(
      (
        res$exactmass -
          neutral_mass_rdisop
      ) /
        neutral_mass_rdisop
    ) * 1e6,
    stringsAsFactors = FALSE
  )

  df[order(df$Error_PPM), , drop = FALSE]
})

output$rdisop_table <- renderDT({
  datatable(rdisop_results(), 
            extensions = 'Buttons', # Added
            rownames = FALSE, 
            options = list(
              dom = 'Bfrtip',        # Added (B = Buttons, f = Search)
              buttons = list(
  list(
    extend = "copy",
    text = "Copy"
  ),
  list(
    extend = "csvHtml5",
    text = "Download CSV",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_formula_finder_mass';
       }"
    )
  ),
  list(
    extend = "excelHtml5",
    text = "Download Excel",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_formula_finder_mass';
       }"
    )
  )
),
              pageLength = 10, scrollX = TRUE)) %>%
    formatRound(columns = c("ExactMass", "Error_PPM"), digits = 5)
}, server = FALSE)

rdisop_iso_ms1_data <- reactive({

  # Directly uses the existing MS1 spectrum and sidebar filters
  df <- ms1_filtered()

  df <- as.data.frame(
    df,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  df$mz <- suppressWarnings(
    as.numeric(df$mz)
  )

  df$intensity <- suppressWarnings(
    as.numeric(df$intensity)
  )

  # Remove invalid, zero and negative values
  df <- df[
    is.finite(df$mz) &
      is.finite(df$intensity) &
      df$mz > 0 &
      df$intensity > 0,
    ,
    drop = FALSE
  ]

  validate(
    need(
      nrow(df) >= 2,
      paste0(
        "At least two filtered MS1 peaks are required. ",
        "Keep the monoisotopic peak and at least one isotope peak."
      )
    )
  )

  # The isotope cluster must be supplied from low to high m/z
  df <- df[
    order(df$mz),
    ,
    drop = FALSE
  ]

  max_intensity <- max(
    df$intensity,
    na.rm = TRUE
  )

  validate(
    need(
      is.finite(max_intensity) &&
        max_intensity > 0,
      "Filtered MS1 intensities must contain positive values."
    )
  )

  df$relative_intensity <- (
    df$intensity /
      max_intensity
  ) * 100

  df$isotope_peak <- paste0(
    "Peak ",
    seq_len(nrow(df))
  )

  df <- df[
    ,
    c(
      "isotope_peak",
      "mz",
      "intensity",
      "relative_intensity"
    ),
    drop = FALSE
  ]

  names(df) <- c(
    "Isotope Peak",
    "m/z",
    "Intensity",
    "Relative Intensity (%)"
  )

  df
})

output$rdisop_iso_ms1_table <- renderDT({

  df <- rdisop_iso_ms1_data()

  datatable(
    df,

    extensions = "Buttons",
    rownames = FALSE,

    options = list(
      dom = "Bfrtip",

      buttons = list(
  list(
    extend = "copy",
    text = "Copy"
  ),
  list(
    extend = "csvHtml5",
    text = "Download CSV",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_formula_finder_isotopic_pattern_input_MS1';
       }"
    )
  ),
  list(
    extend = "excelHtml5",
    text = "Download Excel",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_formula_finder_isotopic_pattern_input_MS1';
       }"
    )
  )
),

      pageLength = 10,
      scrollX = TRUE,
      ordering = FALSE,

      columnDefs = list(
        list(
          className = "dt-center",
          targets = "_all"
        )
      )
    )
  ) %>%

    formatRound(
      columns = "m/z",
      digits = 6
    ) %>%

    formatRound(
      columns = "Relative Intensity (%)",
      digits = 3
    )
}, server = FALSE)

rdisop_iso_results <- eventReactive(
  input$run_rdisop_iso,
  {

    used_ms1 <- rdisop_iso_ms1_data()

    isotope_masses <- suppressWarnings(
      as.numeric(used_ms1[["m/z"]])
    )

    isotope_intensities <- suppressWarnings(
      as.numeric(used_ms1[["Intensity"]])
    )

    validate(
      need(
        length(isotope_masses) >= 2,
        "At least two isotope masses are required."
      ),

      need(
        length(isotope_masses) ==
          length(isotope_intensities),
        paste0(
          "The numbers of isotope masses and intensities ",
          "must be identical."
        )
      ),

      need(
        all(is.finite(isotope_masses)),
        "The filtered MS1 spectrum contains invalid m/z values."
      ),

      need(
        all(
          is.finite(isotope_intensities) &
            isotope_intensities > 0
        ),
        paste0(
          "The filtered MS1 spectrum contains invalid ",
          "or non-positive intensities."
        )
      )
    )

    ppm_value <- suppressWarnings(
      as.numeric(input$rdisop_iso_ppm)
    )

    validate(
      need(
        is.finite(ppm_value) &&
          ppm_value > 0,
        "PPM tolerance must be a positive numeric value."
      )
    )

    charge_value <- suppressWarnings(
      as.numeric(input$charge)
    )

    validate(
      need(
        is.finite(charge_value),
        "Charge must be numeric."
      ),

      need(
        charge_value == round(charge_value),
        "Charge must be a whole number."
      )
    )

    charge_value <- as.integer(
      round(charge_value)
    )

    element_names <- strsplit(
      input$rdisop_iso_elements_custom,
      ",",
      fixed = TRUE
    )[[1]]

    element_names <- trimws(
      element_names
    )

    element_names <- element_names[
      nzchar(element_names)
    ]

    validate(
      need(
        length(element_names) > 0,
        "Specify at least one allowed element."
      )
    )

    element_list <- tryCatch(
      {
        Rdisop::initializeElements(
          element_names
        )
      },

      error = function(e) {

        showNotification(
          paste0(
            "Invalid element list: ",
            conditionMessage(e),
            ". Use standard symbols such as C, H, N, O, ",
            "S, P, Cl or Br."
          ),
          type = "error",
          duration = 8
        )

        NULL
      }
    )

    req(element_list)

    molecule_results <- tryCatch(
      {
        Rdisop::decomposeIsotopes(
          masses = isotope_masses,
          intensities = isotope_intensities,
          ppm = ppm_value,
          elements = element_list,
          z = charge_value
        )
      },

      error = function(e) {

        showNotification(
          paste0(
            "Isotopic-pattern formula prediction failed: ",
            conditionMessage(e)
          ),
          type = "error",
          duration = 8
        )

        NULL
      }
    )

    req(molecule_results)

    formulas <- as.character(
      Rdisop::getFormula(
        molecule_results
      )
    )

    exact_masses <- as.numeric(
      Rdisop::getMass(
        molecule_results
      )
    )

    scores <- as.numeric(
      Rdisop::getScore(
        molecule_results
      )
    )

    valid_values <- as.character(
      Rdisop::getValid(
        molecule_results
      )
    )

    validate(
      need(
        length(formulas) > 0,
        paste0(
          "No formulas were found for the current filtered ",
          "MS1 isotope pattern. Check the MS1 filtering, ",
          "allowed elements, charge and tolerance."
        )
      )
    )

    validate(
      need(
        length(exact_masses) == length(formulas),
        "Rdisop returned inconsistent formula and mass results."
      ),

      need(
        length(scores) == length(formulas),
        "Rdisop returned inconsistent formula and score results."
      ),

      need(
        length(valid_values) == length(formulas),
        "Rdisop returned inconsistent formula-validity results."
      )
    )

    result_df <- data.frame(
      Rank = seq_along(formulas),
      Formula = formulas,
      ExactMass = exact_masses,
      Score = scores,
      Valid = valid_values,
      stringsAsFactors = FALSE
    )

    result_df
  }
)

output$rdisop_iso_table <- renderDT({

  df <- rdisop_iso_results()

  datatable(
    df,

    extensions = "Buttons",
    rownames = FALSE,

    options = list(
      dom = "Bfrtip",

      buttons = list(
  list(
    extend = "copy",
    text = "Copy"
  ),
  list(
    extend = "csvHtml5",
    text = "Download CSV",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_formula_finder_isotopic_pattern';
       }"
    )
  ),
  list(
    extend = "excelHtml5",
    text = "Download Excel",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_formula_finder_isotopic_pattern';
       }"
    )
  )
),

      pageLength = 10,
      scrollX = TRUE,

      columnDefs = list(
        list(
          className = "dt-center",
          targets = "_all"
        )
      )
    )
  ) %>%

    formatRound(
      columns = "ExactMass",
      digits = 6
    ) %>%

    formatSignif(
      columns = "Score",
      digits = 7
    )
}, server = FALSE)

  # --- Annotate MS2 (Spec2Annot) ---
  annot_request <- reactive({
    df <- ms2_filtered()  # Passes the original spectrum through when both filters are off.
    z <- input$charge
    shiny::validate(
      need(length(z) == 1L && is.finite(z) && z != 0 && z == trunc(z),
           "Enter a nonzero integer Charge in the sidebar to set polarity."),
      need(all(is.finite(df$mz) & df$mz > 0), "MS2 m/z values must be finite and positive."),
      need(all(is.finite(df$intensity) & df$intensity >= 0) && any(df$intensity > 0),
           "Use nonnegative MS2 intensities with at least one positive peak.")
    )
    list(peaks = df, polarity = as.integer(z > 0),
         filtered = isTRUE(input$filter_ms2) || isTRUE(input$filter_ms2_pct),
         formula = trimws(input$annot_formula), ppm = input$annot_ppm)
  })

  output$annot_ms2_status <- renderText({
    x <- annot_request()
    sprintf("%s MS2 | %d peaks | %s mode",
            if (x$filtered) "Filtered" else "Raw", nrow(x$peaks),
            if (x$polarity == 1L) "Positive" else "Negative")
  })

  annot_result <- eventReactive(input$run_annot_ms2, {
    x <- annot_request()
    shiny::validate(
      need(length(x$ppm) == 1L && is.finite(x$ppm) && x$ppm > 0,
           "Enter a positive tolerance in ppm."),
      need(requireNamespace("Spec2Annot", quietly = TRUE),
           "Install Spec2Annot from odisce/Spec2Annot to use this tab.")
    )
    compo <- x$formula
    if (nzchar(compo)) {
      shiny::validate(need(grepl("^([A-Z][a-z]?([1-9][0-9]{0,3})?)+$", compo),
                           "Enter a neutral formula such as C6H12O6, without adducts or charge."))
      symbols <- regmatches(compo, gregexpr("[A-Z][a-z]?", compo))[[1L]]
      shiny::validate(need(all(symbols %in% Spec2Annot::Element$atomic_symb),
                           "The precursor formula contains an unknown element."))
    } else {
      shiny::validate(need(utils::packageVersion("Spec2Annot") >= "1.3.7",
                           "Enter a neutral formula or install Spec2Annot 1.3.7 or later to search without one."))
      compo <- NULL
    }

    spectrum <- data.table::data.table(mz = x$peaks$mz, i = x$peaks$intensity)
    ans <- tryCatch(
      Spec2Annot::annotate_mz(input_spectrum = spectrum, ppm = x$ppm,
                              polarity = x$polarity, compo = compo),
      error = function(e) {
        shiny::validate(need(FALSE, paste("MS2 annotation failed.", conditionMessage(e))))
      }
    )
    # The zero-match result can also contain internal search columns.
    tab <- as.data.frame(ans)[, c("mz", "i", "irel", "formula", "ppm", "DBE", "nrule", "senior")]
    tab$irel <- 100 * tab$irel
    list(request = x, table = tab)
  })

  annot_current <- reactive({
    result <- annot_result()
    if (identical(result$request, annot_request())) result$table else NULL
  })

  output$annot_ms2_summary <- renderText({
    if (!isTruthy(input$run_annot_ms2)) return("Click Annotate MS2 to search the current spectrum.")
    tab <- annot_current()
    if (is.null(tab)) return("Inputs changed. Click Annotate MS2 to refresh the results.")
    sprintf("%d of %d peaks have at least one candidate formula.",
            sum(!is.na(tab$formula) & nzchar(tab$formula)), nrow(tab))
  })

  output$annot_ms2_table <- DT::renderDT({
    tab <- annot_current()
    req(!is.null(tab))
    filename <- paste0(download_base_name(), "_MS2_annotations")
    DT::datatable(tab, rownames = FALSE, extensions = "Buttons",
      colnames = c("m/z", "Intensity", "Relative intensity (%)", "Ion formula",
                   "Error (ppm)", "DBE", "Nitrogen rule", "Senior rule"),
      options = list(dom = "Bfrtip", pageLength = 15, scrollX = TRUE,
        buttons = list("copy",
          list(extend = "csvHtml5", text = "Download CSV", filename = filename),
          list(extend = "excelHtml5", text = "Download Excel", filename = filename))
      )
    ) %>% DT::formatRound("mz", 6) %>% DT::formatRound("irel", 2)
  }, server = FALSE)

  # ESI settings for pairwise neutral loss matching.
  ims_mode <- reactive({
    validate(need(input$charge %in% c(-1, 1),
                  "Set sidebar Charge to +1 or -1 for singly charged MS1 interpretation."))
    if (input$charge == 1) "positive" else "negative"
  })
  output$ims_status <- renderText({
    mode <- ims_mode()
    filtered <- isTRUE(input$filter_ms1) || isTRUE(input$filter_ms1_pct)
    paste("ESI", mode, " | ", nrow(ms1_filtered()), if (filtered) "filtered MS1 peaks" else "raw MS1 peaks")
  })

  ims_losses <- reactive({
    mode <- ims_mode()
    src <- req(input$ims_source)
    if (src == "esi") {
      d <- InterpretMSSpectrum::neutral_losses_ESI
      d$Name <- as.character(d$Name)
      d$Formula <- as.character(d$Formula)
      return(d)
    }
    if (src == "mc") {
      # MetaboCensoR, neutral loss data (MS1FA & Fiehn). Single-charge rows only.
      d <- read.csv(
  "https://raw.githubusercontent.com/plyush1993/qry4ms/main/inst/www/neutral_losses.csv",
  check.names = FALSE,
  stringsAsFactors = FALSE,
  strip.white = TRUE
)
    } else {
      validate(need(input$ims_csv, "Upload a neutral loss CSV first."))
      d <- tryCatch(read.csv(input$ims_csv$datapath, check.names = FALSE,
                             stringsAsFactors = FALSE, strip.white = TRUE),
                    error = function(e) NULL)
    }
    fields <- c("Accurate Mass", "Neutral Loss", "Formula", "Pos", "Neg")
    validate(need(all(fields %in% names(d)), paste("CSV requires", paste(fields, collapse = ", "))))
    flag <- trimws(d[[if (mode == "positive") "Pos" else "Neg"]])
    d <- d[flag %in% "+" & !grepl("/", d$Formula, fixed = TRUE), , drop = FALSE]
    out <- data.frame(Name = trimws(d[["Neutral Loss"]]), Formula = trimws(d$Formula),
                      Mass = suppressWarnings(as.numeric(d[["Accurate Mass"]])))
    validate(need(nrow(out) > 0, paste("No singly charged losses marked + for", mode, "mode.")),
             need(!anyNA(out) && all(is.finite(out$Mass) & out$Mass > 0) &&
                      all(nzchar(out$Name) & nzchar(out$Formula)),
                  "Check loss names, formulas and positive masses in the CSV."))
    unique(out)
  })

  ims_data <- reactive({
    mode <- ims_mode()
    df <- ms1_filtered()
    validate(need(is.finite(input$ims_tol) && input$ims_tol > 0, "Enter a positive loss tolerance."),
             need(all(is.finite(df$mz) & df$mz > 0 & is.finite(df$intensity) & df$intensity >= 0) &&
                  any(df$intensity > 0), "Check MS1 masses and intensities."))
    list(spec = as.matrix(df[order(df$mz), c("mz","intensity"), drop = FALSE]),
         mode = mode, losses = ims_losses(), tol = input$ims_tol, source = input$ims_source)
  })

  ims_matches <- eventReactive(input$ims_match, {
    x <- ims_data()
    mz <- x$spec[, 1]
    validate(need(length(mz) >= 2, "At least two MS1 peaks are required."))
    # Binary searches avoid constructing an N by N mass difference matrix.
    hits <- lapply(seq_len(nrow(x$losses)), function(k) {
      loss <- x$losses[k, ]
      target <- mz + loss$Mass
      lo <- pmax(seq_along(mz), findInterval(target - x$tol / 1000, mz, left.open = TRUE))
      hi <- findInterval(target + x$tol / 1000, mz)
      i <- which(hi > lo)
      if (!length(i)) return(NULL)
      j <- sequence(hi[i] - lo[i], from = lo[i] + 1L)
      i <- rep(i, hi[i] - lo[i])
      delta <- mz[j] - mz[i]
      data.frame(Higher_mz = mz[j], Lower_mz = mz[i], Delta_Da = delta,
                 Loss = loss$Name, Formula = loss$Formula, Reference_Da = loss$Mass,
                 Error_mDa = (delta - loss$Mass) * 1000)
    })
    ans <- do.call(rbind, hits)
    if (!is.null(ans)) ans <- ans[order(abs(ans$Error_mDa)), , drop = FALSE]
    list(request = x, rows = ans)
  })
  ims_current_pairs <- reactive({
    z <- ims_matches()
    validate(need(identical(z$request, ims_data()), "Inputs changed. Click Find neutral losses again."))
    z$rows
  })
  output$ims_count <- renderText({
    z <- ims_current_pairs()
    paste(if (is.null(z)) 0 else nrow(z), "candidate loss matches across", nrow(ims_losses()), "reference entries.")
  })
  ims_dt <- function(d) {
    DT::datatable(d, rownames = FALSE, extensions = "Buttons",
      options = list(dom = "Bfrtip", buttons = c("copy", "csv", "excel"), scrollX = TRUE, order = list()))
  }
  output$ims_pairs <- renderDT({
    z <- ims_current_pairs()
    req(!is.null(z))
    DT::formatRound(ims_dt(z), c("Higher_mz","Lower_mz","Delta_Da","Reference_Da","Error_mDa"), 6)
  }, server = FALSE)

# 1. Execute findMAIN algorithm on button click
  fm_results <- eventReactive(input$run_findmain, {
    df <- ms1_filtered()
    validate(need(nrow(df) > 0, "No MS1 data found. Please paste or upload MS1 peaks first."))
    
    # findMAIN requires a two-column matrix (mz, intensity)
    spec_matrix <- as.matrix(df[, c("mz", "intensity")])
    
    # Run the core algorithm from InterpretMSSpectrum
    fmr <- InterpretMSSpectrum::findMAIN(
      spec_matrix, 
      ionmode = input$fm_ionmode,
      mzabs = input$fm_abs,
      ppm = input$fm_ppm
    )
    return(fmr)
  })

  # 2. Render the findMAIN diagnostic plot
  output$fm_plot_main <- renderPlot({
    req(fm_results())
    # The plot method for findMAIN objects shows the mass clusters and proposed M+H / Adducts
    plot(fm_results())
  })

  # 3. Render the summary table (Neutral Mass, Score, Adducts)
  output$fm_summary_table <- renderDT({
    req(fm_results())
    
    # summary() on a findMAIN object returns a data frame of the top hypotheses
    summ <- as.data.frame(print(fm_results()))
    
    if ("intensity" %in% colnames(summ)) {
      summ <- summ[order(summ$intensity, decreasing = TRUE), ]
    }
    
    datatable(
    summ, 
    extensions = 'Buttons', # Added
    rownames = FALSE,
    options = list(
      dom = 'Bfrtip',        # Added
      buttons = list(
  list(
    extend = "copy",
    text = "Copy"
  ),
  list(
    extend = "csvHtml5",
    text = "Download CSV",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_interpretMS1';
       }"
    )
  ),
  list(
    extend = "excelHtml5",
    text = "Download Excel",
    filename = JS(
      "function() {
         var base = $('#compound_name').val() || 'Compound_X';
         return base + '_interpretMS1';
       }"
    )
  )
),
      scrollX = TRUE, 
      pageLength = 10,
      columnDefs = list(list(className = 'dt-center', targets = "_all"))
    )
  )
  }, server = FALSE)
  
  range_mass_window <- reactive({
  req(input$range_m)

  mz <- suppressWarnings(as.numeric(input$range_m))
  validate(need(is.finite(mz), "Target m/z must be numeric."))

  unit <- input$range_tol_unit
  if (is.null(unit) || !nzchar(unit)) {
    unit <- "ppm"
  }

  if (identical(unit, "da")) {
    da <- suppressWarnings(as.numeric(input$range_da))

    if (is.null(da) || !is.finite(da) || da < 0) {
      da <- 0.01
    }

    delta_one_side <- da

  } else {
    ppm <- suppressWarnings(as.numeric(input$range_ppm))

    if (is.null(ppm) || !is.finite(ppm) || ppm < 0) {
      ppm <- 5
    }

    delta_one_side <- mz * ppm / 1e6
  }

  list(
    lower = mz - delta_one_side,
    upper = mz + delta_one_side,
    delta = 2 * delta_one_side
  )
})

output$res_lower <- renderText({
  sprintf("%.6f", range_mass_window()$lower)
})

output$res_upper <- renderText({
  sprintf("%.6f", range_mass_window()$upper)
})

output$res_delta <- renderText({
  sprintf("%.6f", range_mass_window()$delta)
})
  
  # 2. Specific PPM Error Calculation
  output$res_ppm_err <- renderText({
  req(input$obs_mass, input$theo_mass)

  obs <- suppressWarnings(as.numeric(input$obs_mass))
  theo <- suppressWarnings(as.numeric(input$theo_mass))

  validate(
    need(is.finite(obs), "Observed m/z must be numeric."),
    need(is.finite(theo) && theo != 0, "Theoretical m/z must be numeric and non-zero.")
  )

  unit <- input$err_unit
  if (is.null(unit) || !nzchar(unit)) {
    unit <- "ppm"
  }

  if (identical(unit, "da")) {
    err <- obs - theo
    paste0(round(err, 6), " Da")
  } else {
    err <- ((obs - theo) / theo) * 1e6
    paste0(round(err, 3), " ppm")
  }
})
  
  # Sync for Formula Finder
observeEvent(input$sync_rdisop, {
  updateNumericInput(session, "rdisop_mass", value = input$parent_mass)
})

observe({
  updateNumericInput(session, "rdisop_mass", value = input$parent_mass)
  updateNumericInput(session, "range_m", value = input$parent_mass)
})

# --- Similarity Calculations ---
  
  output$sim_gnps <- renderText({
  req(ms2_for_mirror(), lib_ms2_data())

  x <- as.matrix(ms2_for_mirror()[, c("mz", "intensity")])
  y <- as.matrix(lib_ms2_data()[, c("mz", "intensity")])

  tol <- sim_match_tolerance()

  map <- MsCoreUtils::join_gnps(
    x[, 1],
    y[, 1],
    tolerance = tol$tolerance,
    ppm = tol$ppm
  )

  if (length(map[[1]]) == 0) return("0.000")

  score <- MsCoreUtils::gnps(
    x[map[[1]], , drop = FALSE],
    y[map[[2]], , drop = FALSE]
  )

  sprintf("%.3f", if (is.na(score)) 0 else score)
})
  
  output$sim_dot <- renderText({
  req(ms2_for_mirror(), lib_ms2_data(), input$sim_m, input$sim_n)

  x <- as.matrix(ms2_for_mirror()[, c("mz", "intensity")])
  y <- as.matrix(lib_ms2_data()[, c("mz", "intensity")])

  tol <- sim_match_tolerance()

  joined <- MsCoreUtils::join(
    x[, 1],
    y[, 1],
    tolerance = tol$tolerance,
    ppm = tol$ppm,
    type = "outer"
  )

  x_int <- x[joined$x, 2]
  y_int <- y[joined$y, 2]

  x_int[is.na(x_int)] <- 0
  y_int[is.na(y_int)] <- 0

  mz_aligned <- rowMeans(
    cbind(x[joined$x, 1], y[joined$y, 1]),
    na.rm = TRUE
  )

  score <- MsCoreUtils::ndotproduct(
    cbind(mz_aligned, x_int),
    cbind(mz_aligned, y_int),
    m = input$sim_m,
    n = input$sim_n
  )

  sprintf("%.3f", if (is.na(score)) 0 else score)
})

  # --- Match Stats (using closest) ---
  output$match_stats <- renderText({
  req(ms2_for_mirror(), lib_ms2_data())

  samp_mz <- ms2_for_mirror()$mz
  lib_mz  <- lib_ms2_data()$mz

  tol <- sim_match_tolerance()

  closest_idx <- MsCoreUtils::closest(
    lib_mz,
    samp_mz,
    tolerance = tol$tolerance,
    ppm = tol$ppm
  )

  matched <- sum(!is.na(closest_idx))
  total <- length(lib_mz)

  paste0(matched, " / ", total)
})

}

# ----------------------------- Run -------------------------------------
shinyApp(ui, server)