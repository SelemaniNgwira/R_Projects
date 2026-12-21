# =============================================================================
# CUSUM Surveillance App
# Detection of abnormal increases in daily infectious disease case counts
# (diarrhoea, cholera, measles, ILI, ...)
#
# Detectors: CDC EARS C1 / C2 / C3 and a standardised CUSUM.
# Logic lives in CUSUM_help_fun.R; this file is UI + wiring only.
# =============================================================================

library(shiny)
library(bslib)
library(readr)
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(DT)

if (utils::packageVersion("bslib") < "0.5.0")
  stop("This app needs bslib >= 0.5.0. Run: install.packages('bslib')")

# Shiny's default upload limit is 5 MB, which a national line list exceeds
# almost immediately. Raise it here; adjust if you deploy somewhere with
# tighter memory.
options(shiny.maxRequestSize = 100 * 1024^2)   # 100 MB

source("CUSUM_help_fun.R")

# Columns that commonly hold direct identifiers. Used only to warn the user -
# aggregation drops them anyway, but the warning matters because line lists
# should not be moved around casually.
PII_HINTS <- c("name", "patient", "phone", "contact", "address", "nid",
               "national id", "id number", "guardian", "surname")

# A tab inside a card that is told to fill the page clips long text instead of
# scrolling it. Anything text-heavy goes in here.
scroll_panel <- function(...) {
  div(style = "height:100%; overflow-y:auto; padding-right:10px;", ...)
}

# One theme for every chart in the app, so the epidemic curve, the detection
# statistics and the seasonal profile read as a set. Legend beneath the plot:
# it keeps the full plot width for the data and puts the key next to the axis
# the reader has just finished scanning.
cusum_theme <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      legend.position   = "bottom",
      legend.direction  = "horizontal",
      legend.box        = "horizontal",
      legend.margin     = margin(t = 4, b = 0),
      legend.key.width  = unit(22, "pt"),
      plot.title        = element_text(face = "bold"),
      plot.subtitle     = element_text(colour = "grey30"),
      plot.caption      = element_text(colour = "grey40", hjust = 0),
      strip.text        = element_text(face = "bold"),
      panel.grid.minor  = element_blank()
    )
}

METHOD_CHOICES <- c(
  "C1  - vs the previous periods"                  = "C1",
  "C2  - same, with a guardband"                   = "C2",
  "C3  - 3-period accumulation of C2"              = "C3",
  "CUSUM - cumulative sum, k / h"                  = "CUSUM",
  "Farrington - vs the same season in past years"  = "Farrington"
)

# Variables the line list page can colour, stack or cross by. The value is the
# column name in the table prepare_linelist() returns.
LL_LABELS <- c(sex       = "Sex",
               age_group = "Age group",
               status    = "Case classification",
               outcome   = "Outcome",
               district  = "District",
               facility  = "Health facility",
               ta        = "TA")
LL_CHOICES <- setNames(names(LL_LABELS), LL_LABELS)
PLACE_CHOICES <- c("District" = "district", "Health facility" = "facility",
                   "TA" = "ta")
# Starting choices for the variable pickers. Once a file is loaded the server
# replaces them (ll_variable_choices) with the mapped variables plus EVERY
# other column of the line list.
LL_CHOICES_NONE <- c("None" = "none", LL_CHOICES)

# readable name for a variable: a mapped one ("age_group") or a raw column
# ("col:VILLAGE")
ll_label <- function(name) {
  if (is.null(name) || !nzchar(name)) return("")
  if (startsWith(name, "col:")) return(sub("^col:", "", name))
  if (name %in% names(LL_LABELS)) LL_LABELS[[name]] else name
}

# A chart with its own "Download image" button. Every chart in the app has
# one: the picture is saved at print resolution on a white background.
plot_dl <- function(id, height = "380px", width = "100%") {
  tagList(
    plotOutput(id, height = height, width = width),
    div(class = "text-end mb-2",
        downloadButton(paste0("dl_", id), "Download image (PNG)",
                       class = "btn-sm btn-outline-secondary"))
  )
}

# Axis breaks that are whole numbers: a chart of people never needs "2.5"
int_breaks <- function(lims) {
  b <- scales::breaks_pretty()(lims)
  b[abs(b - round(b)) < 1e-9]
}

# "District" -> "district", but keep the acronym "TA"
ll_lower <- function(x) ifelse(x == "TA", x, tolower(x))

# Colours for a categorical variable. Missing and lumped categories are grey so
# they never compete with the real ones for attention.
ll_palette <- function(levels) {
  lv <- as.character(levels)
  special <- lv == LL_MISSING | grepl("^All other", lv)
  k <- sum(!special)
  base <- c("#2c7fb8", "#e67e22", "#41ab5d", "#8856a7",
            "#e7298a", "#a6761d", "#17becf", "#666666")
  cols <- rep("grey70", length(lv))
  if (k > 0)
    cols[!special] <- if (k <= 8) base[seq_len(k)] else grDevices::hcl.colors(k, "Dark 3")
  stats::setNames(cols, lv)
}

# Tables on the line list page: copy / CSV / Excel buttons, no row names.
ll_dt <- function(tab, round_cols = NULL, digits = 1, page = 15) {
  w <- DT::datatable(tab, rownames = FALSE, extensions = "Buttons",
                     options = list(dom = "Bfrtip", pageLength = page,
                                    buttons = c("copy", "csv", "excel"),
                                    scrollX = TRUE))
  if (length(round_cols)) w <- DT::formatRound(w, round_cols, digits)
  w
}

# -----------------------------------------------------------------------------
# UI
# -----------------------------------------------------------------------------
ui <- page_navbar(

  title = "CUSUM Surveillance",
  window_title = "CUSUM Surveillance - abnormal increases in case counts",
  id = "main_nav",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  fillable = c("Overview", "Detection statistics", "Results",
               "Line list analysis"),
  fillable_mobile = FALSE,

  # One sidebar shared by every page: the data selection and the detection
  # settings apply to all three, so they must not reset when the user
  # changes page.
  sidebar = sidebar(
    width = 340,
    accordion(
      id = "sb_acc",
      open = c("Data", "Detection"),

      accordion_panel(
        "Data", icon = icon("file-import"),
        fileInput("file", "Upload CSV or Excel file",
                  accept = c(".csv", ".txt", ".xls", ".xlsx")),
        checkboxInput("use_demo", "Use bundled demo data", value = FALSE),
        uiOutput("sheet_ui"),
        uiOutput("detect_note"),

        radioButtons(
          "input_type", "What is in the file?",
          choices = c("Line list - one row per case"  = "linelist",
                      "Aggregated - counts per row"   = "daily"),
          selected = "linelist"
        ),
        uiOutput("col_pickers"),

        tags$hr(),
        uiOutput("group_ui"),
        uiOutput("filter_ui"),
        uiOutput("filter_val_ui"),

        tags$hr(),
        radioButtons(
          "unit", "Analyse by",
          choices = c("Day" = "day", "Epidemiological week (Mon-Sun)" = "week"),
          selected = "day", inline = TRUE
        ),
        uiOutput("unit_hint"),

        radioButtons(
          "gap_fill", "Days with no row in the file",
          choices = c("Treat as 0 cases"                = "zero",
                      "Treat as missing (not reported)" = "na"),
          selected = "zero"
        ),
        uiOutput("gap_hint"),

        numericInput("date_slack",
                     "Ignore dates far outside the rest of the data (days, 0 = off)",
                     value = 90, min = 0, max = 3650, step = 30),
        helpText(tags$small(
          "A mistyped year (2006 for 2026) would stretch the series across ",
          "years of zeros. A date is set aside only if it lies this many days ",
          "beyond where 98% of the file sits, and the count is shown on the ",
          "Data quality tab. Applies to the charts and to the line list ",
          "analysis."
        ))
      ),

      accordion_panel(
        "Line list analysis", icon = icon("people-group"),
        helpText(tags$small(
          "Choose which column holds each variable. The app guesses from the ",
          "column names - check them. These settings drive the ",
          tags$b("Line list analysis"), " page only; the detection charts are ",
          "not affected. Needs a file with one row per case.")),

        tags$h6("Person"),
        selectInput("ll_sex", "Sex column", choices = c("(none)" = "")),
        selectInput("ll_age", "Age column", choices = c("(none)" = "")),
        helpText(tags$small(
          "Ages written as '6 Months' or '7M' are converted to years.")),
        radioButtons("ll_age_src", "Age groups",
                     choices = c("Cut from the age (consistent bands)" = "derived",
                                 "As recorded in the file"            = "recorded"),
                     selected = "derived"),
        selectInput("ll_age_group", "Recorded age-group column",
                    choices = c("(none)" = "")),
        conditionalPanel(
          "input.ll_age_src == 'derived'",
          selectInput("ll_age_scheme", "Age bands",
                      choices = c("5-year bands"                    = "5yr",
                                  "10-year bands"                   = "10yr",
                                  "Under 5 / 5-14 / 15 and over"    = "u5_5_14_15",
                                  "Under 5 / 5-14 / 15-59 / 60+"    = "u5_5_14_15_59",
                                  "Custom"                          = "custom")),
          conditionalPanel(
            "input.ll_age_scheme == '5yr' || input.ll_age_scheme == '10yr'",
            numericInput("ll_age_top", "Open-ended top band starts at (years)",
                         value = 60, min = 10, max = 100, step = 5)),
          conditionalPanel(
            "input.ll_age_scheme == 'custom'",
            textInput("ll_age_custom",
                      "Lower bound of each band after the first (years)",
                      value = "5, 15, 60"))
        ),

        tags$h6("Place"),
        selectInput("ll_district", "District column", choices = c("(none)" = "")),
        selectInput("ll_facility", "Health facility column", choices = c("(none)" = "")),
        selectInput("ll_ta", "TA column", choices = c("(none)" = "")),

        tags$h6("Time"),
        selectInput("ll_time", "Date used for the time analysis", choices = NULL),
        helpText(tags$small(
          "Date of onset is the epidemiological default. Choose the date ",
          "seen at the health facility to describe when cases presented ",
          "instead - state which you used.")),
        radioButtons("ll_unit", "Group time by",
                     choices = c("Day" = "day", "Epi-week (Mon-Sun)" = "week",
                                 "Month" = "month"),
                     selected = "week", inline = TRUE),

        tags$h6("Case classification and outcome"),
        selectInput("ll_status", "Case classification column (optional)",
                    choices = c("(none)" = "")),
        selectInput("ll_outcome", "Outcome column (optional)",
                    choices = c("(none)" = "")),
        helpText(tags$small(
          "With an outcome column the place, person and age tables also show ",
          "deaths and the case fatality ratio.")),

        tags$h6("Display"),
        numericInput("ll_top_n", "Places / categories shown before 'All other'",
                     value = 15, min = 3, max = 60, step = 1),
        numericInput("ll_binwidth", "Age histogram bar width (years)",
                     value = 5, min = 1, max = 20, step = 1),
        checkboxInput("ll_show_missing", "Show '(not recorded)' as a category", TRUE)
      ),

      accordion_panel(
        "Detection", icon = icon("chart-line"),
        checkboxGroupInput("methods", "Detectors", choices = METHOD_CHOICES,
                           selected = c("C2", "CUSUM")),
        radioButtons("rule", "Combine detectors",
                     choices = c("Any fires (sensitive)" = "any",
                                 "Majority fire"         = "majority",
                                 "All fire (specific)"   = "all"),
                     selected = "any"),
        numericInput("n_consec", "Consecutive signal days required for an alert",
                     value = 1, min = 1, max = 14, step = 1)
      ),

      accordion_panel(
        "Parameters", icon = icon("sliders"),
        numericInput("baseline", "Baseline window (days)",
                     value = 7, min = 3, max = 60, step = 1),
        numericInput("guardband", "Guardband (days excluded before the tested day)",
                     value = 2, min = 0, max = 14, step = 1),
        numericInput("c1_thresh", "C1 / C2 threshold (SD units)",
                     value = 3, min = 0.5, max = 10, step = 0.5),
        numericInput("c3_thresh", "C3 threshold",
                     value = 2, min = 0.5, max = 20, step = 0.5),
        numericInput("k", "CUSUM reference value k (SD units)",
                     value = 0.5, min = 0, max = 5, step = 0.1),
        numericInput("h", "CUSUM decision interval h",
                     value = 3, min = 1, max = 15, step = 0.5),
        numericInput("min_sd", "Minimum baseline SD",
                     value = 0.5, min = 0.01, max = 10, step = 0.1),
        checkboxInput("reset", "Reset CUSUM after a signal", TRUE),
        helpText(tags$small(
          "Smaller k detects smaller shifts sooner; larger h means fewer false ",
          "alarms but slower detection. The minimum SD stops the statistic ",
          "exploding when the baseline is a run of zeros."
        ))
      ),

      accordion_panel(
        "Seasonal baseline", icon = icon("snowflake"),
        helpText(tags$small(
          "Only used when the Farrington detector is selected. It compares each ",
          "period with the same calendar window in previous years, so a normal ",
          "seasonal rise does not read as an outbreak."
        )),
        uiOutput("history_note"),
        numericInput("far_years", "Years of history to use",
                     value = 3, min = 1, max = 10, step = 1),
        numericInput("far_window", "Window either side of the anniversary (periods)",
                     value = 3, min = 0, max = 12, step = 1),
        numericInput("far_alpha", "Significance level",
                     value = 0.05, min = 0.001, max = 0.2, step = 0.005),
        checkboxInput("far_reweight", "Downweight past outbreaks", TRUE),
        checkboxInput("far_trend", "Allow a linear trend", TRUE),
        helpText(tags$small(
          "Downweighting stops last season's epidemic becoming this season's ",
          "definition of normal. A trend is fitted only where there are at ",
          "least three years of history and the coefficient is significant."
        ))
      ),

      accordion_panel(
        "Display", icon = icon("eye"),

        selectInput(
          "x_range", "Show period",
          choices = c("All data"            = "all",
                      "Last 4 weeks"        = "4 weeks",
                      "Last 3 months"       = "3 months",
                      "Last 6 months"       = "6 months",
                      "Last 12 months"      = "12 months",
                      "Last 2 years"        = "2 years",
                      "Custom dates below"  = "custom"),
          selected = "all"
        ),
        helpText(tags$small(
          "Counted back from the last date in the file, not from today. On a ",
          "file that ends months ago, 'last 3 months' means the last three ",
          "months of data."
        )),
        uiOutput("date_range_ui"),

        selectInput(
          "x_breaks", "X-axis labels",
          choices = c("Automatic" = "auto", "Days" = "day", "Weeks" = "week",
                      "Months" = "month", "Quarters" = "quarter",
                      "Years" = "year"),
          selected = "auto"
        ),
        helpText(tags$small(
          "This changes the axis labelling only. The bars stay at the analysis ",
          "unit you set under Data - it does not re-aggregate the counts, so ",
          "the alerts and thresholds still line up with what was tested."
        )),

        numericInput("lag_days", "Recent days subject to reporting delay",
                     value = 0, min = 0, max = 60, step = 1),
        checkboxInput("log_y", "Log scale for case counts", FALSE)
      )
    ),

    hr(),
    downloadButton("download_data", "Download results (CSV)",
                   class = "btn-sm btn-primary"),
    downloadButton("download_plot", "Download chart (PNG)",
                   class = "btn-sm")
  ),

  # --- page 1: overview -----------------------------------------------------
  nav_panel(
    "Overview", icon = icon("chart-column"),

    uiOutput("status_banner"),

    layout_columns(
      fill = FALSE, height = "130px",
      value_box("Days monitored",  textOutput("vb_days")),
      value_box("Total cases",     textOutput("vb_cases")),
      value_box("Days flagged",    textOutput("vb_flagged")),
      value_box("Alert episodes",  textOutput("vb_episodes")),
      value_box("Last alert",      textOutput("vb_last"))
    ),

    # fill = TRUE plus height = "100%" on the plot: the card claims the space
    # the boxes and banner leave, and the chart grows into it
    card(
      fill = TRUE, full_screen = TRUE,
      card_header("Epidemic curve with detection threshold and alerts"),
      plotOutput("epicurve", height = "100%")
    )
  ),

  # --- page 2: detection statistics -----------------------------------------
  nav_panel(
    "Detection statistics", icon = icon("wave-square"),

    card(
      fill = TRUE, full_screen = TRUE,
      card_header("Detector values against their thresholds"),
      plotOutput("statplot", height = "100%"),
      card_footer(downloadButton("dl_statplot", "Download image (PNG)",
                                 class = "btn-sm btn-outline-secondary"))
    ),

    accordion(
      open = FALSE,
      accordion_panel("How to read this page", icon = icon("circle-question"),
                      uiOutput("stat_help"))
    )
  ),

  # --- page 3: results ------------------------------------------------------
  nav_panel(
    "Results", icon = icon("table"),

    navset_card_tab(
      full_screen = TRUE, height = "100%",
      nav_panel("Summary", uiOutput("analysis_summary")),
      nav_panel("Alert episodes",
                DT::dataTableOutput("episode_table", height = "100%")),
      nav_panel(
        "Daily results",
        checkboxInput("flagged_only", "Show flagged days only", FALSE),
        DT::dataTableOutput("cusum_table", height = "100%")
      ),
      nav_panel(
        "District scan",
        helpText("Every district run separately with the current settings. ",
                 "Sorted so anything alerting on its most recent day is at the top."),
        DT::dataTableOutput("scan_table", height = "100%")
      ),
      nav_panel(
        "Seasonality",
        scroll_panel(
          helpText("Cases by week of year, one line per calendar year. If the ",
                   "lines rise and fall together, the disease has a season here ",
                   "and the seasonal baseline is the right tool."),
          plot_dl("season_plot", height = "420px"),
          uiOutput("season_note")
        )
      ),
      nav_panel("Data quality", uiOutput("quality")),
      nav_panel("Method notes", uiOutput("notes"))
    )
  ),

  # --- page: line list analysis ---------------------------------------------
  nav_panel(
    "Line list analysis", icon = icon("people-group"),

    uiOutput("ll_banner"),

    navset_card_tab(
      full_screen = TRUE, height = "100%",

      nav_panel("Summary",
        scroll_panel(
          layout_columns(
            fill = FALSE, height = "120px",
            value_box("Cases",            textOutput("ll_vb_cases")),
            value_box("Deaths",           textOutput("ll_vb_deaths")),
            value_box("Median age",       textOutput("ll_vb_age")),
            value_box("Male : female",    textOutput("ll_vb_sex")),
            value_box("Busiest period",   textOutput("ll_vb_peak"))
          ),
          uiOutput("ll_reach"),
          tags$h6("What was found in the data"),
          uiOutput("ll_notes_ui")
        )),

      nav_panel("Person",
        navset_pill(
          nav_panel("Age",
            scroll_panel(
              checkboxInput("ll_age_by_sex", "Colour by sex", TRUE),
              plot_dl("ll_age_hist", height = "340px"),
              conditionalPanel("output.ll_has_outcome",
                               plot_dl("ll_age_hist_d", height = "340px")),
              tags$h6("Age in years"),
              DT::dataTableOutput("ll_age_tab"))),
          nav_panel("Age group",
            scroll_panel(
              plot_dl("ll_agegrp_plot", height = "340px"),
              conditionalPanel("output.ll_has_outcome",
                               plot_dl("ll_agegrp_plot_d", height = "340px")),
              DT::dataTableOutput("ll_agegrp_tab"))),
          nav_panel("Sex",
            scroll_panel(
              plot_dl("ll_sex_plot", height = "300px"),
              conditionalPanel("output.ll_has_outcome",
                               plot_dl("ll_sex_plot_d", height = "300px")),
              DT::dataTableOutput("ll_sex_tab"))),
          nav_panel("Age and sex",
            scroll_panel(
              plot_dl("ll_pyramid", height = "420px"),
              conditionalPanel("output.ll_has_outcome",
                               plot_dl("ll_pyramid_d", height = "420px")),
              uiOutput("ll_pyramid_note"),
              tags$h6("Cases by age group and sex"),
              DT::dataTableOutput("ll_pyramid_tab")))
        )),

      nav_panel("Place",
        scroll_panel(
          layout_columns(
            col_widths = c(6, 3, 3), fill = FALSE,
            selectInput("ll_place_level", "Show cases by", choices = PLACE_CHOICES),
            numericInput("ll_place_n1", "First chart (cases): top", value = 10, min = 1,
                         max = 200, step = 1),
            numericInput("ll_place_n2", "Second chart (deaths): top", value = 30, min = 1,
                         max = 200, step = 1)),
          helpText(tags$small(
            "Every place variable in the line list can be chosen. The first ",
            "chart shows cases; the second shows deaths when an outcome ",
            "column is chosen (cases again if there is none). Raise the ",
            "numbers to see more places. Pick districts in the sidebar to ",
            "look at the facilities or TAs inside them.")),
          plot_dl("ll_place_plot", height = "auto"),
          plot_dl("ll_place_plot2", height = "auto"),
          tags$h6("All places"),
          DT::dataTableOutput("ll_place_tab"))),

      nav_panel("Time",
        scroll_panel(
          selectInput("ll_time_strat", "Colour the bars by",
                      choices = LL_CHOICES_NONE, selected = "none"),
          textAreaInput("ll_events",
                        "Mark events on the epidemic curve (one per line: date: description)",
                        value = "", rows = 3, width = "100%",
                        placeholder = "2026-06-05: Oral cholera vaccine campaign"),
          uiOutput("ll_events_note"),
          plot_dl("ll_time_plot", height = "400px"),
          uiOutput("ll_time_note"),
          tags$hr(),

          tags$h6("Change in cases: the last days against the same number of days before"),
          layout_columns(
            col_widths = c(3, 3, 3, 3), fill = FALSE,
            selectInput("ll_chg_place", "Rows", choices = PLACE_CHOICES),
            numericInput("ll_chg_days", "Days in each window", value = 7,
                         min = 1, max = 60, step = 1),
            div(checkboxInput("ll_chg_latest", "End on the latest date in the data", TRUE),
                conditionalPanel("!input.ll_chg_latest",
                                 dateInput("ll_chg_end", "Last day of the latest window"))),
            selectizeInput("ll_chg_conf", "Counted as confirmed", choices = NULL,
                           multiple = TRUE)),
          uiOutput("ll_change_note"),
          plotOutput("ll_change_plot", width = "1056px", height = "auto"),
          div(class = "mb-2",
              downloadButton("dl_ll_change", "Download table as image (PNG)",
                             class = "btn-sm btn-outline-secondary"),
              downloadButton("dl_ll_change_csv", "Download table (CSV)",
                             class = "btn-sm btn-outline-secondary")),
          tags$hr(),

          tags$h6("Where and when"),
          layout_columns(
            col_widths = c(8, 4), fill = FALSE,
            selectInput("ll_heat_place", "Place x time grid by",
                        choices = LL_CHOICES, selected = "district"),
            numericInput("ll_heat_n", "Rows on the vertical axis: top", value = 15,
                         min = 1, max = 200, step = 1)),
          plot_dl("ll_heat", height = "auto"),
          tags$hr(),

          tags$h6("Days since the last reported case"),
          layout_columns(
            col_widths = c(4, 4, 4), fill = FALSE,
            selectInput("ll_last_place", "By", choices = PLACE_CHOICES),
            selectInput("ll_last_date", "Counted from the", choices = NULL),
            numericInput("ll_last_n", "Rows shown: top", value = 30, min = 1,
                         max = 300, step = 1)),
          layout_columns(
            col_widths = c(6, 6), fill = FALSE,
            numericInput("ll_last_thr", "Mark places quiet for at least (days)",
                         value = 28, min = 1, max = 365, step = 1),
            div(checkboxInput("ll_last_today", "Count to today's date (system date)", TRUE),
                conditionalPanel("!input.ll_last_today",
                                 dateInput("ll_last_asof", "Count to this date")))),
          uiOutput("ll_last_note"),
          plot_dl("ll_last_plot", height = "auto"),
          DT::dataTableOutput("ll_last_tab"),
          tags$hr(),

          tags$h6("Cases per period"),
          DT::dataTableOutput("ll_time_tab"))),

      nav_panel("Cross-tabulation",
        scroll_panel(
          layout_columns(
            col_widths = c(4, 4, 4), fill = FALSE,
            selectInput("ll_xt_row", "Rows", choices = LL_CHOICES,
                        selected = "age_group"),
            selectInput("ll_xt_col", "Columns", choices = LL_CHOICES,
                        selected = "sex"),
            radioButtons("ll_xt_pct", "Show",
                         choices = c("Counts" = "count", "Row %" = "row",
                                     "Column %" = "col"))),
          DT::dataTableOutput("ll_xt_tab"),
          uiOutput("ll_xt_note"))),

      nav_panel("Data cleaning",
        scroll_panel(
          helpText("Every value the app changed to make the groups consistent. ",
                   "Nothing is dropped: a value that cannot be read is counted ",
                   "as '(not recorded)'."),
          DT::dataTableOutput("ll_recode_tab"),
          tags$hr(),
          tags$h6("Download a clean line list"),
          helpText(
            "The whole line list with this cleaning applied: standardised sex, ",
            "outcome, classification and place names, age in years, age ",
            "groups, every date column as a real date (YYYY-MM-DD) with ",
            "unreadable or implausible dates left blank, and an ISO epi-week ",
            "for the date chosen in the sidebar. Blank means not recorded."),
          checkboxInput("ll_clean_pii",
                        "Remove direct identifiers (name, phone, address ...)", TRUE),
          checkboxInput("ll_clean_selected",
                        "Only the rows selected in the sidebar (district / other filter)",
                        FALSE),
          uiOutput("ll_clean_note"),
          downloadButton("ll_download_clean", "Download clean line list (CSV)",
                         class = "btn-primary btn-sm"),
          tags$hr(),
          downloadButton("ll_download", "Download analysis table only (CSV)",
                         class = "btn-sm btn-outline-secondary"),
          helpText(tags$small(
            "The analysis table holds only the variables chosen in the ",
            "sidebar, as used in the charts.")))
      )
    )
  ),

  # --- page 4: help ---------------------------------------------------------
  nav_panel(
    "Help", icon = icon("circle-question"),

    layout_columns(
      col_widths = c(8, 4),

      card(
        card_header("Using this app, start to finish"),
        card_body(

          tags$h5("What it does"),
          tags$p(
            "It watches a daily count of cases and tells you which days are ",
            "higher than the preceding weeks would lead you to expect. It is a ",
            "prompt to investigate, not a diagnosis of an outbreak: every ",
            "signal still has to be checked against the line list, the ",
            "laboratory and the district."),

          tags$hr(),
          tags$h5("Step 1 - Load your data"),
          tags$p("Sidebar, ", tags$b("Data"), " section."),
          tags$ul(
            tags$li("CSV, TXT, XLS or XLSX, up to 100 MB."),
            tags$li("The file needs a date column and either a count column or ",
                    "one row per case. A district column is optional but ",
                    "unlocks the District scan."),
            tags$li("For an Excel workbook with several sheets, pick the sheet ",
                    "from the dropdown that appears - it does not assume the ",
                    "first one."),
            tags$li(tags$b("Use bundled demo data"), " loads the example file ",
                    "if you just want to see how it behaves.")
          ),

          tags$h5("Step 2 - Check what was detected"),
          tags$p(
            "A blue box appears saying what the app worked out: whether the ",
            "file is a line list or already aggregated, which column it is ",
            "dating cases by, what it is counting, and which column holds the ",
            "district. ", tags$b("Read that line before anything else."),
            " Everything downstream depends on it, and every part of it can be ",
            "overridden in the controls just below."),
          tags$p(
            "Date columns are chosen by testing which values actually parse as ",
            "dates, and onset is preferred over other dates when it exists. If ",
            "your reporting workflow counts cases on date of presentation ",
            "instead, change it - and say which you used on anything you ",
            "publish, because they answer different questions."),

          tags$h5("Aggregate exports (DHIS2 and similar)"),
          tags$p(
            "A routine export usually carries a period label rather than a ",
            "date, and one row per reporting unit. Both are handled ",
            "automatically, but two things are worth knowing."),
          tags$ul(
            tags$li(tags$b("Period labels are converted to dates. "),
                    "Weekly labels such as ", tags$code("W1 2026"), ", ",
                    tags$code("2026-W01"), " or ", tags$code("Week 1 2026"),
                    " become the Monday of that ISO week - ISO week 1 is the ",
                    "week containing 4 January, so ", tags$code("W1 2026"),
                    " starts on 29 December 2025. Monthly (",
                    tags$code("January 2026"), ", ", tags$code("2026-01"),
                    ") and quarterly (", tags$code("Q1 2026"),
                    ") labels become the first day of the period."),
            tags$li(tags$b("A weekly file is analysed weekly. "),
                    "When the app sees one row per week it fixes the analysis ",
                    "unit to weeks. Running it by day would put the whole ",
                    "week's cases on a Monday with six zeros after it, and ",
                    "every reported week would read as a spike."),
            tags$li(tags$b("Future periods are dropped. "),
                    "An export covering a whole calendar year includes the ",
                    "periods still to come, which arrive as zeros. They are ",
                    "excluded and counted on the Data quality tab.")
          ),
          div(class = "alert alert-danger py-2", tags$small(
            tags$b("The parent row. "),
            "Exports often list the national total beside the zones that make ",
            "it up, or a district beside its facilities. Adding everything ",
            "together then counts every case twice. The app checks whether any ",
            "level equals the sum of the rest and, if so, warns and excludes ",
            "it from combined totals - there is a tick box to put it back. If ",
            "you want the national figure, select that level on its own rather ",
            "than untick the guard.")),

          tags$h5("Step 3 - Set the case definition"),
          tags$p(
            "For an aggregated file, ", tags$b("Case definition - columns to add up"),
            " controls what counts as a case. Picking ", tags$code("Suspected cases"),
            " alone and picking ", tags$code("Suspected cases"), " + ",
            tags$code("Confirmed cases"), " give different series and different ",
            "alerts. Only add columns that count ", tags$em("different"), " cases: ",
            "a laboratory positivity column usually overlaps the case columns, ",
            "and adding it double counts. The app warns when it spots this."),

          tags$h5("Step 4 - Choose a district"),
          tags$p(
            "The ", tags$b("District / area column"), " picker sits under the ",
            "column controls. Leave the value box empty for the national total, ",
            "or select one or more districts to analyse just those."),
          tags$p(
            "Matching ignores capitalisation, so selecting ", tags$code("Suspect"),
            " also picks up rows recorded as ", tags$code("suspect"), "."),
          div(class = "alert alert-info py-2", tags$small(
            tags$b("Do not rely on the national total alone. "),
            "Cases spread thinly across twenty districts look like background; ",
            "the same number in one district is an outbreak. Open ",
            tags$b("Results > District scan"), " - it runs every district ",
            "separately and puts anything alerting on its most recent day at ",
            "the top.")),

          tags$h5("Step 5 - Read the Overview"),
          tags$ul(
            tags$li("Grey bars are reported cases per day."),
            tags$li("The blue line is the expected count from the rolling baseline."),
            tags$li("The orange dashed line is the alert threshold in case units - ",
                    "this is the number to quote in a bulletin."),
            tags$li("Red dots are days that met the alert rule."),
            tags$li("The shaded band on the right is the reporting-delay window ",
                    "you set under Display. Days in it are usually incomplete ",
                    "and should not be read at face value.")
          ),

          tags$h6(tags$b("Changing what the chart shows")),
          tags$p("Sidebar, ", tags$b("Display"), " section. These affect the ",
                 "charts only - not the detection."),
          tags$div(class = "table-responsive", tags$table(
            class = "table table-sm table-striped align-middle",
            tags$tbody(
              tags$tr(tags$td(tags$b("Show period"), style = "width:26%"),
                      tags$td("Zoom to the last 4 weeks, 3 / 6 / 12 months, 2 years, or all of it. Counted back from the ", tags$b("last date in the file"), ", not from today - so on a file that ends months ago, 'last 3 months' still means the last three months of data. Choose 'Custom dates below' for an exact window.")),
              tags$tr(tags$td(tags$b("X-axis labels")),
                      tags$td("Label the axis by day, week, month, quarter or year. 'Automatic' picks a sensible spacing for the window you are showing. If a choice would produce too many labels the interval is widened so the axis stays readable.")),
              tags$tr(tags$td(tags$b("Reporting delay")),
                      tags$td("Shades the most recent N days, so incomplete periods are visibly marked rather than read at face value.")),
              tags$tr(tags$td(tags$b("Log scale")),
                      tags$td("Useful when one large outbreak flattens everything else - the baseline and threshold lines become visible again."))
            )
          )),
          div(class = "alert alert-info py-2", tags$small(
            tags$b("Axis labels are not aggregation. "),
            "Setting the axis to Months relabels the axis; it does not sum the ",
            "counts into monthly bars. The bars stay at the analysis unit you ",
            "set under Data, so the alerts and thresholds still line up with ",
            "what was actually tested. If you want the analysis itself done on ",
            "a coarser unit, change ", tags$b("Analyse by"), " instead."
          )),

          tags$hr(),
          tags$h5("Step 6 - Tune the settings"),
          tags$p("Sidebar, ", tags$b("Detection"), " and ", tags$b("Parameters"),
                 " sections. Changes apply immediately, on every page."),

          tags$div(class = "table-responsive", tags$table(
            class = "table table-sm table-striped align-middle",
            tags$thead(tags$tr(
              tags$th("Setting"), tags$th("What it controls"),
              tags$th("Turn it up when...")
            )),
            tags$tbody(
              tags$tr(tags$td(tags$b("Detectors")),
                      tags$td("Which methods run. C2 and CUSUM is a sound default."),
                      tags$td("Add C3 for more sensitivity; drop to one for fewer alarms.")),
              tags$tr(tags$td(tags$b("Combine detectors")),
                      tags$td("Whether any, most or all selected detectors must fire."),
                      tags$td("'All' when you are drowning in alarms; 'any' when you cannot afford to miss one.")),
              tags$tr(tags$td(tags$b("Consecutive signal days")),
                      tags$td("How many days in a row must signal before it counts as an alert."),
                      tags$td("Raise to 2 or 3 to filter out one-day blips.")),
              tags$tr(tags$td(tags$b("Baseline window")),
                      tags$td("How many days of history define 'normal'."),
                      tags$td("Lengthen for noisy low-count data; shorten to track a fast-moving trend.")),
              tags$tr(tags$td(tags$b("Guardband")),
                      tags$td("Days skipped between the baseline and the day tested."),
                      tags$td("Keep at 2 or more, otherwise the first days of an outbreak inflate their own baseline and hide it.")),
              tags$tr(tags$td(tags$b("C1 / C2 threshold")),
                      tags$td("How many SD above the baseline mean triggers a signal."),
                      tags$td("Raise for fewer, more certain alarms; lower to catch smaller rises.")),
              tags$tr(tags$td(tags$b("CUSUM k")),
                      tags$td("The size of shift, in SD, that the CUSUM is tuned to detect."),
                      tags$td("Lower k for small sustained rises; higher k to react only to large jumps.")),
              tags$tr(tags$td(tags$b("CUSUM h")),
                      tags$td("How much accumulated evidence is needed to signal."),
                      tags$td("Raise for fewer false alarms, at the cost of slower detection.")),
              tags$tr(tags$td(tags$b("Minimum baseline SD")),
                      tags$td("A floor on the baseline standard deviation."),
                      tags$td("Raise it when a low-count series alarms on trivial jumps such as 0 to 3.")),
              tags$tr(tags$td(tags$b("Days with no row")),
                      tags$td("Whether an absent day means zero cases or no report."),
                      tags$td("'0' suits a line list; 'not reported' suits aggregated returns with reporting gaps."))
            )
          )),

          tags$h5("Understanding the minimum SD"),
          tags$p(
            "The detectors work in standard deviations above the baseline mean, ",
            "so when the preceding week is a run of zeros the SD is zero and any ",
            "single case looks infinitely unusual. The minimum SD is a floor on ",
            "that denominator. At the default of 0.5, going from a quiet week to ",
            "3 cases in a day registers as a large but finite excess. Raise it ",
            "to around 1 if a low-count district is alarming constantly; lower ",
            "it if you are confident the zeros are real and want maximum ",
            "sensitivity."),

          tags$hr(),
          tags$h5("Step 7 - Describe the cases (line list analysis)"),
          tags$p(
            "For a line list, the ", tags$b("Line list analysis"), " page ",
            "describes who, where and when. Open the ",
            tags$b("Line list analysis"), " section of the sidebar and check ",
            "which column is which - the app guesses from the names."),
          tags$ul(
            tags$li(tags$b("Person. "), "Age (histogram and summary), age ",
                    "group, sex, and an age-sex pyramid with a table. Each ",
                    "has a second chart of deaths when an outcome column is ",
                    "chosen. Age groups can be ",
                    "cut from the age in 5-year, 10-year, child/adult or your ",
                    "own bands, or taken as recorded in the file."),
            tags$li(tags$b("Place. "), "Cases by district, health facility, TA, ",
                    "village or any other place column. One chart shows cases ",
                    "(the top 10 by default) and a second shows deaths when an ",
                    "outcome column is chosen; both counts can be raised. The ",
                    "table lists every place. Select districts in the Data ",
                    "section to look at the facilities or TAs inside them."),
            tags$li(tags$b("Time. "), "Epidemic curve by day, epi-week or ",
                    "month, coloured by any variable in the line list, with ",
                    "events marked on it (type one per line, for example ",
                    "'2026-06-05: Oral cholera vaccine campaign'), plus a ",
                    "place-by-time grid that shows how the ",
                    "outbreak moved. The date seen at the health facility is ",
                    "used by default; choose the date of onset in the sidebar ",
                    "if you prefer - and say which you used."),
            tags$li(tags$b("Cross-tabulation. "), "Any two columns of the ",
                    "line list against each other as counts, row % or column %, with a ",
                    "chi-square test."),
            tags$li(tags$b("Days since the last case. "), "After the grid, ",
                    "a chart of how many days have passed since each ",
                    "district, facility, TA or village last reported a case: ",
                    "today's date (the computer's date) minus the latest date ",
                    "of onset or date seen at the health facility there. Places ",
                    "quiet for at least the number of days you set are shown in ",
                    "a different colour. The table lists every place."),
            tags$li(tags$b("Change in cases. "), "On the Time tab, a table of ",
                    "suspect, confirmed and total cases in the last 7 days ",
                    "against the 7 days before, by district, facility or TA, ",
                    "with the percentage change (red = rose, green = fell or ",
                    "held; Inf = cases appeared where there were none). It is ",
                    "drawn as a picture so it can be saved as a PNG for a ",
                    "bulletin. The length of the windows and their end date ",
                    "can be changed."),
            tags$li(tags$b("Downloads. "), "Every chart has a Download image ",
                    "button (PNG, white background, print resolution). The ",
                    "Data cleaning tab downloads the whole line list, cleaned, ",
                    "with direct identifiers removed unless you untick that ",
                    "box."),
            tags$li(tags$b("Deaths. "), "If an outcome column is chosen, the ",
                    "tables add deaths and the case fatality ratio. Cases ",
                    "with no outcome are left out of the ",
                    "denominator rather than counted as survivors.")),
          div(class = "alert alert-info py-2", tags$small(
            tags$b("Cleaning is automatic and visible. "),
            "Spelling and case variants are merged ('M', 'male' and 'Male'; ",
            "'kapeni' and 'Kapeni'), ages written in months are converted, ",
            "and age-group labels that a spreadsheet turned into dates ",
            "('09-May' for 5-9) are restored. The Summary and Data cleaning ",
            "tabs list every change. Counts here are numbers of cases, not ",
            "rates - the line list carries no population denominator.")),

          tags$hr(),
          tags$h5("What the results tables show"),

          tags$h6(tags$b("District scan")),
          tags$p(tags$small(
            "Column headings say 'Days' or 'Weeks' depending on the analysis ",
            "unit you chose.")),
          tags$div(class = "table-responsive", tags$table(
            class = "table table-sm table-striped align-middle",
            tags$thead(tags$tr(tags$th("Column"), tags$th("What it means"))),
            tags$tbody(
              tags$tr(tags$td(tags$b("District")),
                      tags$td("One row per area in your district column, each run separately through the same detectors.")),
              tags$tr(tags$td(tags$b("Alerting now")),
                      tags$td("Whether the most recent period met the alert rule. This is the triage column - it answers 'where do I look today'. Highlighted red when YES.")),
              tags$tr(tags$td(tags$b("Cases")),
                      tags$td("Total cases in that district across the whole series, under your case definition.")),
              tags$tr(tags$td(tags$b("Days / Weeks in series")),
                      tags$td("How many calendar periods that district's series spans, from its first case to its last - including quiet periods with no cases. It is a measure of how much history there is, not of disease.")),
              tags$tr(tags$td(tags$b("Days / Weeks flagged")),
                      tags$td("How many individual periods met the alert rule.")),
              tags$tr(tags$td(tags$b("Episodes")),
                      tags$td("Runs of consecutive flagged periods, grouped into one. Six flagged days that ran together are one episode, not six - which is why this number is usually smaller than the one beside it.")),
              tags$tr(tags$td(tags$b("Last alert")),
                      tags$td("The end date of the most recent episode. Blank means the district has never alerted under these settings.")),
              tags$tr(tags$td(tags$b("Note")),
                      tags$td(tags$span("'too little history for a baseline' means the district could ", tags$b("not be assessed"), " - which is not the same as assessed and found quiet. Treat it as unknown, not as reassurance.")))
            )
          )),

          div(class = "alert alert-info py-2", tags$small(
            tags$b("Flagged periods versus episodes. "),
            "A district with 8 flagged days in 1 episode had one sustained ",
            "event. A district with 8 flagged days across 8 episodes has a ",
            "noisy series, or settings that are too sensitive. Same count, ",
            "very different situations - read the two columns together.")),

          tags$h6(tags$b("Alert episodes")),
          tags$div(class = "table-responsive", tags$table(
            class = "table table-sm table-striped align-middle",
            tags$thead(tags$tr(tags$th("Column"), tags$th("What it means"))),
            tags$tbody(
              tags$tr(tags$td(tags$b("start, end")),
                      tags$td("First and last period of the run of consecutive alerts.")),
              tags$tr(tags$td(tags$b("duration")),
                      tags$td("Length of the episode in periods - days or weeks, whichever you are analysing by.")),
              tags$tr(tags$td(tags$b("total_cases")),
                      tags$td("Cases actually reported across the episode.")),
              tags$tr(tags$td(tags$b("peak_cases, peak_date")),
                      tags$td("The highest single period in the episode, and when it fell.")),
              tags$tr(tags$td(tags$b("expected_cases")),
                      tags$td("What the baseline predicted across those same periods.")),
              tags$tr(tags$td(tags$b("excess_cases")),
                      tags$td("Observed minus expected. This is the number to quote as the size of the event: '58 cases against an expected 21, an excess of 37'."))
            )
          )),

          tags$h6(tags$b("Daily results")),
          tags$p("One row per period, with the working behind every signal."),
          tags$ul(
            tags$li(tags$code("daily_cases"), " - the count for that period, ",
                    "under your case definition."),
            tags$li(tags$code("imputed"), " - TRUE where the period had no row ",
                    "in the file and was filled in."),
            tags$li(tags$code("n_days"), ", ", tags$code("complete"),
                    " - how many calendar days the period covers, and whether ",
                    "it is a full one. Part-periods at the edges of a weekly ",
                    "series under-count."),
            tags$li(tags$code("c1_value"), ", ", tags$code("c2_value"),
                    " - standard deviations above the baseline mean."),
            tags$li(tags$code("c3_value"), " - the three-period accumulation of C2."),
            tags$li(tags$code("cusum_value"), " - the accumulated CUSUM statistic."),
            tags$li(tags$code("far_value"), " - the Farrington exceedance ratio. ",
                    "It crosses 1 exactly when the count crosses the seasonal ",
                    "threshold."),
            tags$li(tags$code("expected"), ", ", tags$code("threshold"),
                    " - the rolling baseline and its alert level, in case units."),
            tags$li(tags$code("far_expected"), ", ", tags$code("far_threshold"),
                    " - the same two, from the seasonal baseline."),
            tags$li(tags$code("c1_signal"), " ... ", tags$code("far_signal"),
                    " - 1 where that individual detector fired, NA where it had ",
                    "no baseline to work from."),
            tags$li(tags$code("signal"), " - the detectors combined by your ",
                    "any / majority / all rule."),
            tags$li(tags$code("alert"), " - a signal that also satisfied the ",
                    "consecutive-period rule. This is the column the charts, ",
                    "the episodes and the district scan all use.")
          ),
          tags$p(tags$small(
            tags$b("NA is not zero. "), "A blank or NA in any detector column ",
            "means there was no baseline yet - the warm-up period, or too ",
            "little history for a seasonal baseline. It means not assessable, ",
            "never 'assessed and clear'.")),

          tags$hr(),
          tags$h5("Common situations"),
          tags$ul(
            tags$li(tags$b("Too many alarms. "), "Require 2-3 consecutive days ",
                    "first - it is the cheapest fix. Then switch the rule to ",
                    "'all fire', raise the C1/C2 threshold, or raise the ",
                    "minimum SD if counts are low."),
            tags$li(tags$b("It missed an outbreak I know about. "), "Check the ",
                    "guardband is at least 2, lower CUSUM k, and confirm your ",
                    "case definition includes the columns those cases sit in."),
            tags$li(tags$b("Everything alarms at the start of the series. "),
                    "Early baselines are near zero. Restrict the display period ",
                    "to when reporting was actually running."),
            tags$li(tags$b("A seasonal disease drifts at season onset. "),
                    "A rolling one-week baseline cannot know about last year. ",
                    "Treat early-season signals with care - see the caution below.")
          ),

          tags$hr(),
          tags$h5("Cautions"),
          tags$ul(
            tags$li("A statistical signal is a prompt to investigate. Verify ",
                    "before acting."),
            tags$li("C1, C2, C3 and the CUSUM assume no strong seasonality ",
                    "within the baseline window. For a seasonal disease - ILI, ",
                    "SARI, malaria - select the Farrington detector and analyse ",
                    "by week instead. Check the Seasonality tab first to ",
                    "confirm the season is actually there."),
            tags$li("Recent days are usually incomplete. Set the ",
                    "reporting-delay window so partial days are visibly shaded."),
            tags$li("Line lists contain direct identifiers. Aggregation drops ",
                    "them and nothing identifiable reaches the charts or the ",
                    "CSV download, but the source file should still be handled ",
                    "under your data-sharing agreement.")
          )
        )
      ),

      card(
        card_header("Slide deck"),
        card_body(
          tags$p("A slide deck covering the same walkthrough, for training or ",
                 "for handing to a new user."),
          downloadButton("download_guide", "Download the guide (PPTX)",
                         class = "btn-primary"),
          tags$hr(),
          tags$h6("Quick reference"),
          tags$dl(
            tags$dt("Expected"), tags$dd(tags$small("Baseline mean for that day.")),
            tags$dt("Threshold"), tags$dd(tags$small("Expected + threshold x SD, in case units.")),
            tags$dt("Signal"), tags$dd(tags$small("A day where the detectors fired.")),
            tags$dt("Alert"), tags$dd(tags$small("A signal that also met the consecutive-day rule.")),
            tags$dt("Episode"), tags$dd(tags$small("Consecutive alert days grouped together.")),
            tags$dt("Excess"), tags$dd(tags$small("Observed minus expected across an episode."))
          ),
          tags$hr(),
          tags$h6("Downloads"),
          tags$p(tags$small(
            "The sidebar buttons export the daily results as CSV and the ",
            "epidemic curve as PNG, both reflecting the current settings and ",
            "the selected display period."))
        )
      )
    )
  ),
  nav_item(uiOutput("nav_status", inline = TRUE))
)

# -----------------------------------------------------------------------------
# Server
# -----------------------------------------------------------------------------
server <- function(input, output, session) {

  # --- checking which file is being uploaded -------------------------------------------
  file_info <- reactive({
    if (isTRUE(input$use_demo)) {
      validate(need(file.exists("demo_data.xlsx"),
                    "demo_data.xlsx was not found next to app.R."))
      return(list(path = "demo_data.xlsx", ext = "xlsx"))
    }
    req(input$file)
    list(path = input$file$datapath,
         ext  = tolower(tools::file_ext(input$file$name))) # name, not tempfile
  })

  # Excel workbooks routinely hold the line list alongside pivot tables and some times 
  # dashboards.
  output$sheet_ui <- renderUI({
    fi <- tryCatch(file_info(), error = function(e) NULL)
    if (is.null(fi) || !fi$ext %in% c("xls", "xlsx")) return(NULL)
    sheets <- tryCatch(readxl::excel_sheets(fi$path), error = function(e) NULL)
    if (is.null(sheets) || length(sheets) < 2) return(NULL)
    selectInput("sheet", "Worksheet", choices = sheets, selected = sheets[1])
  })

  raw_data <- reactive({
    fi <- file_info()
    df <- tryCatch({
      if (fi$ext == "csv") {
        readr::read_csv(fi$path, show_col_types = FALSE, guess_max = 100000) # the guess can be increase 
      } else if (fi$ext == "txt") {
        readr::read_delim(fi$path, show_col_types = FALSE, guess_max = 100000)
      } else if (fi$ext %in% c("xls", "xlsx")) {
        sheets <- readxl::excel_sheets(fi$path)
        sh <- if (!is.null(input$sheet) && input$sheet %in% sheets)
                input$sheet else sheets[1]
        readxl::read_excel(fi$path, sheet = sh, guess_max = 100000)
      } else {
        validate("Unsupported file type - upload .csv, .xls or .xlsx.")
      }
    }, error = function(e) {
      validate(paste("Could not read the file:", conditionMessage(e)))
    })

    validate(need(nrow(df) > 0, "That worksheet has no rows."))
    # readxl names unlabelled columns ...1, ...2; drop columns that are entirely
    # empty so the pickers are not cluttered with them
    df <- df[, colSums(!is.na(df)) > 0, drop = FALSE]
    validate(need(ncol(df) >= 2, "That worksheet has fewer than two usable columns."))
    df
  })

  guess_col <- function(cols, patterns, fallback = NULL) {
    for (p in patterns) {
      hit <- grep(p, cols, ignore.case = TRUE, value = TRUE)
      if (length(hit)) return(hit[1])
    }
    fallback
  }

  # --- structure of the file ----------------------------------
  profile <- reactive(profile_file(raw_data()))

  # The detected structure sets the controls; the user can override any of it.
  observeEvent(profile(), {
    p <- profile()
    updateRadioButtons(session, "input_type", selected = p$input_type)
    if (identical(p$grain, "week"))
      updateRadioButtons(session, "unit", selected = "week")
  }, ignoreNULL = TRUE)

  output$detect_note <- renderUI({
    p <- tryCatch(profile(), error = function(e) NULL)
    if (is.null(p)) return(NULL)
    div(class = "alert alert-info py-2",
        tags$small(
          tags$strong("Detected: "),
          sprintf("%s, dated by '%s'%s%s. ",
                  if (p$input_type == "linelist") "a line list"
                  else "counts per row",
                  p$date_col %||% "?",
                  if (length(p$default_counts))
                    paste0(", counting ", paste(p$default_counts, collapse = " + "))
                  else "",
                  if (!is.null(p$group_col))
                    paste0(", grouped by '", p$group_col, "'") else ""),
          "Change anything below if that is wrong."))
  })

  output$col_pickers <- renderUI({
    p <- tryCatch(profile(), error = function(e) NULL); req(p)
    cols <- names(raw_data())
    date_choices <- c(p$date_cols, setdiff(cols, p$date_cols))

    tagList(
      selectInput("date_col", "Date used to count a case",
                  choices = date_choices, selected = p$date_col),
      if (identical(input$input_type, "linelist"))
        helpText(tags$small(
          "Onset is the epidemiological default and is preferred automatically ",
          "when present. Date of presentation or of report answer different ",
          "questions - state which you used on anything you publish."
        )),

      if (identical(input$input_type, "daily")) tagList(
        selectizeInput("count_cols", "Case definition - columns to add up",
                       choices = c(p$count_cols, setdiff(cols, p$count_cols)),
                       selected = p$default_counts, multiple = TRUE,
                       options = list(placeholder = "select one or more")),
        helpText(tags$small(
          "Selecting several columns sums them, which is how you set the case ",
          "definition: 'Suspected' alone, or 'Suspected + Confirmed'. Only add ",
          "columns that count different cases - a lab-positivity column usually ",
          "overlaps the case columns and would double count."
        )),
        uiOutput("overlap_warning")
      )
    )
  })

  count_cols <- reactive({
    if (identical(input$input_type, "linelist")) return(character(0))
    cc <- input$count_cols
    if (is.null(cc)) profile()$default_counts else cc
  })

  output$overlap_warning <- renderUI({
    cc <- count_cols()
    if (length(cc) < 2) return(NULL)
    risky <- cc[grepl("positive|rdt|culture|lab|tested", cc, ignore.case = TRUE)]
    if (!length(risky)) return(NULL)
    div(class = "alert alert-warning py-2",
        tags$small(sprintf(
          "'%s' looks like a laboratory result rather than a separate group of cases. If those cases are already counted in the other columns, the total is inflated.",
          paste(risky, collapse = "', '"))))
  })

  # --- geography ------------------------------------------------------------
  output$group_ui <- renderUI({
    p <- tryCatch(profile(), error = function(e) NULL); req(p)
    cols <- names(raw_data())
    tagList(
      selectInput("group_col", "District / area column",
                  choices = c("(none)" = "", p$group_cols,
                              setdiff(cols, p$group_cols)),
                  selected = p$group_col %||% ""),
      uiOutput("aggregate_ui"),
      uiOutput("group_vals_ui")
    )
  })

  output$group_vals_ui <- renderUI({
    df <- tryCatch(raw_data(), error = function(e) NULL); req(df)
    v <- filter_values(df, input$group_col)
    if (!length(v)) return(NULL)
    tagList(
      selectizeInput("group_vals", NULL, choices = v, multiple = TRUE,
                     options = list(placeholder = "all districts combined")),
      helpText(tags$small(
        "Leave empty for the national total, or pick districts to analyse. ",
        "The District scan tab runs all of them separately - a national total ",
        "hides a local outbreak, so use the scan to decide where to look."
      ))
    )
  })

  output$filter_ui <- renderUI({
    p <- tryCatch(profile(), error = function(e) NULL); req(p)
    cols <- names(raw_data())
    selectInput("filter_col", "Other filter (case status, sex, ...)",
                choices = c("(none)" = "", cols),
                selected = guess_col(cols, c("status", "classification"), ""))
  })

  output$filter_val_ui <- renderUI({
    df <- tryCatch(raw_data(), error = function(e) NULL); req(df)
    v <- filter_values(df, input$filter_col)
    if (!length(v)) return(NULL)
    selectizeInput("filter_val", NULL, choices = v, multiple = TRUE,
                   options = list(placeholder = "all values"))
  })

  filter_values <- function(df, col) {
    if (is.null(col) || !nzchar(col) || !col %in% names(df)) return(character(0))
    v <- trimws(as.character(df[[col]]))
    v <- v[!is.na(v) & nzchar(v)]
    v <- unique(v)
    v <- v[!duplicated(tolower(v))]     # collapse Suspect / suspect
    sort(v)
  }

  apply_filter <- function(df, col, vals) {
    if (is.null(col) || !nzchar(col) || !col %in% names(df)) return(df)
    if (is.null(vals) || !length(vals)) return(df)
    key <- trimws(tolower(as.character(df[[col]])))
    df[!is.na(key) & key %in% trimws(tolower(vals)), , drop = FALSE]
  }

  # --- the double-counting guard -------------------------------------------
  # Routine exports carry the parent level beside its children: a national row
  # next to the zones. Summing everything counts every case twice.
  aggregate_level <- reactive({
    df <- raw_data()
    gc <- input$group_col
    if (is.null(gc) || !nzchar(gc)) return(NULL)
    dc <- input$date_col %||% profile()$date_col
    if (is.null(dc) || !dc %in% names(df)) return(NULL)
    tryCatch(detect_aggregate_level(df, dc, gc, count_cols()),
             error = function(e) NULL)
  })

  output$aggregate_ui <- renderUI({
    lv <- tryCatch(aggregate_level(), error = function(e) NULL)
    if (is.null(lv)) return(NULL)
    tagList(
      div(class = "alert alert-danger py-2", tags$small(
        tags$strong(sprintf("'%s' is the total of the other levels. ", lv)),
        "Its value equals the sum of the rest in almost every period, which ",
        "means it is the parent row, not another area. Combining everything ",
        "would count every case twice.")),
      checkboxInput("drop_aggregate",
                    sprintf("Exclude '%s' from combined totals", lv), TRUE)
    )
  })

  # rows after the "other" filter, but before the district selection - this is
  # what the district scan runs on
  scan_base <- reactive({
    df <- apply_filter(raw_data(), input$filter_col, input$filter_val)

    lv <- tryCatch(aggregate_level(), error = function(e) NULL)
    drop <- input$drop_aggregate
    if (is.null(drop)) drop <- TRUE          # default on before the box renders
    if (!is.null(lv) && isTRUE(drop) &&
        !identical(input$group_vals, lv)) {  # unless they asked for it alone
      key <- trimws(as.character(df[[input$group_col]]))
      df <- df[!is.na(key) & key != lv, , drop = FALSE]
    }

    validate(need(nrow(df) > 0, "No rows left after filtering."))
    df
  })

  filtered_raw <- reactive({
    df <- apply_filter(scan_base(), input$group_col, input$group_vals)
    validate(need(nrow(df) > 0, "No rows left for the selected district(s)."))
    df
  })

  # Window of plausible dates, judged on the whole file (after the "other"
  # filter, before the district choice) so that every district is held to the
  # same limits.
  date_win <- reactive({
    df <- scan_base()
    dc <- input$date_col %||% profile()$date_col
    if (is.null(dc) || !dc %in% names(df)) return(NULL)
    plausible_window(parse_date_vector(df[[dc]]), P("date_slack", 90))
  })

  # --- aggregate to a daily series -----------------------------------------
  aggregated <- reactive({
    df <- filtered_raw()
    dc <- input$date_col %||% profile()$date_col
    validate(need(!is.null(dc) && dc %in% names(df),
                  "Select the date column."))
    if (identical(input$input_type, "daily"))
      validate(need(length(count_cols()) > 0,
                    "Select at least one column to count."))
    tryCatch(
      aggregate_daily(df, date_col = dc, count_cols = count_cols(),
                      window = date_win()),
      error = function(e) validate(conditionMessage(e))
    )
  })

  # A file that reports one row per week cannot be analysed by day: the whole
  # week's cases would sit on the Monday with six zeros after it, and every
  # reported week would look like a spike. The detected grain wins.
  unit <- reactive({
    g <- tryCatch(profile()$grain, error = function(e) "day")
    if (identical(g, "week")) "week" else (input$unit %||% "day")
  })
  # the word for one row of the analysis series, used throughout the labels
  unit_word  <- reactive(if (unit() == "week") "week" else "day")
  unit_words <- reactive(if (unit() == "week") "weeks" else "days")

  prepared <- reactive({
    agg <- aggregated()
    g <- profile()$grain
    daily <- tryCatch(
      prepare_series(agg$daily, date_col = "date", count_col = "daily_cases",
                     fill_gaps = TRUE, grain = g,
                     fill_value = if (input$gap_fill == "zero") 0 else NA),
      error = function(e) validate(conditionMessage(e))
    )
    to_period(daily, unit(), source_grain = g)
  })

  output$unit_hint <- renderUI({
    g <- tryCatch(profile()$grain, error = function(e) "day")
    if (identical(g, "week"))
      return(div(class = "alert alert-info py-2", tags$small(
        "This file reports one row per week, so the analysis is fixed to ",
        "weekly. Analysing it by day would place each week's cases on a ",
        "Monday and six zeros after it, and every reported week would read ",
        "as a spike.")))
    if (identical(g, "month"))
      return(div(class = "alert alert-warning py-2", tags$small(
        "This file reports monthly. The app analyses by day or by week, so a ",
        "monthly return gives one populated period per month. Aberration ",
        "detection on twelve points a year is not reliable - use it to view ",
        "the series, not to raise alerts.")))
    if (identical(unit(), "week")) {
      helpText(tags$small(
        "Weekly counts remove the day-of-week attendance pattern that clinic ",
        "data always carries, and are the conventional unit for sentinel ",
        "ILI/SARI reporting. A part-week at either end is shaded on the chart ",
        "rather than dropped."))
    } else {
      helpText(tags$small(
        "Daily is right for an acute outbreak like cholera. For a seasonal ",
        "disease reported through sentinel sites, weekly is usually the ",
        "better unit - and the Farrington detector runs far faster on it."))
    }
  })

  # Baseline and guardband are counted in periods, so their labels follow the
  # unit. Update the labels in place rather than rebuilding the inputs from a
  # renderUI - a uiOutput inside a collapsed accordion panel is suspended, so
  # the inputs would never be created and every downstream reactive would
  # block on them.
  observeEvent(unit(), {
    w <- unit_words()
    updateNumericInput(session, "baseline",
                       label = sprintf("Baseline window (%s)", w))
    updateNumericInput(session, "guardband",
                       label = sprintf("Guardband (%s excluded before the tested %s)",
                                       w, unit_word()))
  }, ignoreInit = TRUE)

  output$history_note <- renderUI({
    d <- tryCatch(prepared(), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    yrs <- years_of_history(d$date)
    if (yrs < 1.05) {
      div(class = "alert alert-warning py-2", tags$small(sprintf(
        "Only %.1f years of history. A seasonal baseline needs at least one full year before it can assess anything, and two or three before it is reliable. Farrington will return 'not assessable' for most of this series.",
        yrs)))
    } else if (yrs < 2.05) {
      div(class = "alert alert-warning py-2", tags$small(sprintf(
        "%.1f years of history - one past season only, which is a thin baseline. With the default window of 3 periods that gives about 7 baseline points per year, below the minimum of 10, so most periods will come back 'not assessable'. Widening the window either side will make them assessable, at the cost of a looser definition of 'this time of year'. Treat borderline signals with caution.",
        yrs)))
    } else {
      div(class = "alert alert-success py-2", tags$small(sprintf(
        "%.1f years of history available.", yrs)))
    }
  })

  # --- gap-filling advice depends on what the file is -----------------------
  output$gap_hint <- renderUI({
    if (identical(input$input_type, "linelist")) {
      helpText(tags$small(
        "For a line list, 'treat as 0' is usually right: a day with no case ",
        "recorded genuinely had no case reported. Switch to 'missing' only if ",
        "you know reporting itself stopped for a period."
      ))
    } else {
      helpText(tags$small(
        "For aggregated reports, an absent day is normally a reporting gap ",
        "rather than a true zero. 'Treat as 0' will drag the baseline down and ",
        "produce false alarms when reporting resumes."
      ))
    }
  })

  # --- data quality note ----------------------------------------------------
  # --- analysis summary (its own Results tab) -------------------------------
  # Provenance, on its own page: anyone reading a figure taken from this app
  # needs to know what period it covers, how current the data are, and under
  # what case definition and settings it was produced.
  output$analysis_summary <- renderUI({
    p <- tryCatch(prepared(), error = function(e) NULL)
    if (is.null(p))
      return(helpText("Load a file to see the analysis summary."))
    q  <- tryCatch(aggregated()$quality, error = function(e) NULL)
    sh <- tryCatch(shown(), error = function(e) NULL)

    u <- unit(); uw <- unit_word(); uws <- unit_words()
    gen <- Sys.time()
    cc  <- tryCatch(count_cols(), error = function(e) character(0))

    vals   <- p$daily_cases
    nz     <- vals[!is.na(vals)]
    peak_i <- if (length(nz)) which.max(replace(vals, is.na(vals), -Inf)) else NA
    last_d <- max(p$date)
    # a period start is the START of the period, so weekly data run to the end
    # of that week
    cover_to <- if (u == "week") last_d + 6 else last_d
    lag_days <- as.integer(as.Date(gen) - cover_to)
    last_case <- if (any(!is.na(vals) & vals > 0))
      max(p$date[!is.na(vals) & vals > 0]) else NA

    row <- function(k, v) tags$tr(
      tags$th(scope = "row", style = "width:34%;font-weight:600;", k),
      tags$td(v))

    scroll_panel(
      # the currency warning is the point of the whole tab
      if (!is.na(lag_days) && lag_days > (if (u == "week") 21 else 14))
        div(class = "alert alert-warning", tags$small(sprintf(
          "The most recent data in this file end on %s, %d days before this report was generated. Anything described as 'current' here is %d days out of date.",
          format(cover_to, "%d %b %Y"), lag_days, lag_days))),

      tags$div(class = "table-responsive", tags$table(
        class = "table table-sm table-striped align-middle",
        tags$tbody(
          row("Report generated", format(gen, "%d %B %Y, %H:%M")),
          row("Data cover up to",
              sprintf("%s (%s)", format(cover_to, "%d %B %Y"),
                      if (lag_days <= 0) "same day as this report"
                      else sprintf("%d day%s before this report", lag_days,
                                   if (lag_days == 1) "" else "s"))),
          row("Reporting period",
              sprintf("%s to %s (%s %s)",
                      format(min(p$date), "%d %b %Y"),
                      format(cover_to, "%d %b %Y"),
                      format(nrow(p), big.mark = ","), uws)),
          row("Most recent case reported",
              if (is.na(last_case)) "none in the series"
              else if (u == "week")
                sprintf("week beginning %s", format(last_case, "%d %B %Y"))
              else format(last_case, "%d %B %Y")),
          row("Analysis unit",
              if (u == "week") "Epidemiological week (Mon-Sun)" else "Day"),
          row("Case definition",
              if (length(cc)) paste(cc, collapse = " + ")
              else "one row = one case (line list)"),
          row("Dated by", tags$code(input$date_col %||% "-")),
          row("Geography",
              if (!nzchar(input$group_col %||% "")) "not specified"
              else if (length(input$group_vals))
                paste(input$group_vals, collapse = ", ")
              else sprintf("all areas in '%s' combined", input$group_col)),
          if (length(input$filter_val))
            row("Other filter",
                sprintf("%s = %s", input$filter_col,
                        paste(input$filter_val, collapse = ", "))),
          row("Total cases",
              if (!length(nz)) "-" else format(sum(nz), big.mark = ",")),
          row(sprintf("Cases per %s", uw),
              if (!length(nz)) "-" else sprintf(
                "mean %.1f, median %s, range %s to %s",
                mean(nz), format(stats::median(nz)),
                format(min(nz)), format(max(nz)))),
          row("Peak",
              if (is.na(peak_i)) "-" else sprintf(
                "%s cases, %s beginning %s",
                format(vals[peak_i], big.mark = ","), uw,
                format(p$date[peak_i], "%d %B %Y"))),
          row(sprintf("%s with no cases", tools::toTitleCase(uws)),
              if (!length(nz)) "-" else sprintf(
                "%s of %s (%.0f%%)", sum(nz == 0), length(nz),
                100 * mean(nz == 0))),
          row("Reporting completeness",
              sprintf("%s of %s %s had a row in the file (%.0f%%)",
                      format(sum(!p$imputed), big.mark = ","),
                      format(nrow(p), big.mark = ","), uws,
                      100 * mean(!p$imputed))),
          if (any(!p$complete))
            row("Part periods",
                sprintf("%d %s at the edges of the series are incomplete and under-count",
                        sum(!p$complete), uws)),
          if (!is.null(q) && (q$unusable_date > 0 || q$out_of_range > 0))
            row("Rows excluded",
                sprintf("%d - see the Data quality tab",
                        q$unusable_date + q$out_of_range)),
          row("Detectors",
              sprintf("%s, '%s' rule, %s consecutive %s required",
                      paste(input$methods, collapse = ", "),
                      P("rule", "any"), P("n_consec", 1),
                      if (P("n_consec", 1) == 1) uw else uws)),
          row("Rolling baseline",
              sprintf("%s %s, %s-%s guardband",
                      P("baseline", 7), uws, P("guardband", 2), uw)),
          if ("Farrington" %in% input$methods)
            row("Seasonal baseline",
                sprintf("%s years of history, +/- %s %s around the anniversary, alpha %s",
                        P("far_years", 3), P("far_window", 3), uws,
                        P("far_alpha", 0.05))),
          if (!is.null(sh) && nrow(sh) != nrow(p))
            row("Displayed period",
                sprintf("%s to %s (%s of %s %s) - the boxes and charts describe this subset",
                        format(min(sh$date), "%d %b %Y"),
                        format(max(sh$date), "%d %b %Y"),
                        format(nrow(sh), big.mark = ","),
                        format(nrow(p), big.mark = ","), uws))
        )
      )),

      tags$p(tags$small(
        "The final ", uw, " is almost always incomplete because of reporting ",
        "delay. Quote the reporting period and the generation date together on ",
        "anything produced from this."
      ))
    )
  })

  output$quality <- renderUI({
    df <- tryCatch(raw_data(), error = function(e) NULL)
    if (is.null(df)) return(helpText("Load a file to see the data quality summary."))
    q <- tryCatch(aggregated()$quality, error = function(e) NULL)
    p <- tryCatch(prepared(), error = function(e) NULL)

    pii <- names(df)[sapply(names(df), function(n)
      any(sapply(PII_HINTS, function(h) grepl(h, n, ignore.case = TRUE))))]

    scroll_panel(
      if (length(pii))
        div(class = "alert alert-warning",
            tags$strong("Direct identifiers present. "),
            "This file contains ", tags$code(paste(pii, collapse = ", ")),
            ". Aggregation drops them and no identifier reaches the charts or ",
            "the CSV download, but the file itself should be handled under ",
            "your data-sharing agreement and not circulated with the outputs."),

      tags$h5("Records"),
      tags$ul(
        tags$li(sprintf("%s rows in the selected worksheet, %s after filtering.",
                        format(nrow(df), big.mark = ","),
                        format(nrow(tryCatch(filtered_raw(), error = function(e) df)),
                               big.mark = ","))),
        if (!is.null(q)) tags$li(sprintf("%s cases counted%s.",
                                         format(q$cases_counted, big.mark = ","),
                                         if (length(q$count_cols))
                                           paste0(" (", paste(q$count_cols, collapse = " + "), ")")
                                         else " (one row = one case)")),
        if (!is.null(q)) tags$li(sprintf("%s calendar days carried at least one case, from %s to %s.",
                                         format(q$days_with_cases, big.mark = ","),
                                         format(q$first_case, "%d %b %Y"),
                                         format(q$last_case, "%d %b %Y"))),
        if (!is.null(p)) tags$li(sprintf("%s %s in the analysis series (%s with no row in the file).",
                                         format(nrow(p), big.mark = ","),
                                         unit_words(),
                                         format(sum(p$imputed), big.mark = ",")))
      ),

      if (!is.null(q) && !is.null(q$future_periods) && q$future_periods > 0)
        tagList(
          tags$h5("Periods not yet reached"),
          tags$p(sprintf(
            "%s row(s) were dated after today and excluded.",
            format(q$future_periods, big.mark = ","))),
          tags$p(tags$small(
            "Exports that cover a whole calendar year include every period of ",
            "that year, and the ones still to come arrive as zeros. Left in, ",
            "they drag the baseline down and make the data look more current ",
            "than they are. This is an export artefact, not a reporting ",
            "problem."))
        ),

      if (!is.null(q) && (q$unusable_date > 0 || q$out_of_range > 0)) tagList(
        tags$h5("Excluded"),
        tags$ul(
          if (q$unusable_date > 0)
            tags$li(sprintf("%d row(s) had a date that could not be read%s.",
                            q$unusable_date,
                            if (length(q$bad_examples))
                              paste0(" - for example ",
                                     paste(sprintf("'%s'", q$bad_examples),
                                           collapse = ", "))
                            else "")),
          if (q$out_of_range > 0)
            tags$li(sprintf("%d row(s) had an implausible date - before 1990, or far outside the rest of the file (see 'Ignore dates far outside the rest of the data' under Data).", q$out_of_range))
        ),
        tags$p(tags$small(
          "These are excluded from the counts above. Correct them at source ",
          "rather than here - they are a reporting quality finding in their ",
          "own right, and they are not evidence about disease trend."
        ))
      )
    )
  })

  # --- run the detectors ----------------------------------------------------
  # Every parameter falls back to its default. A control the user has not
  # touched - or one behind a panel they have not opened - must never leave the
  # app blank.
  P <- function(name, default) {
    v <- input[[name]]
    if (is.null(v) || (length(v) == 1 && is.na(v))) default else v
  }

  results <- reactive({
    d <- prepared()
    validate(need(length(input$methods) > 0, "Select at least one detector."))
    tryCatch(
      cusum_fun(d,
                baseline  = P("baseline", 7),
                guardband = P("guardband", 2),
                c1_thresh = P("c1_thresh", 3),
                c3_thresh = P("c3_thresh", 2),
                k         = P("k", 0.5),
                h         = P("h", 3),
                min_sd    = P("min_sd", 0.5),
                reset     = P("reset", TRUE),
                methods   = input$methods,
                rule      = P("rule", "any"),
                n_consec  = P("n_consec", 1),
                unit         = unit(),
                far_years    = P("far_years", 3),
                far_window   = P("far_window", 3),
                far_alpha    = P("far_alpha", 0.05),
                far_reweight = P("far_reweight", TRUE),
                far_trend    = P("far_trend", TRUE)),
      error = function(e) validate(conditionMessage(e))
    )
  })

  # --- date-range control, built once data is loaded ------------------------
  output$date_range_ui <- renderUI({
    d <- tryCatch(prepared(), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    if (!identical(input$x_range %||% "all", "custom")) return(NULL)
    w <- tryCatch(display_window(), error = function(e) range(d$date))
    dateRangeInput("date_range", "Custom period",
                   start = w[1], end = w[2],
                   min = min(d$date), max = max(d$date))
  })

  # The window is derived from the preset, with the custom picker as an
  # override. Deriving it here rather than pushing values into the date input
  # keeps this working while the Display panel is still collapsed - a control
  # built by renderUI does not exist until its panel is opened.
  display_window <- reactive({
    d <- prepared()
    rng <- range(d$date)
    sel <- input$x_range %||% "all"

    if (identical(sel, "custom") && !is.null(input$date_range) &&
        length(input$date_range) == 2 && !any(is.na(input$date_range)))
      return(as.Date(input$date_range))

    if (identical(sel, "all")) return(rng)

    n <- suppressWarnings(as.numeric(sub(" .*", "", sel)))
    u <- sub(".* ", "", sel)
    if (is.na(n)) return(rng)
    start <- seq(rng[2], by = sprintf("-%d %s", n, u), length.out = 2)[2]
    c(max(start, rng[1]), rng[2])
  })

  shown <- reactive({
    r <- results()
    w <- display_window()
    out <- dplyr::filter(r, date >= w[1], date <= w[2])
    validate(need(nrow(out) > 0,
                  "No data in the selected period - widen it under Display."))
    out
  })

  # --- shared x-axis scale for both time-series charts ---------------------
  x_scale <- reactive({
    r <- shown()
    span <- as.numeric(diff(range(r$date)))          # days covered
    b <- input$x_breaks %||% "auto"
    if (identical(b, "auto")) {
      b <- if (span <= 45)   "week"
           else if (span <= 200)  "month"
           else if (span <= 1100) "quarter"
           else                   "year"
    }
    spec <- switch(b,
      day     = list(brk = "1 day",    lab = "%d %b",  step = 1),
      week    = list(brk = "1 week",   lab = "%d %b",  step = 7),
      month   = list(brk = "1 month",  lab = "%b %Y",  step = 30.4),
      quarter = list(brk = "3 months", lab = "%b %Y",  step = 91.3),
      year    = list(brk = "1 year",   lab = "%Y",     step = 365.25))

    # Asking for daily labels across a year would render several hundred of
    # them. Keep the unit the user asked for but widen the interval so the
    # axis stays readable.
    n <- span / spec$step
    if (n > 45) {
      mult <- ceiling(n / 40)
      base <- switch(b, day = "days", week = "weeks", month = "months",
                     quarter = "months", year = "years")
      per  <- if (b == "quarter") mult * 3 else mult
      spec$brk <- sprintf("%d %s", per, base)
      n <- n / mult
    }

    # rotate once the labels would start colliding
    spec$rotate <- n > 18
    spec
  })

  apply_x_scale <- function(p) {
    xs <- x_scale()
    p <- p + scale_x_date(date_breaks = xs$brk, date_labels = xs$lab)
    if (isTRUE(xs$rotate))
      p <- p + theme(axis.text.x = element_text(angle = 45, hjust = 1))
    p
  }

  episodes <- reactive(alert_episodes(shown()))

  # --- run every district separately ---------------------------------------
  scan <- reactive({
    gc <- input$group_col
    validate(need(!is.null(gc) && nzchar(gc),
                  "Select a district / area column to scan by."))
    df <- scan_base()
    dc <- input$date_col %||% profile()$date_col
    req(dc)
    withProgress(message = "Scanning districts", value = 0.5, {
      tryCatch(
        scan_groups(df, date_col = dc, group_col = gc,
                    count_cols = count_cols(),
                    fill_value = if (input$gap_fill == "zero") 0 else NA,
                    unit = unit(), grain = profile()$grain,
                    window = date_win(),
                    far_years = P("far_years", 3), far_window = P("far_window", 3),
                    far_alpha = P("far_alpha", 0.05),
                    far_reweight = P("far_reweight", TRUE),
                    far_trend = P("far_trend", TRUE),
                    baseline  = P("baseline", 7),
                    guardband = P("guardband", 2),
                    c1_thresh = P("c1_thresh", 3),
                    c3_thresh = P("c3_thresh", 2),
                    k = P("k", 0.5), h = P("h", 3), min_sd = P("min_sd", 0.5),
                    reset = P("reset", TRUE), methods = input$methods,
                    rule = P("rule", "any"), n_consec = P("n_consec", 1)),
        error = function(e) validate(conditionMessage(e))
      )
    })
  })

  output$scan_table <- DT::renderDataTable({
    s <- scan()
    W <- tools::toTitleCase(unit_words())     # "Days" or "Weeks"
    disp <- s %>%
      transmute(
        District       = group,
        `Alerting now` = ifelse(is.na(alert_now), "-",
                                ifelse(alert_now == 1, "YES", "no")),
        Cases          = cases,
        in_series      = days,
        flagged        = days_flagged,
        Episodes       = episodes,
        `Last alert`   = last_alert,
        Note           = ifelse(is.na(note), "", note)
      )
    names(disp)[names(disp) == "in_series"] <- sprintf("%s in series", W)
    names(disp)[names(disp) == "flagged"]   <- sprintf("%s flagged", W)

    DT::datatable(disp, rownames = FALSE, fillContainer = TRUE,
                  options = list(pageLength = 30, order = list())) %>%
      DT::formatStyle("Alerting now",
                      backgroundColor = DT::styleEqual("YES", "#f5b7b1"),
                      fontWeight = DT::styleEqual("YES", "bold"))
  })

  # --- summary boxes --------------------------------------------------------
  output$vb_days     <- renderText(format(nrow(shown()), big.mark = ","))
  output$vb_cases    <- renderText(format(sum(shown()$daily_cases, na.rm = TRUE),
                                          big.mark = ","))
  output$vb_flagged  <- renderText(sum(shown()$alert == 1, na.rm = TRUE))
  output$vb_episodes <- renderText(nrow(episodes()))
  output$vb_last     <- renderText({
    e <- episodes()
    if (nrow(e) == 0) "none" else format(max(e$end), "%d %b %Y")
  })

  # compact indicator that follows the user across pages
  output$nav_status <- renderUI({
    r <- tryCatch(shown(), error = function(e) NULL)
    if (is.null(r) || nrow(r) == 0)
      return(span(class = "navbar-text small text-muted", "no data loaded"))
    last <- tail(r, 1)
    if (isTRUE(last$alert == 1)) {
      span(class = "navbar-text small",
           span(class = "badge bg-danger", "ALERT"),
           sprintf(" %s", format(last$date, "%d %b %Y")))
    } else {
      span(class = "navbar-text small",
           span(class = "badge bg-success", "no alert"),
           sprintf(" %s", format(last$date, "%d %b %Y")))
    }
  })

  # Show a chart on screen AND offer it as a PNG: the plot is built once as a
  # reactive, drawn by renderPlot and saved by ggsave at print resolution.
  # `height` may be a number of inches or a function returning inches, for
  # charts whose height depends on the data (one bar per place).
  plot_png <- function(id, plot_fn, width = 9, height = 5.5) {
    dynamic <- is.function(height)
    hin <- function() if (dynamic) tryCatch(height(), error = function(e) 4) else height
    output[[id]] <- if (dynamic)
      renderPlot(plot_fn(), res = 96, height = function() round(96 * hin()))
    else renderPlot(plot_fn(), res = 96)
    output[[paste0("dl_", id)]] <- downloadHandler(
      filename = function() paste0(id, "_", Sys.Date(), ".png"),
      content = function(file)
        ggplot2::ggsave(file, plot = plot_fn(), width = width, height = hin(),
                        dpi = 300, bg = "white")
    )
  }

  plot_png("season_plot", reactive({
    d <- prepared()
    validate(need(nrow(d) > 0, "No data loaded."))
    prof <- seasonal_profile(d)
    validate(need(nrow(prof) > 0, "Nothing to plot."))
    prof$year <- factor(prof$year)
    mean_prof <- prof %>% group_by(woy) %>%
      summarise(cases = mean(cases), .groups = "drop")

    ggplot(prof, aes(woy, cases)) +
      geom_line(aes(colour = year, group = year), linewidth = 0.7, na.rm = TRUE) +
      geom_line(data = mean_prof, aes(woy, cases), colour = "grey25",
                linewidth = 1.2, linetype = "22", inherit.aes = FALSE,
                na.rm = TRUE) +
      scale_x_continuous(breaks = seq(0, 52, 4)) +
      labs(x = "Week of year", y = "Cases", colour = "Year",
           title = "Seasonal profile by calendar year",
           caption = "Dashed grey = average across years. Weeks with no data are simply absent from a year's line.") +
      cusum_theme()
  }), width = 9, height = 5.5)

  output$season_note <- renderUI({
    d <- tryCatch(prepared(), error = function(e) NULL)
    if (is.null(d)) return(NULL)
    yrs <- years_of_history(d$date)
    tagList(
      tags$p(tags$small(sprintf(
        "%.1f years of history. The seasonal baseline needs a full year before it can assess anything at all, and is thin until two or three seasons have accumulated.",
        yrs))),
      tags$p(tags$small(
        "If the lines do not line up - no repeating shape across years - then ",
        "the disease has no usable season in this dataset, and C2 with the ",
        "CUSUM is the better choice. A seasonal baseline built on a season ",
        "that is not there just adds noise."))
    )
  })

  output$stat_help <- renderUI({
    tagList(
      tags$p(
        "Each panel is one detector. The red dashed line is its threshold - ",
        "the detector fires on any day its line rises above it. Panels have ",
        "independent y-axes, so heights are not comparable between them; ",
        "what matters within a panel is the distance from the threshold."),
      tags$ul(
        tags$li(tags$b("C1 and C2"), " are in standard deviations above the ",
                "baseline mean, so a value of 4 means today sits four SD above ",
                "what the preceding week would predict."),
        tags$li(tags$b("C3"), " is a three-day accumulation and stays elevated ",
                "for two days after a spike - a raised C3 is not necessarily ",
                "evidence of a rise today."),
        tags$li(tags$b("CUSUM"), " climbs while days run above the reference ",
                "value k and falls back toward zero when they do not. A slow, ",
                "steady climb is the signature it exists to catch, and is worth ",
                "more attention than a single tall spike.")
      ),
      tags$p(
        "Gaps in a line are the warm-up period, where there is not yet enough ",
        "history for a baseline. No detector is being applied there, which is ",
        "different from a detector being applied and finding nothing."),
      tags$p(tags$small(
        "Which detectors appear here follows the selection in the sidebar. ",
        "The Overview page converts all of this back to case counts, which is ",
        "the version to quote in a bulletin."))
    )
  })

  output$status_banner <- renderUI({
    r <- tryCatch(shown(), error = function(e) NULL)
    if (is.null(r) || nrow(r) == 0) return(NULL)
    last <- tail(r, 1)
    if (isTRUE(last$alert == 1)) {
      div(class = "alert alert-danger",
          tags$strong("Alert on the most recent day: "),
          sprintf("%s - %s cases observed against an expected %.1f.",
                  format(last$date, "%d %b %Y"), last$daily_cases,
                  ifelse(is.na(last$expected), NA, last$expected)),
          tags$br(),
          tags$small("Decision support only - confirm against line list, ",
                     "laboratory results and field reports before acting."))
    } else {
      div(class = "alert alert-success",
          sprintf("No alert on the most recent day (%s).",
                  format(last$date, "%d %b %Y")))
    }
  })

  # --- epidemic curve -------------------------------------------------------
  epicurve <- reactive({
    r <- shown()
    validate(need(nrow(r) > 0, "No data in the selected period."))
    flagged <- dplyr::filter(r, alert == 1)
    barw <- if (identical(unit(), "week")) 6.2 else 1
    seasonal_on <- "Farrington" %in% input$methods &&
                   any(is.finite(r$far_threshold))
    n_keys <- 2 + (nrow(flagged) > 0) + 2 * seasonal_on

    p <- ggplot(r, aes(x = date)) +
      geom_col(aes(y = daily_cases), fill = "grey65", width = barw) +
      geom_line(aes(y = threshold, colour = "Alert threshold"),
                linewidth = 0.6, linetype = "22", na.rm = TRUE) +
      geom_line(aes(y = expected, colour = "Expected (baseline mean)"),
                linewidth = 0.5, na.rm = TRUE)

    # when the seasonal detector is on, its threshold is the one that answers
    # "high for this time of year" - show it alongside the rolling one
    if (seasonal_on) {
      p <- p +
        geom_line(aes(y = far_threshold, colour = "Seasonal threshold"),
                  linewidth = 0.7, linetype = "42", na.rm = TRUE) +
        geom_line(aes(y = far_expected, colour = "Expected (seasonal)"),
                  linewidth = 0.5, na.rm = TRUE)
    }

    # a part-week at either end under-counts; mark it rather than let it read
    # as a genuine dip
    if (any(!r$complete)) {
      p <- p + geom_point(data = dplyr::filter(r, !complete),
                          aes(y = daily_cases), shape = 4, size = 2,
                          colour = "grey35", na.rm = TRUE)
    }

    if (nrow(flagged) > 0) {
      p <- p + geom_point(data = flagged, aes(y = daily_cases,
                                              colour = "Alert day"),
                          size = 2.2)
    }

    if (isTRUE(input$lag_days > 0)) {
      cutoff <- max(r$date) - input$lag_days
      p <- p + annotate("rect", xmin = cutoff, xmax = max(r$date),
                        ymin = -Inf, ymax = Inf, alpha = 0.12, fill = "grey20")
    }

    if (isTRUE(input$log_y))
      p <- p + scale_y_continuous(trans = "log1p")

    p <- p +
      scale_colour_manual(
        name = NULL,
        values = c("Alert day" = "#c0392b",
                   "Alert threshold" = "#e67e22",
                   "Expected (baseline mean)" = "#2c7fb8",
                   "Seasonal threshold" = "#6a51a3",
                   "Expected (seasonal)" = "#9e9ac8")
      ) +
      labs(
        x = NULL,
        y = sprintf("Reported cases per %s", unit_word()),
        title = paste0(
          sprintf("Reported cases per %s against the expected baseline",
                  unit_word()),
          if (length(input$group_vals))
            paste0(" - ", paste(input$group_vals, collapse = ", "))
          else if (nzchar(input$group_col %||% "")) " - all districts"
          else ""),
        subtitle = sprintf(
          "Counting %s, dated by '%s'\nDetectors: %s (%s rule); baseline %s %s, %s-%s guardband; %s consecutive %s required",
          if (length(count_cols())) paste(count_cols(), collapse = " + ")
          else "one case per row",
          input$date_col %||% "",
          paste(input$methods, collapse = ", "), P("rule", "any"),
          P("baseline", 7), unit_words(), P("guardband", 2), unit_word(),
          P("n_consec", 1),
          if (P("n_consec", 1) == 1) unit_word() else unit_words()),
        caption = sprintf(
          "Shaded band = most recent %d day(s), still subject to reporting delay.%s Data as of %s.",
          P("lag_days", 0),
          if (any(!r$complete)) " Crosses mark part-periods that under-count." else "",
          format(max(r$date), "%d %b %Y"))
      ) +
      cusum_theme() +
      # with the seasonal lines on there are five keys; let them wrap rather
      # than squeeze into one row
      guides(colour = guide_legend(nrow = if (n_keys > 3) 2 else 1,
                                   byrow = TRUE))

    apply_x_scale(p)
  })

  output$epicurve <- renderPlot(epicurve(), res = 96)

  # --- detection statistics -------------------------------------------------
  plot_png("statplot", reactive({
    r <- shown()
    validate(need(nrow(r) > 0, "No data in the selected period."))

    lookup <- tibble(
      method = c("C1", "C2", "C3", "CUSUM", "Farrington"),
      col    = c("c1_value", "c2_value", "c3_value", "cusum_value", "far_value"),
      # the Farrington statistic is an exceedance ratio, so its threshold is
      # always 1 by construction
      thresh = c(P("c1_thresh", 3), P("c1_thresh", 3), P("c3_thresh", 2),
                 P("h", 3), 1)
    ) %>% dplyr::filter(method %in% input$methods)

    long <- lapply(seq_len(nrow(lookup)), function(i) {
      tibble(date = r$date, method = lookup$method[i], value = r[[lookup$col[i]]])
    }) %>% bind_rows() %>%
      mutate(method = factor(method, levels = lookup$method))

    sp <- ggplot(long, aes(date, value)) +
      geom_hline(data = lookup %>% mutate(method = factor(method, levels = lookup$method)),
                 aes(yintercept = thresh), colour = "#c0392b",
                 linetype = "22", linewidth = 0.5) +
      geom_line(colour = "#2c3e50", linewidth = 0.45, na.rm = TRUE) +
      facet_wrap(~ method, ncol = 1, scales = "free_y") +
      labs(x = NULL, y = "Statistic value",
           title = "Detection statistics against their thresholds (red)",
           caption = "Gaps show the warm-up period, where no baseline is available yet.") +
      cusum_theme()

    apply_x_scale(sp)
  }), width = 11, height = 8)

  # --- tables ---------------------------------------------------------------
  output$episode_table <- DT::renderDataTable({
    e <- episodes()
    validate(need(nrow(e) > 0, "No alert episodes in the selected period."))
    DT::datatable(e, rownames = FALSE, fillContainer = TRUE,
                  options = list(pageLength = 15)) %>%
      DT::formatDate("start", "toLocaleDateString") %>%
      DT::formatDate("end", "toLocaleDateString") %>%
      DT::formatDate("peak_date", "toLocaleDateString")
  })

  output$cusum_table <- DT::renderDataTable({
    r <- shown()
    if (isTRUE(input$flagged_only)) r <- dplyr::filter(r, alert == 1)
    validate(need(nrow(r) > 0, "Nothing to show."))
    num <- names(r)[sapply(r, is.numeric)]
    DT::datatable(r, rownames = FALSE, filter = "top", fillContainer = TRUE,
                  options = list(pageLength = 25, scrollX = TRUE)) %>%
      DT::formatRound(intersect(num, c("c1_value", "c2_value", "c3_value",
                                       "cusum_value", "expected", "threshold")), 2)
  })

  output$notes <- renderUI({
    scroll_panel(
      tags$h5("What each detector does"),
      tags$ul(
        tags$li(tags$b("C1"), " - compares today with the mean and SD of the ",
                "previous 7 days. Fast, but the days at the start of an ",
                "outbreak inflate their own baseline, so it under-detects a ",
                "gradual rise."),
        tags$li(tags$b("C2"), " - same, but skips a 2-day guardband before ",
                "today, which removes most of that self-contamination. This is ",
                "the usual default."),
        tags$li(tags$b("C3"), " - adds up the positive part of C2 over three ",
                "days, so a run of moderate excesses triggers even when no ",
                "single day is extreme. Most sensitive, and it stays elevated ",
                "for two days after a spike."),
        tags$li(tags$b("CUSUM"), " - accumulates standardised excess above a ",
                "reference value k and signals when the accumulation passes h. ",
                "Best at picking up small sustained shifts.")
      ),
      tags$h5("Reading the numbers"),
      tags$p("C1 and C2 are in standard deviations above the baseline mean. ",
             "The 'threshold' column on the epidemic curve converts that back ",
             "to case counts, which is what to quote in a bulletin: ",
             "'14 cases reported against an expected 4, above the alert ",
             "threshold of 11'."),
      tags$h5("Cautions"),
      tags$ul(
        tags$li("A statistical signal is a prompt to investigate, not an ",
                "outbreak. Verify against the line list and laboratory data."),
        tags$li("Low-count series produce unstable baselines; the minimum SD ",
                "setting controls how aggressively this is smoothed."),
        tags$li("C1, C2, C3 and the CUSUM assume no strong seasonality or day-of-week ",
                "effect in the baseline window. On a seasonal disease they ",
                "alarm right through the season onset and then fall quiet at ",
                "the peak. Select Farrington instead, and analyse by week."),
        tags$li("Farrington in turn assumes past seasons in your data are a ",
                "fair guide to a normal one. Keep the downweighting on if a ",
                "past year was itself an epidemic; restrict the years of ",
                "history if the population or the surveillance system changed."),
        tags$li("The most recent days are usually incomplete. Set the ",
                "reporting-delay window so that partial days are visibly ",
                "shaded rather than read at face value.")
      )
    )
  })


  # ===========================================================================
  # Line list analysis
  # Calculations are in CUSUM_help_fun.R (sections 9-11); this block chooses the
  # columns, calls them and draws the results.
  # ===========================================================================

  # Fill the column pickers from the file. These inputs are static (defined in
  # the sidebar) rather than built by renderUI: the panel is collapsed until
  # the user opens it, and a renderUI inside a collapsed panel is never run.
  observeEvent(raw_data(), {
    df <- raw_data(); cols <- names(df)
    g  <- detect_linelist_columns(df)
    ch <- c("(none)" = "", cols)
    for (k in c("sex", "age", "age_group", "district", "facility", "ta",
                "status", "outcome"))
      updateSelectInput(session, paste0("ll_", k), choices = ch,
                        selected = g[[k]])
    p  <- tryCatch(profile(), error = function(e) NULL)
    dc <- if (!is.null(p) && length(p$date_cols)) p$date_cols else cols
    # the default time variable is the date the patient was seen at the
    # health facility; date of onset stays one click away
    dc <- union(dc, if (nzchar(g$date_seen)) g$date_seen)
    updateSelectInput(session, "ll_time", choices = dc,
                      selected = if (nzchar(g$date_seen)) g$date_seen
                                 else (p$date_col %||% dc[1]))
    # days since the last case: date seen at the facility unless onset is chosen
    updateSelectInput(session, "ll_last_date", choices = dc,
                      selected = if (nzchar(g$date_seen)) g$date_seen
                                 else (p$date_col %||% dc[1]))
  })

  # last day of the data, offered as the end of the latest comparison window
  observeEvent(list(raw_data(), input$ll_time), {
    df <- raw_data(); tc <- input$ll_time
    req(tc, tc %in% names(df))
    d <- parse_date_vector(df[[tc]])
    d <- d[!is.na(d) & d <= Sys.Date()]
    w <- plausible_window(d, P("date_slack", 90))
    if (!is.null(w)) d <- d[d >= w[1] & d <= w[2]]
    req(length(d) > 0)
    updateDateInput(session, "ll_chg_end", value = max(d), min = min(d), max = max(d))
  })

  # which classification values count as confirmed (the rest are suspect)
  observeEvent(list(raw_data(), input$ll_status), {
    df <- raw_data(); col <- input$ll_status
    req(col, col %in% names(df))
    v <- setdiff(unique(tidy_labels(df[[col]])), LL_MISSING)
    updateSelectizeInput(session, "ll_chg_conf", choices = v,
                         selected = grep("confirm", v, ignore.case = TRUE, value = TRUE))
  })

  # Every "pick a variable" control offers the mapped variables AND every other
  # column of the line list (identifiers and empty columns excepted). The
  # current choice is kept when the list is rebuilt.
  observeEvent(list(raw_data(), input$ll_sex, input$ll_age, input$ll_age_group,
                    input$ll_district, input$ll_facility, input$ll_ta,
                    input$ll_status, input$ll_outcome), {
    df <- raw_data()
    mapped <- c(input$ll_sex, input$ll_age, input$ll_age_group, input$ll_district,
                input$ll_facility, input$ll_ta, input$ll_status, input$ll_outcome)
    mapped <- mapped[!is.na(mapped) & nzchar(mapped)]
    any_ch   <- ll_variable_choices(df, mapped, "any")
    none_ch  <- ll_variable_choices(df, mapped, "any", none = TRUE)
    place_ch <- ll_variable_choices(df, mapped, "place")
    keep <- function(id) isolate(input[[id]])
    updateSelectInput(session, "ll_time_strat", choices = none_ch, selected = keep("ll_time_strat"))
    updateSelectInput(session, "ll_heat_place", choices = any_ch,  selected = keep("ll_heat_place"))
    updateSelectInput(session, "ll_xt_row",     choices = any_ch,  selected = keep("ll_xt_row"))
    updateSelectInput(session, "ll_xt_col",     choices = any_ch,  selected = keep("ll_xt_col"))
    updateSelectInput(session, "ll_place_level", choices = place_ch, selected = keep("ll_place_level"))
    updateSelectInput(session, "ll_chg_place",   choices = place_ch, selected = keep("ll_chg_place"))
    updateSelectInput(session, "ll_last_place",  choices = place_ch, selected = keep("ll_last_place"))
  })

  # open the settings panel when the user arrives on the page
  observeEvent(input$main_nav, {
    if (identical(input$main_nav, "Line list analysis"))
      bslib::accordion_panel_open("sb_acc", "Line list analysis")
  })

  ll_df <- reactive({
    validate(need(identical(input$input_type, "linelist"),
                  paste0("This page needs a line list - one row per case. ",
                         "Set 'What is in the file?' to 'Line list' under Data.")))
    filtered_raw()
  })

  ll <- reactive({
    df <- ll_df()
    br <- tryCatch(
      age_breaks_from_scheme(input$ll_age_scheme %||% "5yr",
                             input$ll_age_top %||% 60,
                             input$ll_age_custom %||% ""),
      error = function(e) validate(conditionMessage(e)))
    tryCatch(
      prepare_linelist(df,
                       sex_col = input$ll_sex, age_col = input$ll_age,
                       age_group_col = input$ll_age_group,
                       district_col = input$ll_district,
                       facility_col = input$ll_facility, ta_col = input$ll_ta,
                       status_col = input$ll_status,
                       outcome_col = input$ll_outcome,
                       date_col = input$ll_time,
                       age_source = input$ll_age_src %||% "derived",
                       age_breaks = br,
                       date_slack = P("date_slack", 90)),
      error = function(e) validate(conditionMessage(e)))
  })

  ll_unit <- reactive(input$ll_unit %||% "week")
  ll_unit_word <- reactive(switch(ll_unit(), day = "day", week = "epi-week",
                                  month = "month"))
  ll_top_n <- reactive(max(3, P("ll_top_n", 15)))
  ll_inc_missing <- reactive(isTRUE(P("ll_show_missing", TRUE)))

  # one variable from the prepared table, with a plain message when the column
  # has not been chosen
  ll_col <- function(name) {
    # any other column of the line list, tidied on demand ("col:VILLAGE")
    if (startsWith(name, "col:")) {
      cn <- sub("^col:", "", name); df <- ll_df()
      validate(need(cn %in% names(df), "That column is not in the file."))
      return(tidy_labels(df[[cn]]))
    }
    d <- ll()$data
    lab <- ll_label(name)
    validate(need(name %in% names(d), sprintf(
      "Choose the %s column under 'Line list analysis' in the sidebar.",
      ll_lower(lab))))
    d[[name]]
  }
  # fixed level order for the variables that have a natural one
  ll_lv <- function(name) switch(name, sex = c("Male", "Female"),
                                 age_group = ll()$age_levels, NULL)

  # frequency table, joined to deaths and CFR when an outcome is available
  ll_group_table <- function(name, top_n = Inf) {
    d <- ll()$data; x <- ll_col(name)
    ft <- freq_table(x, levels = ll_lv(name), top_n = top_n,
                     include_missing = ll_inc_missing())
    if ("outcome" %in% names(d)) {
      ct <- cfr_table(x, d$outcome, levels = ll_lv(name), top_n = top_n,
                      include_missing = ll_inc_missing())
      ft <- dplyr::left_join(
        ft, ct[, c("level", "deaths", "outcome_known", "cfr")],
        by = "level")
    }
    ft
  }
  ll_group_display <- function(ft, label) {
    out <- data.frame(ft$level, ft$n, ft$pct, check.names = FALSE)
    names(out) <- c(label, "Cases", "% of cases")
    if ("deaths" %in% names(ft)) {
      out$Deaths <- ft$deaths
      out$`CFR (%)` <- ft$cfr
    }
    out
  }
  ll_group_dt <- function(name, top_n = Inf) {
    ft <- ll_group_table(name, top_n)
    out <- ll_group_display(ft, ll_label(name))
    ll_dt(out, round_cols = intersect(c("% of cases", "CFR (%)"), names(out)))
  }

  # --- banner: what is being analysed ---------------------------------------
  output$ll_banner <- renderUI({
    d <- tryCatch(ll()$data, error = function(e) NULL)
    if (is.null(d)) return(NULL)
    geo <- if (length(input$group_vals))
      sprintf(" in %s", paste(input$group_vals, collapse = ", "))
    else ""
    oth <- if (length(input$filter_val))
      sprintf(" (%s = %s)", input$filter_col, paste(input$filter_val, collapse = ", "))
    else ""
    div(class = "alert alert-info py-2", tags$small(
      sprintf("Describing %s case%s%s%s, dated by '%s'. ",
              format(nrow(d), big.mark = ","), if (nrow(d) == 1) "" else "s",
              geo, oth, input$ll_time %||% "-"),
      "Selections in the sidebar (district, other filter) apply here too."))
  })

  # --- summary ---------------------------------------------------------------
  ll_kf <- reactive(ll_key_figures(ll()$data, ll_unit()))

  output$ll_vb_cases <- renderText(format(ll_kf()$cases, big.mark = ","))
  output$ll_vb_deaths <- renderText({
    k <- ll_kf()
    if (is.null(k$deaths)) return("no outcome column")
    sprintf("%s (CFR %s)", format(k$deaths, big.mark = ","),
            if (is.na(k$cfr)) "-" else sprintf("%.1f%%", k$cfr))
  })
  output$ll_vb_age <- renderText({
    k <- ll_kf()
    if (is.null(k$age_median)) return("no age column")
    sprintf("%.0f (IQR %.0f-%.0f)", k$age_median, k$age_q1, k$age_q3)
  })
  output$ll_vb_sex <- renderText({
    k <- ll_kf()
    if (is.null(k$mf_ratio)) return("no sex column")
    sprintf("%.2f : 1", k$mf_ratio)
  })
  output$ll_vb_peak <- renderText({
    k <- ll_kf()
    if (is.null(k$peak_period)) return("no dates")
    sprintf("%s (%s cases)", period_label(k$peak_period, ll_unit()),
            format(k$peak_n, big.mark = ","))
  })

  output$ll_reach <- renderUI({
    k <- ll_kf()
    bits <- c(
      if (!is.null(k$district_n)) sprintf("%d district%s", k$district_n, if (k$district_n == 1) "" else "s"),
      if (!is.null(k$facility_n)) sprintf("%d health facilit%s", k$facility_n, if (k$facility_n == 1) "y" else "ies"),
      if (!is.null(k$ta_n)) sprintf("%d TA%s", k$ta_n, if (k$ta_n == 1) "" else "s"))
    tp <- c(
      if (!is.null(k$under5)) sprintf("%.0f%% of cases were under 5 years", k$under5),
      if (!is.null(k$confirmed)) sprintf("%s were confirmed", format(k$confirmed, big.mark = ",")),
      if (!is.null(k$first)) sprintf("onset dates run from %s to %s",
                                     format(k$first, "%d %b %Y"), format(k$last, "%d %b %Y")))
    tags$p(
      if (length(bits)) paste0("Cases were reported from ", paste(bits, collapse = ", "), ". "),
      if (length(tp)) paste0(paste(tp, collapse = "; "), "."))
  })

  output$ll_notes_ui <- renderUI({
    nt <- ll()$notes
    if (!nrow(nt)) return(helpText("Nothing needed cleaning in the selected columns."))
    mk <- function(level, cls) {
      x <- nt$text[nt$level == level]
      if (!length(x)) return(NULL)
      div(class = paste("alert", cls, "py-2"),
          tags$ul(class = "mb-0", lapply(x, function(t) tags$li(tags$small(t)))))
    }
    tagList(mk("warn", "alert-warning"), mk("info", "alert-secondary"))
  })

  # --- person ----------------------------------------------------------------
  # Is there an outcome column? The deaths charts appear only if so.
  output$ll_has_outcome <- reactive({
    d <- tryCatch(ll()$data, error = function(e) NULL)
    !is.null(d) && "outcome" %in% names(d)
  })
  outputOptions(output, "ll_has_outcome", suspendWhenHidden = FALSE)

  # TRUE for each case that died; stops with a plain message if it cannot
  ll_dead <- function() {
    d <- ll()$data
    validate(need("outcome" %in% names(d),
                  "Choose the outcome column under 'Line list analysis' in the sidebar."))
    dead <- d$outcome == "Dead"
    validate(need(any(dead), "No deaths are recorded among these cases."))
    dead
  }
  DEAD_COL <- "#b03a2e"

  # cases or deaths by a variable: bars with the count and, for deaths, the
  # case fatality ratio of the group
  count_bars <- function(name, what = c("cases", "deaths"), width = 0.8, size = 3.2,
                         xlab = NULL) {
    what <- match.arg(what)
    ft <- ll_group_table(name)
    lab <- ll_label(name)
    if (what == "cases") {
      ggplot(ft, aes(level, n)) +
        geom_col(fill = "#2c7fb8", width = width) +
        geom_text(aes(label = sprintf("%d (%.1f%%)", n, pct)), vjust = -0.4, size = size) +
        scale_y_continuous(breaks = int_breaks, expand = expansion(mult = c(0, 0.12))) +
        labs(x = xlab %||% lab, y = "Cases", title = sprintf("Cases by %s", ll_lower(lab)))
    } else {
      ll_dead()
      validate(need("deaths" %in% names(ft), "No outcome column."))
      ggplot(ft, aes(level, deaths)) +
        geom_col(fill = DEAD_COL, width = width) +
        geom_text(aes(label = ifelse(is.na(cfr), sprintf("%d", deaths),
                                     sprintf("%d (CFR %.1f%%)", deaths, cfr))),
                  vjust = -0.4, size = size) +
        scale_y_continuous(breaks = int_breaks, expand = expansion(mult = c(0, 0.14))) +
        labs(x = xlab %||% lab, y = "Deaths", title = sprintf("Deaths by %s", ll_lower(lab)),
             caption = "CFR = deaths among cases with a recorded outcome.")
    }
  }

  age_hist <- function(rows, title, ylab, fill) {
    d <- ll()$data; age <- ll_col("age")
    bw <- max(1, P("ll_binwidth", 5))
    by_sex <- isTRUE(input$ll_age_by_sex) && "sex" %in% names(d)
    df <- tibble(age = age, sex = if (by_sex) factor(as.character(d$sex)) else NA)[rows, ]
    df <- df[!is.na(df$age), ]
    validate(need(nrow(df) > 0, "No usable ages."))
    p <- ggplot(df, aes(age))
    if (by_sex) {
      p <- p + geom_histogram(aes(fill = sex), binwidth = bw, boundary = 0,
                              closed = "left", colour = "white", linewidth = 0.2) +
        scale_fill_manual(values = ll_palette(levels(df$sex)), name = NULL)
    } else {
      p <- p + geom_histogram(binwidth = bw, boundary = 0, closed = "left",
                              fill = fill, colour = "white", linewidth = 0.2)
    }
    p + scale_y_continuous(breaks = int_breaks) +
      labs(x = "Age (years)", y = ylab, title = title,
             caption = sprintf("%s with a usable age; bar width %d year%s.",
                               format(nrow(df), big.mark = ","), bw,
                               if (bw == 1) "" else "s")) +
      cusum_theme()
  }

  plot_png("ll_age_hist", reactive({
    age_hist(rep(TRUE, nrow(ll()$data)), "Age distribution of cases", "Cases", "#2c7fb8")
  }), width = 8, height = 5)
  plot_png("ll_age_hist_d", reactive({
    age_hist(ll_dead(), "Age distribution of deaths", "Deaths", DEAD_COL)
  }), width = 8, height = 5)

  output$ll_age_tab <- DT::renderDataTable({
    d <- ll()$data; age <- ll_col("age")
    by <- if ("sex" %in% names(d)) as.character(d$sex) else NULL
    tab <- describe_numeric(age, by = by)
    names(tab) <- c("Group", "n", "Missing", "Mean", "SD", "Median", "Q1", "Q3",
                    "Min", "Max")
    ll_dt(tab, round_cols = c("Mean", "SD"), page = 10)
  })

  agegrp_theme <- function(ft) {
    cusum_theme() +
      theme(axis.text.x = element_text(angle = if (nlevels(ft$level) > 10) 45 else 0,
                                       hjust = if (nlevels(ft$level) > 10) 1 else 0.5))
  }
  plot_png("ll_agegrp_plot", reactive({
    ft <- ll_group_table("age_group")
    count_bars("age_group", "cases", xlab = "Age group (years)") +
      labs(caption = if (identical(input$ll_age_src, "recorded"))
        "Bands as recorded in the file (repaired)." else "Bands cut from the recorded age.") +
      agegrp_theme(ft)
  }), width = 9, height = 5)
  plot_png("ll_agegrp_plot_d", reactive({
    ft <- ll_group_table("age_group")
    count_bars("age_group", "deaths", xlab = "Age group (years)") + agegrp_theme(ft)
  }), width = 9, height = 5)
  output$ll_agegrp_tab <- DT::renderDataTable(ll_group_dt("age_group"))

  plot_png("ll_sex_plot", reactive({
    ft <- ll_group_table("sex")
    ggplot(ft, aes(level, n, fill = level)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = sprintf("%d (%.1f%%)", n, pct)), vjust = -0.4, size = 3.4) +
      scale_fill_manual(values = ll_palette(levels(ft$level)), guide = "none") +
      scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
      labs(x = NULL, y = "Cases", title = "Cases by sex") +
      cusum_theme()
  }), width = 6, height = 4.5)
  plot_png("ll_sex_plot_d", reactive({
    count_bars("sex", "deaths", width = 0.6, size = 3.4, xlab = "") +
      labs(x = NULL) + cusum_theme()
  }), width = 6, height = 4.5)
  output$ll_sex_tab <- DT::renderDataTable(ll_group_dt("sex"))

  # pyramid of cases, or of deaths when `rows` selects the deaths
  pyramid_plot <- function(rows, title, ylab) {
    ag <- ll_col("age_group"); sx <- ll_col("sex")
    pyr <- age_sex_pyramid(ag[rows], sx[rows])
    validate(need(nrow(pyr) > 0 && sum(pyr$n) > 0,
                  "No cases with both age group and sex recorded."))
    mx <- max(pyr$n)
    ggplot(pyr, aes(age_group, n_signed, fill = sex)) +
      geom_col(width = 0.85) +
      geom_hline(yintercept = 0, colour = "grey30", linewidth = 0.3) +
      coord_flip() +
      scale_y_continuous(labels = function(v) abs(v), breaks = int_breaks,
                         limits = c(-mx, mx) * 1.05) +
      scale_fill_manual(values = c(Male = "#2c7fb8", Female = "#e67e22"), name = NULL) +
      labs(x = "Age group (years)", y = ylab, title = title) +
      cusum_theme()
  }
  plot_png("ll_pyramid", reactive({
    pyramid_plot(rep(TRUE, nrow(ll()$data)), "Age-sex pyramid of cases", "Cases")
  }), width = 8, height = 6.5)
  plot_png("ll_pyramid_d", reactive({
    pyramid_plot(ll_dead(), "Age-sex pyramid of deaths", "Deaths")
  }), width = 8, height = 6.5)

  output$ll_pyramid_note <- renderUI({
    pyr <- age_sex_pyramid(ll_col("age_group"), ll_col("sex"))
    dr <- attr(pyr, "dropped")
    tags$p(tags$small(sprintf(
      "%s case(s) with no age group or with a sex other than male or female are not drawn; they are counted in the table below.",
      format(dr, big.mark = ","))))
  })

  output$ll_pyramid_tab <- DT::renderDataTable({
    d <- ll()$data
    tab <- age_sex_table(ll_col("age_group"), ll_col("sex"),
                         outcome = if ("outcome" %in% names(d)) d$outcome else NULL,
                         levels = ll_lv("age_group"))
    nm <- c(age_group = "Age group", male = "Male", female = "Female",
            other = "Other / not recorded sex", total = "Total", pct = "% of cases",
            male_deaths = "Male deaths", female_deaths = "Female deaths",
            deaths = "Total deaths", cfr = "CFR (%)")
    if (!any(tab$other > 0)) tab$other <- NULL        # only when it is needed
    names(tab) <- nm[names(tab)]
    ll_dt(tab, round_cols = intersect(c("% of cases", "CFR (%)"), names(tab)), page = 20)
  })

  # --- place -----------------------------------------------------------------
  # Place charts. The first shows cases. The second shows deaths when an
  # outcome column is chosen - only places with at least one death, ranked by
  # deaths, each labelled with its case fatality ratio - and cases again when
  # there is no outcome. Each returns the bars and the text around them; the
  # chart's height follows the number of bars.
  place_cases <- function(top_n) {
    nm <- input$ll_place_level %||% "district"
    k <- length(setdiff(unique(ll_col(nm)), LL_MISSING))
    ft <- ll_group_table(nm, top_n = top_n)
    list(ft = data.frame(level = ft$level, value = ft$n,
                         label = sprintf("%d (%.1f%%)", ft$n, ft$pct)),
         fill = "#2c7fb8", xlab = "Cases",
         title = if (k <= top_n) sprintf("Cases by %s - all %d", ll_lower(ll_label(nm)), k)
                 else sprintf("Cases by %s - the %d busiest of %d", ll_lower(ll_label(nm)), top_n, k),
         caption = if (k > top_n) "The rest are grouped under 'All other'.")
  }
  place_deaths <- function(top_n) {
    nm <- input$ll_place_level %||% "district"
    d <- ll()$data; x <- ll_col(nm)
    ll_dead()
    ct <- cfr_table(x, d$outcome, include_missing = ll_inc_missing())
    with_d <- ct[ct$deaths > 0, , drop = FALSE]
    with_d <- with_d[order(-with_d$deaths, as.character(with_d$level)), , drop = FALSE]
    shown <- utils::head(with_d, top_n)
    lv <- as.character(shown$level)
    list(ft = data.frame(level = factor(lv, levels = lv), value = shown$deaths,
                         label = ifelse(is.na(shown$cfr), sprintf("%d", shown$deaths),
                                        sprintf("%d (CFR %.1f%%)", shown$deaths, shown$cfr))),
         fill = DEAD_COL, xlab = "Deaths",
         title = if (nrow(with_d) <= top_n)
                   sprintf("Deaths by %s - the %d with at least one death", ll_lower(ll_label(nm)), nrow(with_d))
                 else sprintf("Deaths by %s - the %d with most deaths of %d", ll_lower(ll_label(nm)), top_n, nrow(with_d)),
         caption = sprintf("%d of the %d places have no recorded death. CFR = deaths among cases with a recorded outcome.",
                           sum(ct$deaths == 0 & ct$level != LL_MISSING), sum(ct$level != LL_MISSING)))
  }
  ll_place1 <- reactive(place_cases(max(1, P("ll_place_n1", 10))))
  ll_place2 <- reactive({
    n2 <- max(1, P("ll_place_n2", 30))
    d <- ll()$data
    if ("outcome" %in% names(d)) place_deaths(n2) else place_cases(n2)
  })
  place_bar <- function(r) {
    ggplot(r$ft, aes(value, level)) +
      geom_col(fill = r$fill, width = 0.75) +
      geom_text(aes(label = label), hjust = -0.1, size = 3.2) +
      scale_y_discrete(limits = rev(levels(r$ft$level))) +
      scale_x_continuous(breaks = int_breaks, expand = expansion(mult = c(0, 0.3))) +
      labs(x = r$xlab, y = NULL, title = r$title, caption = r$caption) +
      cusum_theme()
  }
  bar_height <- function(r) max(3.2, 1.7 + 0.27 * nrow(r$ft))
  plot_png("ll_place_plot",  reactive(place_bar(ll_place1())), width = 9,
           height = function() bar_height(ll_place1()))
  plot_png("ll_place_plot2", reactive(place_bar(ll_place2())), width = 9,
           height = function() bar_height(ll_place2()))
  output$ll_place_tab <- DT::renderDataTable({
    nm <- input$ll_place_level %||% "district"
    ll_group_dt(nm)       # the table lists every place, not just the top N
  })

  # --- time ------------------------------------------------------------------
  ll_curve <- reactive({
    d <- ll()$data
    dt <- ll_col("date")
    validate(need(any(!is.na(dt)), "No usable dates in the chosen date column."))
    st <- input$ll_time_strat %||% "none"
    grp <- if (identical(st, "none")) NULL else ll_col(st)
    list(data = epi_curve_data(dt, ll_unit(), grp, top_n = min(ll_top_n(), 10),
                               levels = if (identical(st, "none")) NULL else ll_lv(st)),
         strat = st)
  })

  ll_events <- reactive(parse_events(input$ll_events %||% ""))
  output$ll_events_note <- renderUI({
    ev <- ll_events()
    if (length(ev$problems))
      return(div(class = "text-danger mb-2",
                 lapply(ev$problems, function(t) tags$div(tags$small(t)))))
    if (nrow(ev$events))
      tags$p(class = "mb-2", tags$small(sprintf("%d event%s marked on the curve.",
                                                nrow(ev$events),
                                                if (nrow(ev$events) == 1) "" else "s")))
  })

  plot_png("ll_time_plot", reactive({
    cv <- ll_curve(); e <- cv$data
    w <- period_width_days(ll_unit()) * 0.92
    p <- ggplot(e, aes(period, n, fill = group)) +
      geom_col(width = w, colour = "white", linewidth = 0.1)
    if (identical(cv$strat, "none")) {
      p <- p + scale_fill_manual(values = c(Cases = "#2c7fb8"), guide = "none")
    } else {
      p <- p + scale_fill_manual(values = ll_palette(levels(e$group)),
                                 name = ll_label(cv$strat))
    }
    p <- p + scale_y_continuous(breaks = int_breaks) +
      scale_x_date(breaks = scales::breaks_pretty(12), date_labels = "%d %b %y") +
      labs(x = sprintf("%s beginning", ll_unit_word()),
           y = sprintf("Cases per %s", ll_unit_word()),
           title = sprintf("Epidemic curve by %s", ll_unit_word()),
           subtitle = sprintf("Dated by '%s'", input$ll_time %||% "")) +
      cusum_theme() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
    # events typed in the box above, drawn with annotate()
    ev <- ll_events()$events
    if (nrow(ev)) {
      ymax <- max(tapply(e$n, e$period, sum))
      xr <- range(c(e$period, e$period + period_width_days(ll_unit())))
      p <- add_event_annotations(p, ev, ymax, xr)
    }
    p
  }), width = 10, height = 6)

  output$ll_time_note <- renderUI({
    d <- ll()$data; dt <- ll_col("date")
    tags$p(tags$small(sprintf(
      "%s of %s cases have a usable date and are drawn. Cases with a missing, unreadable or implausible date are left out of the curve only - they are still counted in the person and place tables.",
      format(sum(!is.na(dt)), big.mark = ","), format(length(dt), big.mark = ","))))
  })

  output$ll_time_tab <- DT::renderDataTable({
    e <- ll_curve()$data
    wide <- tidyr::pivot_wider(e, names_from = group, values_from = n,
                               values_fill = 0L)
    grp_cols <- setdiff(names(wide), "period")
    wide$Total <- rowSums(wide[, grp_cols, drop = FALSE])
    wide$Cumulative <- cumsum(wide$Total)
    wide <- cbind(Period = period_label(wide$period, ll_unit()),
                  wide[, setdiff(names(wide), "period"), drop = FALSE],
                  stringsAsFactors = FALSE)
    ll_dt(wide, page = 12)
  })

  # the grid has one row per place, so it gets its own "top N" and grows
  # taller as rows are added
  ll_heat_e <- reactive({
    nm <- input$ll_heat_place %||% "district"
    e <- epi_curve_data(ll_col("date"), ll_unit(), ll_col(nm),
                        top_n = max(1, P("ll_heat_n", 15)))
    validate(need(nrow(e) > 0, "No usable dates."))
    e
  })
  plot_png("ll_heat", reactive({
    nm <- input$ll_heat_place %||% "district"
    e <- ll_heat_e()
    w <- period_width_days(ll_unit())
    ggplot(e, aes(period, group, fill = n)) +
      geom_tile(width = w, height = 0.95, colour = "white", linewidth = 0.2) +
      scale_fill_gradient(low = "#f7f7f7", high = "#c0392b", name = "Cases",
                          trans = "sqrt") +
      scale_y_discrete(limits = rev(levels(e$group))) +
      scale_x_date(breaks = scales::breaks_pretty(12), date_labels = "%d %b %y") +
      labs(x = sprintf("%s beginning", ll_unit_word()), y = NULL,
           title = sprintf("Cases by %s and %s", ll_lower(ll_label(nm)), ll_unit_word()),
           caption = "Colour is on a square-root scale so small counts stay visible beside large ones.") +
      cusum_theme() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1),
            legend.key.width = grid::unit(40, "pt"))
  }), width = 10, height = function() max(4, 2.2 + 0.27 * nlevels(ll_heat_e()$group)))


  # --- days since the last reported case ---------------------------------------
  ll_last <- reactive({
    df <- ll_df()
    dc <- input$ll_last_date
    validate(need(!is.null(dc) && nzchar(dc) && dc %in% names(df),
                  "Choose the date to count from."))
    nm <- input$ll_last_place %||% "district"
    place <- ll_col(nm)
    d <- parse_date_vector(df[[dc]])
    # the same plausibility rule as the rest of the page: a mistyped year must
    # not make a place look as though it reported yesterday
    d[!is.na(d) & d > Sys.Date()] <- as.Date(NA)
    w <- plausible_window(d, P("date_slack", 90))
    if (!is.null(w)) d[!is.na(d) & (d < w[1] | d > w[2])] <- as.Date(NA)
    as_of <- if (isTRUE(P("ll_last_today", TRUE))) Sys.Date() else input$ll_last_asof
    validate(need(!is.null(as_of) && !is.na(as_of), "Choose the date to count to."))
    res <- days_since_last_case(d, place, as_of)
    validate(need(nrow(res$table) > 0, "No place has a case with a usable date."))
    res$date_col <- dc
    res$place_var <- nm
    res
  })

  last_shown <- reactive({
    r <- ll_last()
    utils::head(r$table, max(1, P("ll_last_n", 30)))
  })

  plot_png("ll_last_plot", reactive({
    r <- ll_last(); shown <- last_shown()
    thr <- max(1, P("ll_last_thr", 28))
    lv <- shown$place
    shown$place <- factor(shown$place, levels = lv)
    shown$grp <- factor(ifelse(shown$days < thr, "recent", "quiet"),
                        levels = c("recent", "quiet"),
                        labels = c(sprintf("Fewer than %d days", thr),
                                   sprintf("%d days or more", thr)))
    shown$label <- sprintf("%d day%s (last case %s)", shown$days,
                           ifelse(shown$days == 1, "", "s"),
                           format(shown$last_case, "%d %b %Y"))
    total <- nrow(r$table)
    ggplot(shown, aes(days, place, fill = grp)) +
      geom_col(width = 0.75) +
      geom_text(aes(label = label), hjust = -0.05, size = 3.1) +
      scale_fill_manual(values = c("#c0392b", "#7f8c8d"), name = "Days since last case",
                        drop = FALSE) +
      scale_y_discrete(limits = rev(lv)) +
      scale_x_continuous(breaks = int_breaks, expand = expansion(mult = c(0, 0.38))) +
      labs(x = "Days since the last reported case", y = NULL,
           title = sprintf("Days since the last reported case, by %s",
                           ll_lower(ll_label(r$place_var))),
           subtitle = sprintf("Counted to %s%s from '%s'", format(r$as_of, "%d %b %Y"),
                              if (isTRUE(P("ll_last_today", TRUE))) " (today)" else "",
                              r$date_col),
           caption = if (total > nrow(shown))
             sprintf("The %d most recently reporting of %d places are shown.", nrow(shown), total)
             else NULL) +
      cusum_theme()
  }), width = 10, height = function() max(3.4, 2 + 0.27 * nrow(last_shown())))

  output$ll_last_note <- renderUI({
    r <- ll_last()
    bits <- c(
      if (r$n_no_date > 0) sprintf("%s case(s) have no usable date", format(r$n_no_date, big.mark = ",")),
      if (r$n_no_place > 0) sprintf("%s case(s) have no place recorded", format(r$n_no_place, big.mark = ",")),
      if (r$n_after > 0) sprintf("%s case(s) are dated after the day counted to", format(r$n_after, big.mark = ",")))
    tags$p(tags$small(
      sprintf("Days are counted from each place's latest case to %s. ", format(r$as_of, "%d %b %Y")),
      if (length(bits)) paste0(paste(bits, collapse = "; "),
                               ", so they cannot set a place's last-case date.")))
  })

  output$ll_last_tab <- DT::renderDataTable({
    r <- ll_last()
    tab <- data.frame(r$table$place, r$table$cases,
                      format(r$table$last_case, "%Y-%m-%d"), r$table$days,
                      check.names = FALSE)
    names(tab) <- c(ll_label(r$place_var), "Cases with a date", "Date of last case",
                    "Days since last case")
    ll_dt(tab, page = 15)
  })

  # --- cross-tabulation --------------------------------------------------------
  ll_xt <- reactive({
    r <- input$ll_xt_row %||% "age_group"; cc <- input$ll_xt_col %||% "sex"
    validate(need(r != cc, "Choose two different variables."))
    cross_tab(ll_col(r), ll_col(cc), row_levels = ll_lv(r), col_levels = ll_lv(cc),
              row_top = ll_top_n(), col_top = ll_top_n(),
              include_missing = ll_inc_missing())
  })
  output$ll_xt_tab <- DT::renderDataTable({
    ct <- ll_xt(); type <- input$ll_xt_pct %||% "count"
    tab <- format_cross_tab(ct, type)
    names(tab)[1] <- ll_label(input$ll_xt_row %||% "age_group")
    w <- ll_dt(tab, page = 15)
    if (type != "count") {
      num <- setdiff(names(tab), names(tab)[1])
      w <- DT::formatRound(w, num, 1)
    }
    w
  })
  output$ll_xt_note <- renderUI({
    ct <- ll_xt(); tt <- ct$test
    pct <- switch(input$ll_xt_pct %||% "count", count = "",
                  row = " Percentages add to 100 across each row.",
                  col = " Percentages add to 100 down each column.")
    if (is.null(tt))
      return(tags$p(tags$small("Too few categories for a test.", pct)))
    tags$p(tags$small(
      sprintf("Chi-square test of independence: X2 = %.1f, df = %d, p = %s (n = %s; '(not recorded)' and 'All other' excluded). ",
              tt$statistic, tt$df,
              if (tt$p < 0.001) "<0.001" else sprintf("%.3f", tt$p),
              format(tt$n, big.mark = ",")),
      if (isTRUE(tt$sparse))
        tags$b("More than a fifth of the cells have an expected count below 5, so the p-value is unreliable - merge categories before reading it. "),
      "This is a description of the line list, not adjusted for anything else.", pct))
  })

  # --- cleaning log and download ----------------------------------------------
  output$ll_recode_tab <- DT::renderDataTable({
    rc <- ll()$recodes
    rows <- lapply(names(rc), function(v) {
      r <- rc[[v]]
      if (is.null(r) || !nrow(r)) return(NULL)
      data.frame(Variable = v, Original = r$original, `Changed to` = r$cleaned,
                 Rows = r$n, check.names = FALSE)
    })
    tab <- dplyr::bind_rows(rows)
    validate(need(nrow(tab) > 0, "Nothing needed recoding."))
    ll_dt(tab, page = 20)
  })


  # --- change in cases: last N days against the N before --------------------
  ll_chg_pl <- reactive(input$ll_chg_place %||% "district")

  ll_change <- reactive({
    d <- ll()$data
    validate(need("status" %in% names(d),
                  "Choose the case classification column under 'Line list analysis' in the sidebar - the table separates suspect from confirmed cases."))
    place <- ll_col(ll_chg_pl()); dt <- ll_col("date")
    validate(need(any(!is.na(dt)), "No usable dates in the chosen date column."))
    conf <- d$status %in% (input$ll_chg_conf %||% character(0))
    end <- if (isTRUE(P("ll_chg_latest", TRUE))) NULL else input$ll_chg_end
    tryCatch(
      period_change_table(dt, place, conf, days = P("ll_chg_days", 7), end_date = end),
      error = function(e) validate(conditionMessage(e)))
  })
  ll_chg_label <- reactive(paste("Reporting", ll_lower(ll_label(ll_chg_pl()))))

  ll_change_plot <- reactive({
    change_table_plot(ll_change(), place_label = ll_chg_label())
  })
  # a fixed width keeps the columns the shape they have in the saved image
  output$ll_change_plot <- renderPlot(
    ll_change_plot(), res = 96, width = 1056,
    height = function() round(96 * change_table_size(ll_change())[["height"]]))

  output$dl_ll_change <- downloadHandler(
    filename = function() paste0("change_in_cases_", Sys.Date(), ".png"),
    content = function(file) {
      sz <- change_table_size(ll_change())
      ggplot2::ggsave(file, plot = ll_change_plot(), width = sz[["width"]],
                      height = sz[["height"]], dpi = 200, bg = "white")
    })
  output$dl_ll_change_csv <- downloadHandler(
    filename = function() paste0("change_in_cases_", Sys.Date(), ".csv"),
    content = function(file)
      readr::write_csv(change_table_export(ll_change(), ll_chg_label()), file))

  output$ll_change_note <- renderUI({
    r <- ll_change(); f <- function(x) format(x, "%d %b %Y")
    tags$p(tags$small(sprintf(
      "Latest window %s to %s, previous window %s to %s, dated by '%s'. Cases not counted as confirmed are shown as suspect, so the two always add up to the total. %s case(s) have no usable date and %s fall outside both windows.",
      f(r$last[1]), f(r$last[2]), f(r$prev[1]), f(r$prev[2]), input$ll_time %||% "",
      format(r$n_no_date, big.mark = ","), format(r$n_outside, big.mark = ","))))
  })

  # --- clean line list --------------------------------------------------------
  ll_clean <- reactive({
    validate(need(identical(input$input_type, "linelist"),
                  "A clean line list needs a file with one row per case."))
    df <- if (isTRUE(input$ll_clean_selected)) filtered_raw() else raw_data()
    br <- tryCatch(
      age_breaks_from_scheme(input$ll_age_scheme %||% "5yr", input$ll_age_top %||% 60,
                             input$ll_age_custom %||% ""),
      error = function(e) validate(conditionMessage(e)))
    p <- profile()
    tryCatch(
      clean_linelist(df, sex_col = input$ll_sex, age_col = input$ll_age,
                     age_group_col = input$ll_age_group, district_col = input$ll_district,
                     facility_col = input$ll_facility, ta_col = input$ll_ta,
                     status_col = input$ll_status, outcome_col = input$ll_outcome,
                     time_col = input$ll_time, date_cols = p$date_cols,
                     age_source = input$ll_age_src %||% "derived", age_breaks = br,
                     date_slack = P("date_slack", 90),
                     drop_identifiers = isTRUE(P("ll_clean_pii", TRUE))),
      error = function(e) validate(conditionMessage(e)))
  })

  output$ll_clean_note <- renderUI({
    cl <- ll_clean()
    tags$p(tags$small(
      sprintf("The file will hold %s rows and %d columns.",
              format(nrow(cl$data), big.mark = ","), ncol(cl$data)),
      if (length(cl$dropped_ids))
        sprintf(" Removed as identifiers: %s.", paste(cl$dropped_ids, collapse = ", ")),
      if (length(cl$dropped_junk))
        sprintf(" %d empty column(s) left by the spreadsheet were removed.",
                length(cl$dropped_junk))))
  })

  output$ll_download_clean <- downloadHandler(
    filename = function() paste0("clean_linelist_", Sys.Date(), ".csv"),
    # write_excel_csv adds the byte-order mark Excel needs to read accents
    content = function(file) readr::write_excel_csv(ll_clean()$data, file, na = "")
  )

  output$ll_download <- downloadHandler(
    filename = function() paste0("linelist_analysis_table_", Sys.Date(), ".csv"),
    content = function(file) readr::write_csv(ll()$data, file)
  )

  # --- downloads ------------------------------------------------------------
  output$download_guide <- downloadHandler(
    filename = function() "CUSUM_App_User_Guide.pptx",
    content = function(file) {
      src <- "CUSUM_App_User_Guide.pptx"
      if (!file.exists(src)) {
        showNotification(
          "CUSUM_App_User_Guide.pptx is not in the app folder. Put it next to app.R.",
          type = "error", duration = 10)
        stop("Guide not found next to app.R")
      }
      file.copy(src, file, overwrite = TRUE)
    }
  )

  output$download_data <- downloadHandler(
    filename = function() paste0("cusum_results_", Sys.Date(), ".csv"),
    content = function(file) {
      readr::write_csv(shown(), file)
    }
  )

  output$download_plot <- downloadHandler(
    filename = function() paste0("cusum_epicurve_", Sys.Date(), ".png"),
    content = function(file) {
      ggplot2::ggsave(file, plot = epicurve(), width = 11, height = 5.5,
                      dpi = 300, bg = "white")
    }
  )
}

shinyApp(ui = ui, server = server)
