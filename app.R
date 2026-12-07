# Books, Budgets, and Board Scores — browser (Shinylive) version.
#
# This is the dashboard chunk from the .rmd, copied as-is, with only these
# changes so it can run in a web browser without the raw data files:
#   1. The finished data is read from dashboard_data.rds (made by prep_data.R)
#      instead of being rebuilt from the census, school and library files.
#   2. The map shapes and the profile-map marker points are precomputed.
#   3. The profile search list is sent to the browser up front (server = FALSE).
#   4. The page title and outer page styling from the .rmd are added here.

library(shiny)
library(sf)
library(leaflet)
library(plotly)
if (FALSE) library(S7)  # tells Shinylive to bundle S7 for ggplot2

dashboard_data <- readRDS("dashboard_data.rds")
places            <- dashboard_data$places
display_map       <- dashboard_data$display_map
locator_map       <- dashboard_data$locator_map
map_bounds        <- dashboard_data$map_bounds
profile_points    <- dashboard_data$profile_points
reporting_schools <- dashboard_data$reporting_schools

assessment_choices <- list(
  "Grade 3" = c("Reading" = "grade3_reading", "Writing" = "grade3_writing",
                "Math" = "grade3_math"),
  "Grade 6" = c("Reading" = "grade6_reading", "Writing" = "grade6_writing",
                "Math" = "grade6_math"),
  "Grade 9" = c("Math" = "grade9_math"),
  "Grade 10" = c("OSSLT" = "grade10_osslt")
)
assessment_inputs <- setNames(paste0("assessment_", seq_along(assessment_choices)),
                              names(assessment_choices))
profile_assessments <- do.call(c, unname(lapply(names(assessment_choices), function(grade) {
  choices <- assessment_choices[[grade]]
  setNames(unname(choices), paste(grade, names(choices)))
})))
subject_icons <- c("Reading" = "book-open", "Writing" = "pen",
                   "Math" = "calculator", "OSSLT" = "align-left")
selection_colors <- c("#7145a5", "#e4ad30", "#237386", "#b04565", "#3564b2")

southern_bounds <- c(xmin = -83.2, ymin = 41.65, xmax = -74.25, ymax = 46.15)
palette <- leaflet::colorNumeric(
  c("#f5d5bf", "#edb59f", "#e29482", "#c86b55", "#a74231"),
  domain = c(0, 100),
  na.color = "#d8d5da"
)
search_order <- order(places$label)
search_labels <- paste0(places$label, " (", places$abbreviation, ")")
search_choices <- setNames(places$csd_uid[search_order], search_labels[search_order])

format_metric <- function(value, unit) {
  amount <- formatC(value, format = "f", big.mark = ",",
                    digits = c(score = 1, income = 0, grant = 2, visits = 3)[[unit]])
  if (unit == "visits") {
    small <- is.finite(value) & value != 0 & abs(value) < 0.001
    amount[small] <- formatC(value[small], format = "fg", digits = 2)
  }
  switch(unit, score = paste0(amount, "%"), income = paste0("$", amount),
         grant = paste0("$", amount), visits = amount)
}

profile_card <- function(title, period, values, note = NULL) {
  shiny::tags$section(
    class = "profile-card",
    shiny::h3(title),
    shiny::p(class = "quiet", period),
    shiny::tags$dl(lapply(names(values), function(label) {
      shiny::div(shiny::tags$dt(label), shiny::tags$dd(values[[label]]))
    })),
    if (!is.null(note)) shiny::p(class = "quiet profile-note", note)
  )
}

track <- function(title, values, unit, rows, slots, abbreviations, ready) {
  reported <- values[is.finite(values)]
  limits <- if (unit == "score") c(0, 100) else {
    scale_values <- if (unit == "income" && length(reported)) reported else c(0, reported)
    range(pretty(scale_values, n = 4))
  }
  if (diff(limits) == 0) limits[2L] <- limits[1L] + 1
  transform <- if (unit == "visits") function(x) log1p(x / 0.01) else identity
  scaled_limits <- transform(limits)
  fraction <- function(x) (transform(x) - scaled_limits[1L]) / diff(scaled_limits)
  position <- function(x) sprintf("left: %.5f%%;", 100 * fraction(x))
  visit_ticks <- c(0.03, 0.1, 1)
  visit_ticks <- visit_ticks[fraction(visit_ticks) < 0.86]

  shown <- ready & is.finite(values[rows])
  missing <- ready & !is.finite(values[rows])
  # Move nearby labels into separate lanes and keep their x positions exact.
  lane_values <- list()
  markers <- lapply(which(shown), function(i) {
    value <- values[rows[i]]
    available <- vapply(lane_values, function(used) {
      all(abs(fraction(value) - used) >= 0.16)
    }, logical(1))
    lane <- if (any(available)) which(available)[1L] else length(lane_values) + 1L
    lane_values[[lane]] <<- c(unlist(lane_values[lane]), fraction(value))
    description <- paste(places$label[rows[i]], format_metric(value, unit))
    marker_position <- paste(position(value), sprintf("--lane-offset: %dpx;", (lane - 1L) * 22))
    shiny::tagList(
      if (lane > 1L) {
        shiny::span(class = "track-guide", style = marker_position, `aria-hidden` = "true")
      },
      shiny::tags$span(
        class = paste("track-marker", if (slots[i] == 2L) "dark-text"),
        style = paste(marker_position, "background:", selection_colors[slots[i]]),
        title = description, `aria-label` = description, tabindex = "0", abbreviations[i]
      )
    )
  })

  shiny::div(
    class = "metric-track",
    shiny::div(class = "metric-title", title,
               if (unit == "visits") shiny::div(class = "missing-values", "Log scale")),
    shiny::div(
      class = "track-body",
      shiny::div(
        class = "track-scale",
        style = sprintf("--last-lane-offset: %dpx;", max(0, length(lane_values) - 1L) * 22),
        shiny::div(class = "track-line"),
        if (unit == "visits") lapply(visit_ticks, function(tick) {
          shiny::span(class = "track-tick", style = position(tick), `aria-hidden` = "true")
        }),
        markers,
        if (ready && length(reported)) {
          average <- mean(reported)
          mean_label <- paste("Mean across available Ontario municipalities",
                              format_metric(average, unit))
          shiny::tags$span(class = "track-average", style = position(average),
                           title = mean_label, `aria-label` = mean_label, tabindex = "0")
        }
      ),
      shiny::div(
        class = "track-endpoints",
        shiny::span(format_metric(limits[1L], unit)),
        if (unit == "visits") lapply(visit_ticks, function(tick) {
          shiny::span(class = "track-tick-label", style = position(tick),
                      format(tick, trim = TRUE))
        }),
        shiny::span(format_metric(limits[2L], unit))
      ),
      if (any(missing)) {
        shiny::div(class = "missing-values", paste("Unavailable for",
                                                   paste(abbreviations[missing], collapse = ", ")))
      }
    )
  )
}

overview_ui <- shiny::tagList(
  shiny::div(
    class = "dashboard",
    shiny::tags$section(
      class = "controls", `aria-label` = "Assessment filters",
      shiny::radioButtons("grade", "What grade?", names(assessment_choices),
                          selected = character(0)),
      shiny::conditionalPanel("!input.grade", shiny::p(class = "quiet", "Choose a grade to see its assessments.")),
      lapply(names(assessment_choices), function(grade) {
        choices <- assessment_choices[[grade]]
        shiny::conditionalPanel(
          sprintf("input.grade === '%s'", grade),
          shiny::radioButtons(
            assessment_inputs[[grade]], "Choose an assessment",
            choiceNames = lapply(names(choices), function(subject) {
              shiny::tagList(shiny::icon(subject_icons[[subject]]), " ", subject)
            }),
            choiceValues = unname(choices), selected = character(0)
          ),
          if (grade == "Grade 10") shiny::p(class = "quiet", "Ontario Secondary School Literacy Test")
        )
      }),
      shiny::div(
        class = "municipality-search",
        shiny::textInput("municipality_query", "Find a municipality",
                         placeholder = "Search by name or abbreviation", width = "100%"),
        shiny::uiOutput("municipality_list")
      )
    ),
    shiny::tags$section(
      class = "map-panel",
      shiny::h2("Ontario municipalities"),
      shiny::p(class = "quiet", "Click up to five municipalities. Click again to remove one."),
      shiny::textOutput("map_coverage", container = function(...) shiny::p(class = "quiet", ...)),
      leaflet::leafletOutput("ontario_map", height = 580),
      shiny::uiOutput("map_legend")
    ),
    shiny::div(
      class = "analysis-column",
      shiny::tags$section(
        class = "comparison",
        shiny::div(class = "comparison-header", shiny::h2("Compare municipalities"),
                   shiny::actionButton("clear_map", "Clear", class = "clear-comparison")),
        shiny::div(`aria-live` = "polite", shiny::uiOutput("selected_places")),
        shiny::p(class = "average-key", "Mean across available Ontario municipalities"),
        shiny::uiOutput("comparison_tracks")
      ),
      shiny::tags$section(
        class = "scatter-panel",
        shiny::h2("Income and achievement"),
        shiny::textOutput("scatter_caption", container = function(...) shiny::p(class = "quiet", ...)),
        plotly::plotlyOutput("income_plot", height = "263px")
      )
    )
  ),
  shiny::tags$details(
    class = "methods",
    shiny::tags$summary("Data and methods"),
    shiny::p("Each assessment uses the unweighted mean of reported school results in each 2021 census subdivision. Schools are assigned by location. The scatterplot includes only municipalities with both values and fits an ordinary least squares line. The trend describes an association."),
    shiny::p(sprintf(
      paste("Income is median total household income in 2020.",
            "The 2024 public or union library survey records could be matched to %d of %d Ontario census subdivisions.",
            "Grants and typical-week visits are divided by the library system’s reported resident population served.",
            "The visits track uses a logarithmic scale with an offset of 0.01 visits per resident so zero can be shown.",
            "Shared service totals are used only where we can identify a single corresponding subdivision."),
      sum(places$library_matched), nrow(places)
    )),
    shiny::p(
      "Deseronto’s workbook entry of 10,540 in-person visits is excluded from the typical-week measure because its reporting period could not be verified. The library’s board minutes report 7,163 visits for the year to date as of September 1, 2024. ",
      shiny::tags$a(
        href = "https://www.deserontopubliclibrary.ca/_files/ugd/0dac02_2675cde118084393a07699a84f7955ff.pdf",
        "Deseronto Public Library board minutes"
      )
    ),
    shiny::p(
      shiny::tags$a(href = "https://data.ontario.ca/dataset/school-information-and-student-demographics", "Ontario school results (2024–25)"), " · ",
      shiny::tags$a(href = "https://www12.statcan.gc.ca/census-recensement/2021/dp-pd/prof/index.cfm?Lang=E", "2021 Census Profile"), " · ",
      shiny::tags$a(href = "https://data.ontario.ca/dataset/ontario-public-library-statistics/resource/c264e3ff-b076-48bb-affd-c3597a416ee3", "2024 Ontario Public Library Statistics")
    )
  )
)

dashboard_ui <- shiny::fluidPage(
  title = "Books, Budgets, and Board Scores",
  shiny::tags$head(shiny::tags$style(shiny::HTML("
    body { background: #f8f7fa; color: #292132; font-family: system-ui, sans-serif; line-height: 1.42; margin: 0; }
    .container-fluid { max-width: 1600px; margin: 0 auto; padding: 0 clamp(12px, 2vw, 28px) 18px; }
    h1.title { font: 700 clamp(23px, 2.3vw, 32px)/1.15 Georgia, serif; letter-spacing: -.025em;
      color: #292132; margin: 0 0 16px; padding: 12px 0 10px; border-bottom: 1px solid #e5dfe8; }
    .dashboard { display: grid; grid-template-columns: minmax(148px, .7fr) minmax(285px, 1.6fr) minmax(375px, 2fr);
      gap: 16px; align-items: start; }
    .dashboard h2 { font: 700 23px/1.15 Georgia, serif; letter-spacing: -.02em; margin: 0 0 8px; }
    .controls, .map-panel, .comparison, .scatter-panel { background: #fff; border: 1px solid #e5dfe8; border-radius: 12px; padding: clamp(12px, 1.25vw, 18px); min-width: 0; box-shadow: 0 2px 6px #29213208; }
    .controls { background: #fcfaff; }
    .controls .control-label { margin-bottom: 5px; font-size: 13px; }
    .controls .shiny-input-container { width: 100%; margin-bottom: 15px; }
    .controls .radio { margin: 5px 0; }
    .controls .radio label { display: block; padding: 0; }
    .controls .radio input { position: absolute; width: 1px; height: 1px; opacity: 0; }
    .controls .radio label > span { display: block; border: 1px solid #d9c9eb; border-radius: 7px;
      padding: 8px 10px; background: #fff; color: #352449; }
    .controls .radio label:hover > span { background: #f0e7f9; }
    .controls .radio input:checked + span { background: #7145a5; border-color: #7145a5; color: #fff; }
    .controls .radio input:focus-visible + span { outline: 2px solid #352449; outline-offset: 2px; }
    .controls .radio span i { width: 1.25em; }
    .controls .shiny-panel-conditional .shiny-input-container { margin-bottom: 0; }
    .municipality-search { border-top: 1px solid #e5dfe8; margin-top: 12px; padding-top: 10px; }
    .municipality-search .shiny-input-container { margin-bottom: 6px; }
    .municipality-search select { height: clamp(112px, 24vh, 205px); padding: 3px;
      font-size: 12px; border-color: #d9c9eb; }
    .municipality-search option { padding: 4px 5px; }
    .quiet, .missing-values { color: #61576a; font-size: 12px; }
    .map-panel .quiet { margin: 0 0 6px; }
    .map-panel .quiet:empty { display: none; }
    #ontario_map { height: clamp(280px, calc(100vh - 248px), 480px) !important; }
    .leaflet-container { background: #f6f3f0; border-radius: 8px; }
    .map-view-buttons { display: grid; gap: 4px; }
    .map-view-buttons button { background: #fff; color: #56327e; border: 1px solid #cabbdb;
      border-radius: 5px; padding: 5px 8px; font: 600 12px/1.3 system-ui, sans-serif; }
    .map-view-buttons button:hover, .map-view-buttons button:focus-visible { background: #f0e7f9; }
    .map-key { margin-top: 10px; padding-top: 8px; border-top: 1px solid #eee9ef; font-size: 12px; }
    .map-key-items { display: flex; flex-wrap: wrap; gap: 5px 11px; margin-top: 5px; }
    .map-key-item { display: inline-flex; align-items: center; gap: 4px; white-space: nowrap; }
    .map-key-swatch { width: 11px; height: 11px; border: 1px solid #29213240; border-radius: 2px; }
    .map-key-gradient { height: 10px; border-radius: 2px; margin-top: 6px; }
    .map-key-scale { display: flex; justify-content: space-between; margin-top: 3px; }
    .comparison-header { display: flex; justify-content: space-between; align-items: center; gap: 8px; }
    .comparison-header h2 { margin: 0; }
    .clear-comparison { font-size: 12px; border-radius: 7px; border-color: #cabbdb; color: #56327e; background: #fff; }
    .selected-places { display: flex; flex-wrap: wrap; gap: 5px 12px; min-height: 25px; margin: 6px 0; }
    .place-key { display: inline-flex; gap: 5px; align-items: center; font-size: 12px; }
    .place-key i { display: inline-block; width: 9px; height: 9px; border-radius: 50%; }
    .average-key { color: #256b67; font-size: 12px; margin-bottom: 9px; }
    .average-key::before { content: ''; display: inline-block; height: 13px; margin: 0 6px -2px 0; border-left: 3px dashed #308681; }
    .metric-track { display: grid; grid-template-columns: minmax(100px, 34%) minmax(0, 1fr); gap: 12px;
      align-items: start; border-top: 1px solid #eee9ef; padding: 7px 0; }
    .metric-title { font-size: 12px; font-weight: 650; padding-top: 5px; }
    .track-body { padding: 0 13px; min-width: 0; }
    .track-scale { position: relative; --track-axis: 16px;
      height: calc(var(--track-axis) + 17px + var(--last-lane-offset)); }
    .track-line { position: absolute; top: calc(var(--track-axis) - 1px);
      left: 0; right: 0; height: 2px; background: #7a7180; }
    .track-line::before, .track-line::after { content: ''; position: absolute; width: 1px; height: 9px; top: -4px; background: #7a7180; }
    .track-line::after { right: 0; }
    .track-guide { position: absolute; top: var(--track-axis); height: var(--lane-offset);
      border-left: 1px dashed #aaa3ad; transform: translateX(-50%); pointer-events: none; }
    .track-average { position: absolute; top: var(--track-axis); width: 8px; height: 32px;
      transform: translate(-50%, -50%); cursor: help; }
    .track-average::before { content: ''; position: absolute; inset: 0 auto 0 50%;
      border-left: 3px dashed #308681; transform: translateX(-50%); }
    .track-marker { position: absolute; top: calc(var(--track-axis) + var(--lane-offset));
      z-index: 1;
      width: 25px; height: 21px; line-height: 21px; transform: translate(-50%, -50%);
      text-align: center; border-radius: 50%; color: #fff; font-size: 10px; font-weight: 750; }
    .track-marker.dark-text { color: #292132; }
    .track-endpoints { position: relative; display: flex; justify-content: space-between; color: #61576a; font-size: 10px; font-variant-numeric: tabular-nums; }
    .track-tick { position: absolute; top: calc(var(--track-axis) - 3px);
      height: 6px; width: 1px; background: #7a7180; }
    .track-tick-label { position: absolute; transform: translateX(-50%); }
    .scatter-panel { margin-top: 16px; overflow: hidden; }
    .scatter-panel h2 { margin-bottom: 3px; }
    .methods { margin-top: 12px; font-size: 13px; }
    .methods summary { cursor: pointer; font-weight: 650; }
    .methods p { max-width: 90ch; margin: 7px 0; }
    .dashboard-tabs .nav-tabs { border-bottom: 1px solid #e5dfe8; margin-bottom: 14px; }
    .dashboard-tabs .nav-tabs > li > a { color: #56327e; font-size: 13px; font-weight: 650;
      padding: 6px 12px; }
    .dashboard-tabs .nav-tabs > li.active > a { color: #292132; border-color: #e5dfe8;
      border-bottom-color: #fff; background: #fff; }
    .profile-link { padding: 2px 6px; border-radius: 4px; border: 1px solid #d9c9eb;
      background: #fff; color: #56327e; font-size: 11px; white-space: nowrap; }
    .profile-link:hover { background: #f0e7f9; }
    .dashboard-tabs a:focus-visible, .profile-link:focus-visible {
      outline: 2px solid #56327e; outline-offset: 2px;
    }
    .profile-header, .profile-card { background: #fff; border: 1px solid #e5dfe8;
      border-radius: 12px; padding: clamp(12px, 1.25vw, 18px); min-width: 0;
      box-shadow: 0 2px 6px #29213208; }
    .profile-header { display: flex; flex-wrap: wrap; align-items: center;
      justify-content: space-between; gap: 12px 24px; margin-bottom: 14px; }
    .profile-header h2 { margin: 0; font: 700 clamp(24px, 3vw, 34px)/1.12 Georgia, serif; }
    .profile-filters { display: flex; flex-wrap: wrap; gap: 8px 12px; }
    .profile-filters .shiny-input-container { width: 235px; max-width: 100%; margin: 0; }
    .profile-feature, .profile-context { display: grid; gap: 14px; margin-bottom: 14px; }
    .profile-feature { grid-template-columns: minmax(210px, 2fr) minmax(0, 3fr); }
    .profile-context { grid-template-columns: repeat(3, minmax(0, 1fr)); }
    .profile-card h3 { margin: 0 0 4px; font: 700 19px/1.15 Georgia, serif; }
    .profile-card dl { margin: 10px 0 0; }
    .profile-card dl > div { display: flex; justify-content: space-between; align-items: baseline;
      gap: 12px; padding: 7px 0; border-top: 1px solid #eee9ef; }
    .profile-card dt { font-weight: 500; }
    .profile-card dd, .profile-value { font-weight: 700; font-variant-numeric: tabular-nums; }
    .profile-card dd { text-align: right; }
    .profile-note { margin: 9px 0 0; }
    .profile-result-row { margin: 12px 0; }
    .profile-result-label { display: flex; justify-content: space-between; gap: 10px; }
    .profile-bar { height: 7px; margin-top: 5px; border-radius: 5px; background: #eee9ef; overflow: hidden; }
    .profile-bar-fill { height: 100%; background: #7145a5; }
    .profile-bar-fill.benchmark { background: #308681; }
    .profile-difference { margin: 10px 0 4px; font-weight: 650; }
    @media (max-width: 900px) {
      .dashboard { grid-template-columns: minmax(125px, .55fr) minmax(275px, 1.45fr); }
      .analysis-column { grid-column: 1 / -1; display: grid; grid-template-columns: 1fr 1fr; gap: 14px; }
      .scatter-panel { margin-top: 0; }
    }
    @media (max-width: 680px) {
      .dashboard, .analysis-column { display: block; }
      .profile-feature, .profile-context { grid-template-columns: 1fr; }
      .profile-filters { width: 100%; }
      .profile-filters .shiny-input-container { width: 100%; }
      .map-panel, .comparison, .scatter-panel { margin-top: 16px; }
      #ontario_map { height: 440px !important; }
    }
  "))),
  shiny::tags$script(shiny::HTML("
    document.addEventListener('click', function(event) {
      const button = event.target.closest('button[data-profile-id]');
      if (button) Shiny.setInputValue('open_profile', button.dataset.profileId, {priority: 'event'});
    });
  ")),
  shiny::h1(class = "title", "Books, Budgets, and Board Scores"),
  shiny::div(
    class = "dashboard-tabs",
    shiny::tabsetPanel(
      id = "dashboard_view",
      shiny::tabPanel(
        "Overview", value = "overview",
        overview_ui
      ),
      shiny::tabPanel(
        "Municipality Profile", value = "profile",
        shiny::tags$section(
          class = "profile-header",
          shiny::textOutput("profile_title", container = shiny::h2),
          shiny::div(
            class = "profile-filters",
            shiny::selectizeInput("profile_place", "Find a municipality", choices = NULL,
                                  options = list(placeholder = "Search by name or abbreviation")),
            shiny::selectInput("profile_assessment", "Assessment",
                               c("Choose an assessment" = "", profile_assessments))
          )
        ),
        shiny::conditionalPanel(
          "!input.profile_place",
          shiny::p(class = "profile-card", "Choose a municipality to see its profile.")
        ),
        shiny::conditionalPanel(
          "input.profile_place",
          shiny::div(
            class = "profile-feature",
            shiny::tags$section(
              class = "profile-card", shiny::h3("Location in Ontario"),
              leaflet::leafletOutput("profile_map", height = 230)
            ),
            shiny::tags$section(class = "profile-card", shiny::uiOutput("profile_result"))
          ),
          shiny::uiOutput("profile_context")
        )
      )
    )
  )
)

dashboard_server <- function(input, output, session) {
  selected <- shiny::reactiveVal(setNames(integer(), character()))

  active_assessment <- shiny::reactive({
    grade <- input$grade
    if (length(grade) != 1L || !grade %in% names(assessment_choices)) return(NULL)
    assessment <- input[[assessment_inputs[[grade]]]]
    if (length(assessment) != 1L || !assessment %in% assessment_choices[[grade]]) return(NULL)
    assessment
  })

  assessment_label <- shiny::reactive({
    assessment <- active_assessment()
    if (is.null(assessment)) return(NULL)
    choices <- assessment_choices[[input$grade]]
    paste(input$grade, names(choices)[match(assessment, choices)])
  })

  scores <- shiny::reactive({
    assessment <- active_assessment()
    if (is.null(assessment)) return(rep(NA_real_, nrow(places)))
    places[[assessment]]
  })

  # Browser version: send the full list up front instead of server-side search.
  shiny::updateSelectizeInput(session, "profile_place", choices = c(setNames("", ""), search_choices),
                              server = FALSE)

  shiny::observeEvent(input$open_profile, {
    id <- input$open_profile
    shiny::req(length(id) == 1L, id %in% places$csd_uid)
    shiny::updateSelectizeInput(session, "profile_place", selected = id)
    shiny::updateTabsetPanel(session, "dashboard_view", selected = "profile")
  })

  # Keep the assessment controls in sync across tabs.
  shiny::observeEvent(active_assessment(), {
    assessment <- active_assessment()
    if (is.null(assessment)) assessment <- ""
    if (!identical(input$profile_assessment, assessment)) {
      shiny::updateSelectInput(session, "profile_assessment", selected = assessment)
    }
  }, ignoreNULL = FALSE)

  shiny::observeEvent(input$profile_assessment, {
    assessment <- input$profile_assessment
    if (identical(assessment, active_assessment())) return()
    if (identical(assessment, "")) {
      current <- active_assessment()
      if (!is.null(current)) shiny::updateRadioButtons(session, assessment_inputs[[input$grade]],
                                                       selected = character(0))
      return()
    }
    grades <- names(assessment_choices)
    grade <- grades[vapply(assessment_choices, function(choices) {
      assessment %in% choices
    }, logical(1))]
    shiny::req(length(grade) == 1L)
    shiny::updateRadioButtons(session, assessment_inputs[[grade]], selected = assessment)
    shiny::updateRadioButtons(session, "grade", selected = grade)
  })

  profile_row <- shiny::reactive({
    id <- input$profile_place
    shiny::req(length(id) == 1L, id %in% places$csd_uid)
    match(id, places$csd_uid)
  })

  output$profile_title <- shiny::renderText({
    if (!isTRUE(input$profile_place %in% places$csd_uid)) return("Municipality Profile")
    places$label[profile_row()]
  })

  output$profile_map <- leaflet::renderLeaflet({
    row <- profile_row()
    area <- locator_map[row, ]
    # Browser version: the marker point was precomputed in prep_data.R.
    coords <- profile_points[row, ]
    map <- leaflet::leaflet(options = leaflet::leafletOptions(
      zoomControl = FALSE, attributionControl = FALSE, dragging = FALSE,
      scrollWheelZoom = FALSE, doubleClickZoom = FALSE, boxZoom = FALSE,
      keyboard = FALSE, touchZoom = FALSE, zoomSnap = 0.1
    ))
    map <- leaflet::addPolygons(map, data = locator_map, color = "#fff", weight = 0.6,
                               fillColor = "#d8d5da", fillOpacity = 1,
                               options = leaflet::pathOptions(interactive = FALSE))
    map <- leaflet::addPolygons(map, data = area, color = "#7145a5", weight = 1.5,
                               fillColor = "#7145a5", fillOpacity = 0.8)
    map <- leaflet::addCircleMarkers(map, lng = coords$lng, lat = coords$lat,
                                    label = places$label[row], radius = 5,
                                    color = "#fff", weight = 1.5,
                                    fillColor = "#7145a5", fillOpacity = 1)
    leaflet::fitBounds(map, map_bounds[["xmin"]], map_bounds[["ymin"]],
                       map_bounds[["xmax"]], map_bounds[["ymax"]],
                       options = list(padding = c(12, 12)))
  })

  output$profile_result <- shiny::renderUI({
    row <- profile_row()
    assessment <- active_assessment()
    if (is.null(assessment)) {
      return(shiny::tagList(shiny::h3("EQAO achievement"),
                            shiny::p(class = "quiet", "Choose an assessment to see results.")))
    }
    values <- scores()
    value <- values[row]
    benchmark <- mean(values[is.finite(values)])
    count <- reporting_schools[[assessment]][row]
    result_row <- function(label, score, fill_class = "") {
      shiny::div(
        class = "profile-result-row",
        shiny::div(class = "profile-result-label", shiny::span(label),
                   shiny::strong(class = "profile-value",
                                 if (is.finite(score)) format_metric(score, "score") else "No reported result")),
        if (is.finite(score)) shiny::div(
          class = "profile-bar", `aria-hidden` = "true",
          shiny::div(class = paste("profile-bar-fill", fill_class),
                     style = sprintf("width: %.2f%%;", score))
        )
      )
    }
    difference <- value - benchmark
    shiny::tagList(
      shiny::h3(assessment_label()),
      shiny::p(class = "quiet", "2024–25 EQAO"),
      result_row("Municipality result", value),
      result_row("Ontario municipality mean", benchmark, "benchmark"),
      if (is.finite(difference)) {
        gap <- round(difference, 1)
        shiny::p(class = "profile-difference",
                 if (gap == 0) "Matches the Ontario mean to one decimal place" else
                   sprintf("%.1f percentage points %s the Ontario mean",
                           abs(gap), if (gap > 0) "above" else "below"))
      },
      shiny::p(class = "quiet profile-note",
               paste(count, if (count == 1L) "reporting school" else "reporting schools")),
      shiny::p(class = "quiet profile-note",
               "The local result gives each reporting school equal weight. The Ontario mean gives each municipality with a result equal weight.")
    )
  })

  output$profile_context <- shiny::renderUI({
    row <- profile_row()
    metric <- function(field, unit = NULL) {
      value <- places[[field]][row]
      if (!is.finite(value)) return("Unavailable")
      if (is.null(unit)) formatC(value, format = "f", digits = 0, big.mark = ",") else
        format_metric(value, unit)
    }
    shiny::div(
      class = "profile-context",
      profile_card("Population and age", "2021 Census", c(
        "Total population" = metric("population_2021"),
        "Ages 5–9" = metric("age_5_9"),
        "Ages 10–14" = metric("age_10_14"),
        "Ages 15–64" = metric("age_15_64")
      )),
      profile_card("Household income", "2020 income · 2021 Census", c(
        "Median total household income" = metric("median_household_income", "income")
      )),
      profile_card("Library services", "2024 Ontario Public Library Statistics", c(
        "Provincial grant per resident served" = metric("grant_per_resident", "grant"),
        "Typical-week visits per resident served" = metric("visits_per_resident", "visits")
      ), note = if (!places$library_matched[row]) "No comparable library record was matched." else
        if (places$visits_period_unverified[row]) "The visit reporting period could not be verified.")
    )
  })

  output$municipality_list <- shiny::renderUI({
    query <- trimws(if (is.null(input$municipality_query)) "" else input$municipality_query)
    if (nzchar(query)) {
      choices <- search_choices[grepl(tolower(query), tolower(names(search_choices)), fixed = TRUE)]
      list_label <- "Matching municipalities"
      empty_message <- "No matching municipalities."
    } else {
      reported <- if (is.null(active_assessment())) {
        rowSums(is.finite(as.matrix(places[unname(unlist(assessment_choices))]))) > 0L
      } else {
        is.finite(scores())
      }
      choices <- search_choices[unname(search_choices) %in% places$csd_uid[reported]]
      list_label <- "Municipalities with reported assessment results"
      empty_message <- "No municipalities with reported results."
    }
    if (!length(choices)) return(shiny::p(class = "quiet", empty_message))
    shiny::tags$select(
      id = "map_search", class = "form-control", size = 7,
      `aria-label` = list_label,
      shiny::tags$option(value = "", selected = NA, disabled = NA, hidden = NA),
      lapply(seq_along(choices), function(i) shiny::tags$option(value = choices[[i]], names(choices)[i]))
    )
  })

  output$map_coverage <- shiny::renderText({
    shiny::req(active_assessment())
    sprintf("%d of %d areas have a reported score. Gray marks areas without one.",
            sum(is.finite(scores())), nrow(places))
  })
  # The empty paragraph is hidden until this output has text.
  shiny::outputOptions(output, "map_coverage", suspendWhenHidden = FALSE)

  output$map_legend <- shiny::renderUI({
    label <- assessment_label()
    shiny::req(label)
    gradient <- paste0("background: linear-gradient(to right, ",
                       paste(palette(0:100), collapse = ", "), ")")
    shiny::div(
      class = "map-key",
      shiny::strong(label),
      shiny::div(class = "map-key-gradient", style = gradient, `aria-hidden` = "true"),
      shiny::div(class = "map-key-scale", lapply(paste0(seq(0, 100, 25), "%"), shiny::span)),
      shiny::div(class = "map-key-items",
        shiny::span(class = "map-key-item",
          shiny::span(class = "map-key-swatch",
                      style = paste0("background-color: ", palette(NA_real_)),
                      `aria-hidden` = "true"),
          sprintf("No reported result (%d)", sum(!is.finite(scores())))
        )
      )
    )
  })

  selection <- shiny::reactive({
    slots <- selected()
    rows <- match(names(slots), places$csd_uid)
    abbreviations <- make.unique(places$abbreviation[rows], sep = "")
    list(rows = rows, slots = unname(slots), abbreviations = abbreviations)
  })

  output$ontario_map <- leaflet::renderLeaflet({
    map <- leaflet::leaflet(
      display_map,
      options = leaflet::leafletOptions(minZoom = 3, zoomSnap = 0.25, zoomDelta = 0.5)
    )
    map <- leaflet::addPolygons(
      map, layerId = display_map$csd_uid, label = places$label,
      color = "#766d73", weight = 0.7, opacity = 1,
      fillColor = "#fdfaf7", fillOpacity = 1
    )
    map <- leaflet::fitBounds(map, southern_bounds[["xmin"]], southern_bounds[["ymin"]],
                             southern_bounds[["xmax"]], southern_bounds[["ymax"]],
                             options = list(padding = c(16, 16)))

    # Update the existing paths so a filter or click never resets the map.
    htmlwidgets::onRender(map, "
      function(el, x, views) {
        const map = HTMLWidgets.find('#' + el.id).getMap();
        const control = L.control({position: 'topright'});
        control.onAdd = function() {
          const container = L.DomUtil.create('div', 'map-view-buttons');
          L.DomEvent.disableClickPropagation(container);
          L.DomEvent.disableScrollPropagation(container);
          ['Southern Ontario', 'Full Ontario'].forEach(function(label, i) {
            const button = L.DomUtil.create('button', '', container);
            button.type = 'button';
            button.textContent = label;
            button.addEventListener('click', function() {
              map.fitBounds(views[i], {padding: [16, 16]});
            });
          });
          return container;
        };
        control.addTo(map);
        Shiny.addCustomMessageHandler(el.id + '_locate', function(id) {
          const layer = map.layerManager.getLayer('shape', id);
          if (layer) map.fitBounds(layer.getBounds(), {padding: [24, 24], maxZoom: 10});
        });
        Shiny.addCustomMessageHandler(el.id + '_style', function(message) {
          message.ids.forEach(function(id, i) {
            const layer = map.layerManager.getLayer('shape', id);
            if (!layer) return;
            const selected = message.selected[i];
            layer.setStyle({
              fillColor: message.fills[i],
              color: selected || '#766d73',
              weight: selected ? 3 : 0.7
            });
            layer.setTooltipContent(document.createTextNode(message.labels[i]));
            if (selected) layer.bringToFront();
          });
        });
        Shiny.setInputValue(el.id + '_ready', true);
      }
    ", data = list(
      list(unname(southern_bounds[c("ymin", "xmin")]),
           unname(southern_bounds[c("ymax", "xmax")])),
      list(c(map_bounds[["ymin"]], map_bounds[["xmin"]]),
           c(map_bounds[["ymax"]], map_bounds[["xmax"]]))
    ))
  })

  shiny::observe({
    shiny::req(input$ontario_map_ready)
    marks <- selection()
    outlines <- rep("", nrow(places))
    outlines[marks$rows] <- selection_colors[marks$slots]
    values <- scores()
    ready <- !is.null(active_assessment())
    session$sendCustomMessage("ontario_map_style", list(
      ids = places$csd_uid,
      fills = if (ready) palette(values) else rep("#fdfaf7", nrow(places)),
      selected = outlines,
      labels = if (ready) paste(places$label, ifelse(is.finite(values),
                                    sprintf("%.1f%%", values), "No reported result"), sep = " · ")
               else places$label
    ))
  })

  add_to_comparison <- function(id) {
    current <- selected()
    if (id %in% names(current)) return(invisible(NULL))
    if (length(current) == length(selection_colors)) {
      shiny::showNotification("Select up to five municipalities.", type = "message")
      return(invisible(NULL))
    }
    slot <- setdiff(seq_along(selection_colors), current)[1L]
    selected(c(current, setNames(slot, id)))
  }

  shiny::observeEvent(input$ontario_map_shape_click, {
    id <- input$ontario_map_shape_click$id
    shiny::req(length(id) == 1L, id %in% places$csd_uid)
    current <- selected()
    if (id %in% names(current)) {
      selected(current[names(current) != id])
      if (identical(input$map_search, id)) shiny::updateSelectInput(session, "map_search", selected = "")
    } else {
      add_to_comparison(id)
    }
  })

  shiny::observeEvent(list(input$map_search, input$ontario_map_ready), {
    id <- input$map_search
    shiny::req(input$ontario_map_ready, length(id) == 1L, id %in% places$csd_uid)
    add_to_comparison(id)
    session$sendCustomMessage("ontario_map_locate", id)
  })

  shiny::observeEvent(input$clear_map, {
    selected(setNames(integer(), character()))
    shiny::updateSelectInput(session, "map_search", selected = "")
  })

  output$selected_places <- shiny::renderUI({
    marks <- selection()
    shiny::div(
      class = "selected-places",
      if (!length(marks$rows)) shiny::span(class = "quiet", "No municipalities selected"),
      lapply(seq_along(marks$rows), function(i) {
        shiny::span(
          class = "place-key",
          shiny::tags$i(style = paste0("background:", selection_colors[marks$slots[i]])),
          paste0(places$label[marks$rows[i]], " (", marks$abbreviations[i], ")"),
          shiny::tags$button(
            type = "button", class = "profile-link",
            `data-profile-id` = places$csd_uid[marks$rows[i]],
            `aria-label` = paste("View profile for", places$label[marks$rows[i]]),
            "View profile"
          )
        )
      })
    )
  })

  output$comparison_tracks <- shiny::renderUI({
    marks <- selection()
    ready <- !is.null(active_assessment())
    show_metrics <- ready || length(marks$rows) > 0L
    has_missing_library <- any(!is.finite(places$grant_per_resident[marks$rows]) |
                                 !is.finite(places$visits_per_resident[marks$rows]))
    compare <- function(title, values, unit, show) {
      track(title, values, unit, marks$rows, marks$slots, marks$abbreviations, show)
    }
    shiny::tagList(
      compare("Academic achievement", scores(), "score", ready),
      compare("Median household income", places$median_household_income, "income",
              show_metrics),
      compare("Provincial library operating grant per resident", places$grant_per_resident,
              "grant", show_metrics),
      compare("Typical-week in-person visits per resident", places$visits_per_resident,
              "visits", show_metrics),
      if (has_missing_library) {
        shiny::div(class = "missing-values",
                   "Library values are unavailable when a record could not be matched or a comparable value is missing.")
      },
      if (any(places$visits_period_unverified[marks$rows])) {
        shiny::div(class = "missing-values",
                   "Deseronto’s visit reporting period could not be verified.")
      }
    )
  })

  scatter_data <- shiny::reactive({
    data <- data.frame(
      id = places$csd_uid, place = places$label,
      income = places$median_household_income, score = scores()
    )
    data[is.finite(data$income) & is.finite(data$score), ]
  })

  scatter_fit <- shiny::reactive({
    data <- scatter_data()
    if (nrow(data) < 2L || length(unique(data$income)) < 2L ||
        length(unique(data$score)) < 2L) return(NULL)
    lm(score ~ income, data = data)
  })

  output$scatter_caption <- shiny::renderText({
    label <- assessment_label()
    if (is.null(label)) return("Choose a grade and assessment to see the relationship.")
    records <- nrow(scatter_data())
    fit <- scatter_fit()
    if (is.null(fit)) return(sprintf("%s · %d municipalities with both measures", label, records))
    sprintf("%s · %d municipalities · R² = %.2f", label, records, summary(fit)$r.squared)
  })

  output$income_plot <- plotly::renderPlotly({
    data <- scatter_data()
    marks <- selection()
    matched <- match(data$id, places$csd_uid[marks$rows])
    points <- plotly::plot_ly()
    if (nrow(data)) {
      data$hover <- paste0(htmltools::htmlEscape(data$place), "<br>",
                           format_metric(data$income, "income"), " · ",
                           format_metric(data$score, "score"))
      points <- plotly::add_markers(
        points, data = data[is.na(matched), ], x = ~income, y = ~score,
        text = ~hover, hoverinfo = "text", cliponaxis = FALSE,
        marker = list(size = 6, color = "#8b858f", opacity = 0.55)
      )

      fit <- scatter_fit()
      if (!is.null(fit)) {
        trend <- data.frame(income = range(data$income))
        trend$score <- predict(fit, newdata = trend)
        points <- plotly::add_lines(
          points, data = trend, x = ~income, y = ~score,
          line = list(color = "#407972", width = 2), hoverinfo = "skip"
        )
      }

      for (i in which(!is.na(matched))) {
        slot <- marks$slots[matched[i]]
        points <- plotly::add_markers(
          points, data = data[i, ], x = ~income, y = ~score,
          text = ~hover, hoverinfo = "text", cliponaxis = FALSE,
          marker = list(size = 11, color = selection_colors[slot],
                        line = list(color = "#fff", width = 1))
        )
      }
    } else {
      points <- plotly::add_markers(
        points, x = 0, y = 0, marker = list(opacity = 0), hoverinfo = "skip"
      )
    }
    points <- plotly::layout(
      points, showlegend = FALSE, hovermode = "closest",
      margin = list(l = 60, r = 12, t = 8, b = 58),
      font = list(color = "#433b49"),
      xaxis = list(title = list(text = "Median household income", standoff = 12),
                   range = range(pretty(places$median_household_income, n = 5)),
                   tickprefix = "$", separatethousands = TRUE, fixedrange = TRUE),
      yaxis = list(title = list(text = "Achievement", standoff = 8), range = c(0, 100),
                   ticksuffix = "%", fixedrange = TRUE)
    )
    plotly::config(points, displayModeBar = FALSE)
  })
}

shiny::shinyApp(ui = dashboard_ui, server = dashboard_server)
