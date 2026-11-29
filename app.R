library(shiny)
library(shinydashboard)
library(DT)
library(tidyverse)
library(leaflet)

# Three frozen snapshots: fact table, scores, optimizer
load("data/app_data.RData")

if (file.exists("data/app_scores.RData")) {
  load("data/app_scores.RData")
} else {
  scores <- tibble()
}
if (!exists("evidence")) evidence <- list()

if (file.exists("data/app_optimizer.RData")) {
  load("data/app_optimizer.RData")
}
if (!exists("opt")) {
  opt <- list(config = NULL, excluded = tibble(), snapshot = tibble(),
              history = tibble(), labels = tibble(), tables = list())
}

maps <- list(
  Shenzhen   = sf::st_read("data/01_fact_input/maps/shenzhen.geojson", quiet = TRUE),
  "New York" = sf::st_read("data/01_fact_input/maps/new_york.geojson", quiet = TRUE))

fmt_n   <- function(x) format(round(as.numeric(x)), big.mark = ",", scientific = FALSE, trim = TRUE)
fmt_pct <- function(x) ifelse(is.finite(x), sprintf("%.1f%%", 100 * x), "N/A")

theme_cg <- function() {
  theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          legend.position = "top", legend.title = element_blank(),
          legend.key.size = unit(10, "pt"), legend.text = element_text(size = 9),
          axis.title = element_blank(), axis.text = element_text(colour = "#6b8086", size = 9),
          strip.text = element_text(colour = "#486970", size = 9))
}

theme_cg_xy <- function() {
  theme_cg() + theme(axis.title = element_text(size = 9, colour = "#486970"))
}

# Placeholder plot for empty data so the page never errors
empty_plot <- function(msg = "No records under the current filter") {
  ggplot() +
    annotate("text", x = 0, y = 0, label = msg, colour = "#71898d", size = 3.5) +
    theme_void()
}

market_of <- function(city) if (city == "New York") "New York" else "Shenzhen daily"

as_of_of <- function(city) {
  z <- scores$as_of[scores$city == city]
  z <- z[!is.na(z)]
  if (!length(z)) return(max(fact$date, na.rm = TRUE))
  max(z)
}

city_code <- function(city) if (city == "New York") "new_york" else "shenzhen"

district_cn <- c(
  "Bao'an" = "Bao'an", Baoan = "Bao'an", Dapeng = "Dapeng", Futian = "Futian", Guangming = "Guangming",
  Longgang = "Longgang", Longhua = "Longhua", Luohu = "Luohu", Nanshan = "Nanshan",
  Pingshan = "Pingshan", Shenshan = "Shenshan", Unmapped = "Unknown district", Yantian = "Yantian",
  Bronx = "Bronx", Brooklyn = "Brooklyn", Manhattan = "Manhattan",
  Queens = "Queens", `Staten Island` = "Staten Island")

district_label <- function(x) {
  x <- as.character(x)
  out <- unname(district_cn[x])
  out[is.na(out)] <- x[is.na(out)]
  idx <- !is.na(x) & x == "0"
  out[idx] <- "Unknown borough"
  out
}

link_label <- function(x) {
  x <- as.character(x)
  ifelse(x == "Ambiguous name; review required", "Ambiguous name, review needed",
         ifelse(x == "Exact normalized name + address", "Normalized name + exact address",
                ifelse(x == "Unmatched", "Unmatched",
                       ifelse(x == "Unique-name candidate; address not verified",
                              "Unique-name candidate, address unverified", x))))
}

pct_lab <- function(v) paste0(round(100 * v), "%")

city_summary <- function(x, by, city) {
  if (nrow(x) == 0) return(tibble())
  x <- x %>%
    mutate(volume   = if (city == "Shenzhen") as.integer(result_valid %in% TRUE) else 1L,
           eligible = if (city == "Shenzhen") result_valid %in% TRUE else
                        inspection_type == "Cycle Inspection / Initial Inspection" & !is.na(score),
           positive = if (city == "Shenzhen") key_items > 0 else score > 13)
  z <- if (by == "district") group_by(x, district) else group_by(x, month)
  z %>% summarise(count = sum(volume), den = sum(eligible),
                  k = sum(eligible & positive, na.rm = TRUE), .groups = "drop") %>%
    mutate(rate = ifelse(den > 0, 100 * k / den, NA_real_))
}

bars_by <- function(x, by, city, selected = "All") {
  z <- city_summary(x, by, city)
  if (nrow(z) == 0) return(empty_plot())
  z <- z %>% mutate(label = reorder(district_label(z[[by]]), count))
  counts <- if (city == "Shenzhen") "Valid records" else "Cycle inspections"
  rates  <- if (city == "Shenzhen") "Key-item positive rate (%)" else "Initial score >13 (%)"
  z <- z %>% pivot_longer(c(count, rate), names_to = "metric", values_to = "value") %>%
    mutate(metric = factor(metric, levels = c("count", "rate"), labels = c(counts, rates)))
  sel <- if (by == "district") selected else "All"
  z$fillkey <- if (identical(sel, "All") || !sel %in% z[[by]]) as.character(z$metric)
               else ifelse(z[[by]] == sel, as.character(z$metric), "Other districts")
  cols <- if (city == "Shenzhen") c("Valid records" = "#087e83", "Key-item positive rate (%)" = "#c58d42")
          else c("Cycle inspections" = "#087e83", "Initial score >13 (%)" = "#c58d42")

  ggplot(z, aes(value, label, fill = fillkey)) +
    geom_col(width = .6, na.rm = TRUE) + facet_wrap(~ metric, scales = "free_x", nrow = 1) +
    scale_fill_manual(values = c(cols, "Other districts" = "#ccd8d4")) +
    scale_x_continuous(labels = fmt_n) + theme_cg() +
    theme(legend.position = "none", axis.title = element_blank())
}

trend_by <- function(x, city) {
  if (nrow(x) == 0) return(empty_plot())
  x <- x %>% mutate(month = make_date(year(date), month(date), 1))
  z <- city_summary(x, "month", city)
  grid <- seq(min(z$month), max(z$month), by = "month")
  z <- tibble(month = as.Date(grid)) %>% left_join(z, by = "month") %>% arrange(month) %>%
    pivot_longer(c(count, rate), names_to = "metric", values_to = "value") %>%
    mutate(metric = factor(metric, levels = c("count", "rate"),
                           labels = if (city == "Shenzhen")
                             c("Valid records", "Key-item positive rate (%)") else
                             c("Cycle inspections", "Initial score >13 (%)")))
  ggplot(z, aes(month, value, colour = metric, group = metric)) +
    geom_line(linewidth = .85, na.rm = TRUE) + geom_point(size = 1.1, na.rm = TRUE) +
    facet_wrap(~ metric, ncol = 1, scales = "free_y") +
    scale_colour_manual(values = c("#087e83", "#c58d42")) +
    theme_cg() + theme(legend.position = "none")
}

district_leaflet <- function(x, shape, city, selected = "All") {
  z <- city_summary(x, "district", city)
  if (nrow(z) == 0) z <- tibble(district = character(), count = numeric(),
                                den = numeric(), k = numeric(), rate = numeric())
  s <- left_join(shape, z, by = "district")
  s$count[is.na(s$count)] <- 0
  s$den[is.na(s$den)] <- 0
  domain <- c(0, max(c(.01, s$rate), na.rm = TRUE))
  pal <- leaflet::colorNumeric(c("#e4f2ed", "#7cb9a6", "#087e83", "#24474b"),
                               domain = domain, na.color = "#e5ebec")
  s$tip <- paste0("<strong>", district_label(s$district), "</strong><br>", fmt_n(s$count),
                  if (city == "Shenzhen") " valid records" else " cycle inspections",
                  "<br>", ifelse(is.na(s$rate), "No valid denominator",
                                 paste0(round(s$rate, 1), "% · ", s$k, " / ", s$den)),
                  "<br>Click to filter district")
  leaflet::leaflet(s, options = leaflet::leafletOptions(zoomControl = TRUE, minZoom = 8, maxZoom = 15)) |>
    leaflet::addPolygons(layerId = ~ district, fillColor = ~ pal(rate), fillOpacity = .82,
                         color = ~ ifelse(district == selected, "#ba7c30", "white"),
                         weight = ~ ifelse(district == selected, 3, 1.5),
                         label = lapply(s$tip, HTML),
                         highlightOptions = leaflet::highlightOptions(weight = 3, color = "#274b52", bringToFront = TRUE)) |>
    leaflet::addLegend(position = "bottomright", pal = pal, values = domain,
                       title = if (city == "Shenzhen") "Key-item positive rate (%)" else "Initial score >13 (%)",
                       opacity = .85) |>
    leaflet::addControl(HTML(if (city == "Shenzhen")
      'Source: DataV · © <a href="https://www.openstreetmap.org/copyright" target="_blank">OSM contributors</a> · approx. WGS84'
      else '<a href="https://www.nyc.gov/content/planning/pages/resources/datasets/borough-boundaries" target="_blank">NYC DCP boundaries</a>'),
      position = "bottomleft")
}

flow_plot <- function(z) {
  if (nrow(z) == 0) return(empty_plot("No complete follow-up chain in this filter"))
  n <- nrow(z); k <- sum(z$relapsed, na.rm = TRUE)
  boxes <- data.frame(
    xmin = c(0.00, 0.38, 0.76, 0.76), xmax = c(0.22, 0.60, 1.00, 1.00),
    ymin = c(0.34, 0.34, 0.52, 0.16), ymax = c(0.66, 0.66, 0.90, 0.54),
    fill = c("#c58d42", "#65a999", "#be5b4c", "#b5d4c7"),
    label = c(paste0("Initial >13\n(", n, ")"), paste0("Recheck ≤13\n(", n, ")"),
              paste0("Next initial >13\n(", k, ")"), paste0("Next initial ≤13\n(", n - k, ")")))
  links <- data.frame(x = c(0.22, 0.60, 0.60), xend = c(0.38, 0.76, 0.76),
                      y = c(0.50, 0.50, 0.50), yend = c(0.50, 0.71, 0.35), w = c(n, k, n - k))
  links$lw <- 1 + 8 * links$w / max(n, 1)
  ggplot() +
    geom_segment(data = links, aes(x = x, y = y, xend = xend, yend = yend, linewidth = lw),
                 colour = "#cdddd5", lineend = "round") + scale_linewidth_identity() +
    geom_rect(data = boxes, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill),
              colour = "white") + scale_fill_identity() +
    geom_text(data = boxes, aes(x = (xmin + xmax) / 2, y = (ymin + ymax) / 2, label = label),
              size = 2.8, colour = "white", lineheight = .95) +
    xlim(0, 1) + ylim(0, 1) + theme_void()
}

empty_pool <- function() {
  tibble(
    store_uid = character(), store_name = character(), district = character(),
    date = as.Date(character()), events = integer(), anomaly = integer(),
    severity = numeric(), days = integer(),
    predicted_risk = numeric(), risk_rank = integer())
}

# Store pool: latest valid inspection per store, plus score and rank
build_pool <- function(x, city, scores_city) {
  ids <- scores_city$store_uid
  xx <- x %>% filter(store_uid %in% ids)
  if (nrow(xx) == 0) return(empty_pool())
  latest <- xx %>% arrange(store_uid, desc(date)) %>% distinct(store_uid, .keep_all = TRUE)
  if (city == "Shenzhen") {
    latest <- latest %>% filter(result_valid %in% TRUE, !(same_day_conflict %in% TRUE))
  }
  if (nrow(latest) == 0) return(empty_pool())
  latest$events  <- tabulate(match(xx$store_uid, latest$store_uid), nbins = nrow(latest))
  latest$anomaly <- tabulate(match(xx$store_uid[xx$is_anomaly %in% TRUE],
                                   latest$store_uid), nbins = nrow(latest))
  ref <- as_of_of(city)
  sev <- if (city == "Shenzhen")
    (2 * ifelse(is.na(latest$key_items), 0L, latest$key_items) +
         ifelse(is.na(latest$general_items), 0L, latest$general_items)) / 40
  else
    ifelse(is.na(latest$score), 0, latest$score) / 40
  sev <- ifelse(sev > 1, 1, sev)
  latest %>% mutate(severity = sev, days = as.integer(ref - latest$date)) %>%
    left_join(scores_city %>% select(store_uid, predicted_risk, risk_rank), by = "store_uid")
}

store_history <- function(id) {
  fact[fact$store_uid == id, ] %>% arrange(date)
}

ui <- dashboardPage(
  skin = "black",

  dashboardHeader(title = "ChainGuard"),

  dashboardSidebar(
    sidebarMenu(id = "tabs",
      menuItem("01 Plan",         tabName = "plan"),
      menuItem("02 Scores",       tabName = "evidence"),
      menuItem("03 EDA",          tabName = "monitor"),
      menuItem("04 Store lookup", tabName = "explain")
    ),
    selectInput("city", "City",
                choices = c("Shenzhen" = "Shenzhen", "New York" = "New York")),
    selectInput("district", "District", choices = c("All" = "All")),
    selectInput("sector", "Sector",
                choices = c("Catering · name candidate" = "Catering-name candidate", "All" = "All")),
    dateRangeInput("dates", "Observation window",
                   start = "2023-01-01", end = "2025-12-31",
                   min = "2022-01-01", max = "2026-10-31",
                   format = "yyyy-mm-dd", separator = " to "),
    helpText("District, sector and window do not affect the schedule.")
  ),

  dashboardBody(

    tags$head(tags$style(HTML("
      body, html, .wrapper, .content-wrapper { background:#f2f4f4; color:#273133; }
      .leaflet-container { background:#ffffff; }

      .main-header .logo, .main-header .navbar { background:#ffffff !important; }
      .main-header .logo { color:#273133 !important; border-right-color:#d7dfdc; }
      .main-header .navbar .nav > li > a,
      .main-header .navbar .sidebar-toggle { color:#586663 !important; }

      .main-sidebar { background:#edf1ef !important; }
      .main-sidebar .sidebar-menu > li > a { color:#273133 !important; }
      .main-sidebar .sidebar-menu > li.active > a,
      .main-sidebar .sidebar-menu > li > a:hover {
        background:#e3eae6 !important; color:#24564e !important; }
      .main-sidebar .control-label, .main-sidebar label { color:#45534e; }

      .box.box-solid.box-primary > .box-header { background:#24564e !important; }

      .small-box.bg-teal   { background-color:#087e83 !important; }
      .small-box.bg-aqua   { background-color:#75aa97 !important; }
      .small-box.bg-olive  { background-color:#94613a !important; }
      .small-box.bg-maroon { background-color:#a34f43 !important; }

      .irs--shiny .irs-bar, .irs--shiny .irs-single {
        background:#087e83 !important; border-color:#087e83 !important; }
      .irs--shiny .irs-handle { border-color:#087e83 !important; }
      .form-check-input:checked, input[type='checkbox']:checked {
        background-color:#087e83 !important; border-color:#087e83 !important; }

      .cg-note { color:#45534e; font-size:12px; line-height:1.6; margin:2px 0 12px; }
      .cg-note strong { color:#24564e; }

      .plan-kpi { display:flex; align-items:baseline; gap:10px; margin:8px 0; }
      .plan-num { font-size:30px; font-weight:600; color:#24564e; line-height:1; }
      .plan-lab { font-size:12px; color:#45534e; }
    "))),

    tabItems(

      tabItem(tabName = "plan",
        fluidRow(
          column(8,
            box(title = "Frozen optimizer controls", status = "primary", solidHeader = TRUE, width = 12,
                fluidRow(
                  column(6,
                         selectInput("plan_mode", "Data mode",
                                     choices = c("Current snapshot" = "snapshot",
                                                 "Historical replay" = "historical"),
                                     selected = "snapshot")),
                  column(6,
                         sliderInput("plan_hours", "Available inspection hours",
                                     min = 0, max = 120, value = 36, step = 3),
                         helpText("Visits = floor(hours / 3); 36 hours = 12 stores.",
                                  "The frozen model has no district floor."))
                ),
                conditionalPanel(
                  condition = "input.plan_mode == 'historical'",
                  fluidRow(
                    column(6, selectInput("plan_split", "Replay dataset",
                                          choices = c("Test" = "test", "Validation" = "validation"))),
                    column(6, selectInput("plan_date", "Scoring date", choices = NULL))),
                  helpText("Only dates present in the frozen replay are listed."))
            )
          ),
          column(4,
            box(title = "Current plan", status = "primary", solidHeader = TRUE, width = 12,
                div(class = "plan-kpi",
                    div(class = "plan-num", textOutput("plan_summary_visits", inline = TRUE)),
                    div(class = "plan-lab", "Visits on list")),
                div(class = "plan-kpi",
                    div(class = "plan-num", textOutput("plan_summary_pos", inline = TRUE)),
                    div(class = "plan-lab", "Expected positives")),
                div(class = "cg-note", textOutput("plan_summary_note", inline = TRUE)))
          )
        ),
        fluidRow(
          box(title = "Shortlist", status = "primary", solidHeader = TRUE, width = 12,
              DTOutput("plan_table"))
        ),
        fluidRow(
          box(title = "Budget — predicted vs observed", status = "primary", solidHeader = TRUE, width = 7,
              plotOutput("plan_frontier", height = 250)),
          box(title = "Where the visits go", status = "primary", solidHeader = TRUE, width = 5,
              conditionalPanel(
                condition = "input.plan_mode == 'historical'",
                selectInput("plan_dist_scope", NULL,
                            choices = c("Current date" = "date", "Full replay period" = "all"),
                            selected = "date")),
              plotOutput("plan_districts", height = 250))
        ),
        conditionalPanel(
          condition = "input.plan_mode == 'historical'",
          fluidRow(
            box(title = "Monthly observed precision", status = "primary", solidHeader = TRUE, width = 7,
                plotOutput("plan_monthly", height = 240)),
            box(title = "Replay summary", status = "primary", solidHeader = TRUE, width = 5,
                div(class = "cg-note", textOutput("plan_replay_note", inline = TRUE)))
          )
        )
      ),

      tabItem(tabName = "evidence",
        div(class = "cg-note", textOutput("evidence_note", inline = TRUE)),
        fluidRow(
          valueBoxOutput("m1", width = 4),
          valueBoxOutput("m2", width = 4),
          valueBoxOutput("m3", width = 4)
        ),
        fluidRow(
          box(title = "Score distribution: how many at the top", status = "primary", solidHeader = TRUE, width = 7,
              plotOutput("score_survival", height = 280)),
          box(title = "Score bands: do they carry positives?", status = "primary", solidHeader = TRUE, width = 5,
              DTOutput("score_bands"))
        ),
        fluidRow(
          box(title = "Cumulative capture: positives in the top x%", status = "primary", solidHeader = TRUE, width = 7,
              plotOutput("capture_plot", height = 280)),
          box(title = "Calibration: predicted vs observed", status = "primary", solidHeader = TRUE, width = 5,
              plotOutput("calibration_plot", height = 280))
        )
      ),

      tabItem(tabName = "monitor",
        fluidRow(
          valueBoxOutput("kpi1", width = 3),
          valueBoxOutput("kpi2", width = 3),
          valueBoxOutput("kpi3", width = 3),
          valueBoxOutput("kpi4", width = 3)
        ),
        conditionalPanel(
          condition = "input.city == 'Shenzhen'",
          div(class = "cg-note",
              "“Stores with external alerts” = adverse sampling result or Grade A downgrade, deduplicated by store identity; this is not the model risk score.")),
        fluidRow(
          box(title = "District risk map", status = "primary", solidHeader = TRUE, width = 6,
              leafletOutput("map", height = 330)),
          box(title = "District comparison", status = "primary", solidHeader = TRUE, width = 6,
              plotOutput("district_comparison", height = 355))
        ),
        fluidRow(
          box(title = "Monthly inspection trend", status = "primary", solidHeader = TRUE, width = 12,
              plotOutput("trend", height = 300))
        ),
        fluidRow(
          box(title = "Inspection severity", status = "primary", solidHeader = TRUE, width = 6,
              plotOutput("severity", height = 280)),
          box(title = textOutput("change_title", inline = TRUE), status = "primary", solidHeader = TRUE, width = 6,
              plotOutput("change", height = 280),
              textOutput("change_note"))
        ),
        conditionalPanel(
          condition = "input.city == 'Shenzhen'",
          fluidRow(
            box(title = "Product sampling", status = "primary", solidHeader = TRUE, width = 12,
                selectInput("sample_result", NULL, width = "230px",
                            choices = c("All results" = "all",
                                        "Adverse only" = "adverse",
                                        "Qualified only" = "qualified")),
                textOutput("sampling_summary"),
                DTOutput("sampling_table"))
          )
        )
      ),

      tabItem(tabName = "explain",
        fluidRow(
          box(title = "Store", status = "primary", solidHeader = TRUE, width = 12,
              fluidRow(
                column(5, textInput("store_query", "Search store name / ID",
                                    placeholder = "Type a keyword, e.g. “Dapeng” or SZD-…")),
                column(7, selectInput("explain_store", "Matched store", choices = NULL, width = "100%"))
              ),
              div(class = "cg-note", textOutput("store_search_note", inline = TRUE)))
        ),
        fluidRow(
          valueBoxOutput("e1", width = 3),
          valueBoxOutput("e2", width = 3),
          valueBoxOutput("e3", width = 3),
          valueBoxOutput("e4", width = 3)
        ),
        div(class = "cg-note", textOutput("peers_note", inline = TRUE)),
        fluidRow(
          box(title = "Inspection history", status = "primary", solidHeader = TRUE, width = 7,
              plotOutput("timeline", height = 270)),
          box(title = "Where this store sits among peers", status = "primary", solidHeader = TRUE, width = 5,
              plotOutput("drivers", height = 270))
        )
      )
    )
  )
)

server <- function(input, output, session) {

  observeEvent(input$city, {
    z <- fact %>% filter(market == market_of(input$city))
    vals <- c("All", sort(unique(z$district)))
    labs <- ifelse(vals == "All", "All", district_label(vals))
    updateSelectInput(session, "district",
                      choices = setNames(vals, labs), selected = "All")
    updateSelectInput(session, "sector",
                      choices = c("All", sort(unique(z$sector))),
                      selected = if (input$city == "Shenzhen") "Catering-name candidate" else "All")
  })

  scope <- function(use_district = TRUE, window = TRUE, until = NULL) {
    z <- fact %>% filter(market == market_of(input$city))
    if (window) z <- filter(z, date >= input$dates[1], date <= input$dates[2])
    if (!is.null(until)) z <- filter(z, date <= until)
    if (use_district && input$district != "All") z <- filter(z, district == input$district)
    if (input$sector != "All") z <- filter(z, sector == input$sector)
    z
  }

  current   <- reactive(scope())
  citywide  <- reactive(scope(use_district = FALSE))
  scope_now <- reactive(scope(window = FALSE, until = as_of_of(input$city)))

  scores_city <- reactive({
    scores %>% filter(city == input$city)
  })

  pool <- reactive({
    if (nrow(scores_city()) == 0) return(empty_pool())
    x <- scope_now()
    build_pool(x, input$city, scores_city())
  })

# Store search: top 500 by score by default, at most 200 when searching
  store_search <- reactive({
    p <- pool() %>% filter(!is.na(predicted_risk))
    q <- if (is.null(input$store_query)) "" else trimws(input$store_query)
    if (!nzchar(q)) {
      return(list(rows = head(p %>% arrange(desc(predicted_risk)), 500),
                  total = nrow(p), limited = nrow(p) > 500, q = q))
    }
    hit <- str_detect(coalesce(p$store_name, ""), fixed(q, ignore_case = TRUE)) |
      str_detect(as.character(p$store_uid), fixed(q, ignore_case = TRUE)) |
      str_detect(coalesce(district_label(p$district), ""), fixed(q, ignore_case = TRUE))
    rows <- p[hit, , drop = FALSE] %>% arrange(desc(predicted_risk))
    list(rows = head(rows, 200), total = nrow(rows), limited = nrow(rows) > 200, q = q)
  })

  observeEvent(store_search(), {
    z <- store_search()$rows
    if (nrow(z) == 0) {
      updateSelectInput(session, "explain_store", choices = character(0))
      return()
    }
    labels <- sprintf("%s · %s (%s)",
                      ifelse(is.na(z$risk_rank), seq_len(nrow(z)), z$risk_rank),
                      z$store_name, district_label(z$district))
    sel <- input$explain_store
    if (is.null(sel) || !sel %in% z$store_uid) sel <- z$store_uid[1]
    updateSelectInput(session, "explain_store",
                      choices = setNames(z$store_uid, labels), selected = sel)
  })

  output$store_search_note <- renderText({
    s <- store_search()
    if (!nzchar(s$q)) {
      return(sprintf("Top 500 by model score shown by default; %s scored stores in scope, search to reach all.",
                     fmt_n(s$total)))
    }
    if (s$total == 0) return("No matching store — try another keyword.")
    sprintf("%s matches%s.", fmt_n(s$total),
            if (isTRUE(s$limited)) "; top 200 shown, refine the keyword" else "")
  })

  selected_id <- reactive({
    id <- input$explain_store
    if (!is.null(id) && nzchar(id)) return(id)
    z <- store_search()$rows
    if (nrow(z)) z$store_uid[1] else NULL
  })

  store_row <- reactive({
    id <- selected_id()
    if (is.null(id) || !nzchar(id)) return(NULL)
    z <- pool() %>% filter(store_uid == id)
    if (nrow(z) == 0) NULL else z[1, ]
  })

  store_events <- reactive({
    id <- selected_id()
    if (is.null(id) || !nzchar(id)) return(fact[0, ])
    store_history(id)
  })

  output$e1 <- renderValueBox({
    s <- store_row()
    if (is.null(s)) return(valueBox("—", "Score", color = "teal"))
    valueBox(sprintf("%.1f", 100 * s$predicted_risk),
             sprintf("/ 100 · frozen score (%s)", format(as_of_of(input$city))),
             color = "teal")
  })

  output$e2 <- renderValueBox({
    s <- store_row()
    if (is.null(s)) return(valueBox("—", "City rank", color = "aqua"))
    valueBox(fmt_n(s$risk_rank),
             sprintf("%s scored identities in total", fmt_n(nrow(scores_city()))),
             color = "aqua")
  })

  output$e3 <- renderValueBox({
    s <- store_row()
    if (is.null(s)) return(valueBox("—", "Since last inspection", color = "olive"))
    valueBox(fmt_n(s$days), sprintf("days (last %s)", format(s$date)), color = "olive")
  })

  output$e4 <- renderValueBox({
    s <- store_row()
    if (is.null(s)) return(valueBox("—", "History", color = "maroon"))
    valueBox(sprintf("%d", s$anomaly),
             sprintf("%d positives across all observed inspections", s$events),
             color = "maroon")
  })

  output$timeline <- renderPlot({
    e <- store_events()
    if (nrow(e) == 0) return(empty_plot("No inspection records for this store"))
# Shenzhen plots severity %, New York plots raw deduction points
    sz <- input$city == "Shenzhen"
    z <- e %>% tail(n = 8) %>%
      mutate(sev_raw = if (sz)
               100 * (2 * ifelse(is.na(key_items), 0L, key_items) +
                        ifelse(is.na(general_items), 0L, general_items)) / 40
             else ifelse(is.na(score), 0, score),
             sev = ifelse(sev_raw > 100, 100, sev_raw),
             result = if (sz) {
               ifelse(!result_valid, "Result unavailable",
                      ifelse(key_items > 0, "Key item failed",
                             ifelse(nonconforming_total > 0, "General items only", "No violations")))
             } else ifelse(score > 13, "Score > 13", "Score ≤ 13"))
    p <- ggplot(z, aes(date, sev))
    if (nrow(z) > 1) p <- p + geom_line(colour = "#cdddd5", linewidth = .6)
    if (!sz) p <- p + geom_hline(yintercept = 13, linetype = 2, colour = "#c58d42")
    p + geom_point(aes(colour = result), size = 2.8, na.rm = TRUE) +
      geom_text(aes(label = if (sz) sprintf("%.0f%%", sev) else sprintf("%.0f", sev)),
                vjust = -1, size = 2.6, colour = "#486970") +
      scale_colour_manual(values = c("Key item failed" = "#a34f43", "General items only" = "#c58d42",
                                     "No violations" = "#087e83", "Result unavailable" = "#9fb3b0",
                                     "Score > 13" = "#a34f43", "Score ≤ 13" = "#087e83")) +
      scale_x_date(date_labels = "%Y-%m") +
      ylim(0, if (sz) 100 else max(20, max(z$sev) * 1.15)) +
      labs(x = NULL, y = if (sz) "Severity (%)" else "Inspection score") + theme_cg_xy()
  })

  district_context <- reactive({
    ref <- as_of_of(input$city)
    z <- fact %>% filter(market == market_of(input$city), date > ref - 90, date <= ref)
    if (input$sector != "All") z <- filter(z, sector == input$sector)
    if (input$city == "Shenzhen") {
      z %>% filter(result_valid %in% TRUE) %>% group_by(district) %>%
        summarise(rate = mean(key_items > 0, na.rm = TRUE), n = n(), .groups = "drop")
    } else {
      z %>% filter(inspection_type == "Cycle Inspection / Initial Inspection", !is.na(score)) %>%
        group_by(district) %>%
        summarise(rate = mean(score > 13, na.rm = TRUE), n = n(), .groups = "drop")
    }
  })

  driver_data <- reactive({
    s <- store_row()
    if (is.null(s)) return(tibble())
    p <- pool(); ctx <- district_context()
    rate_pool <- (p$anomaly + 1) / (p$events + 2)
    ctx_rate <- ctx$rate[match(s$district, ctx$district)]
    if (!length(ctx_rate)) ctx_rate <- NA_real_
    hist_rate <- (s$anomaly + 1) / (s$events + 2)
    tibble(
      driver = c("District positive rate, 90 days", "Store historical positive rate",
                 "Latest result severity", "Days since last inspection"),
      value = c(ctx_rate, hist_rate, s$severity, s$days),
      pct = c(if (is.na(ctx_rate)) NA_real_ else 100 * mean(ctx$rate <= ctx_rate, na.rm = TRUE),
              if (is.na(hist_rate)) NA_real_ else 100 * mean(rate_pool <= hist_rate, na.rm = TRUE),
              100 * mean(p$severity <= s$severity, na.rm = TRUE),
              100 * mean(p$days <= s$days, na.rm = TRUE)),
      label = c(if (is.na(ctx_rate)) "No data" else fmt_pct(ctx_rate), fmt_pct(hist_rate),
                fmt_pct(s$severity), sprintf("%d days", s$days)))
  })

  output$drivers <- renderPlot({
    d <- driver_data()
    if (nrow(d) == 0) return(empty_plot("Select a store first"))
    d <- d %>% filter(!is.na(pct))
    if (nrow(d) == 0) return(empty_plot("No comparable inputs for this store"))
    ggplot(d, aes(pct, reorder(paste0(driver, " · ", label), pct))) +
      geom_col(fill = "#087e83", width = .55) +
      scale_x_continuous(limits = c(0, 100), breaks = c(0, 25, 50, 75, 100),
                         labels = function(v) paste0(v, "%")) +
      labs(x = "Percentile within current scope", y = NULL) +
      theme_cg_xy()
  })

  output$peers_note <- renderText({
    s <- store_row()
    if (is.null(s)) return("Peer comparison: select a store first.")
    sc <- scores_city()
    district_median <- median(sc$predicted_risk[sc$district == s$district], na.rm = TRUE)
    if (!is.finite(district_median) || !is.finite(s$predicted_risk)) {
      return("Peer comparison: no comparable scores in this district.")
    }
    sprintf("Peer comparison · store %.1f · district median %.1f · city median %.1f (frozen score, 0–100)",
            100 * s$predicted_risk, 100 * district_median,
            100 * median(sc$predicted_risk, na.rm = TRUE))
  })

  plan_candidates <- reactive({
    d <- opt; code <- city_code(input$city)
    if (identical(input$plan_mode, "snapshot")) return(d$snapshot %>% filter(city == code))
    req(input$plan_split, input$plan_date)
    d$history %>% filter(city == code, split == input$plan_split,
                         as.character(as_of) == as.character(input$plan_date))
  })

# K = floor(hours / 3); top K by score, ties broken by store_uid
  plan_selected <- reactive({
    q <- plan_candidates()
    k <- min(nrow(q), floor((input$plan_hours + 1e-10) / 3))
    if (k <= 0) return(q[0, ])
    q %>% arrange(desc(predicted_risk), store_uid) %>% head(n = k) %>%
      mutate(selection_rank = seq_len(n()), cumulative_hours = 3 * selection_rank)
  })

  plan_metrics <- reactive({
    q <- plan_candidates(); s <- plan_selected()
    list(selected = nrow(s),
         est_pos = sum(s$predicted_risk, na.rm = TRUE),
         districts = if (nrow(s)) n_distinct(s$district) else 0L,
         cand_districts = n_distinct(q$district))
  })

  output$plan_summary_visits <- renderText({
    fmt_n(plan_metrics()$selected)
  })
  output$plan_summary_pos <- renderText({
    sprintf("%.2f", plan_metrics()$est_pos)
  })
  output$plan_summary_note <- renderText({
    m <- plan_metrics()
    sprintf("%g h · districts covered %d/%d", input$plan_hours, m$districts, m$cand_districts)
  })

  observeEvent(list(input$plan_mode, input$city, input$plan_split), {
    if (!identical(input$plan_mode, "historical")) return()
    d <- opt; code <- city_code(input$city)
    sp <- input$plan_split
    if (is.null(sp) || !nzchar(sp)) sp <- "test"
    dates <- d$history %>%
      filter(city == code, split == sp) %>%
      pull(as_of) %>% unique() %>% sort()
    if (!length(dates)) return()
    updateSelectInput(session, "plan_date", choices = dates, selected = tail(dates, 1))
  }, ignoreNULL = FALSE)

  output$plan_frontier <- renderPlot({
    d <- opt; code <- city_code(input$city); h <- input$plan_hours
    snap <- identical(input$plan_mode, "snapshot")
    if (snap) {
      f <- d$tables$snapshot_frontier %>% filter(city == code)
      if (!nrow(f)) return(empty_plot("No budget frontier for this city"))
      f <- f %>% mutate(value = estimated_positive)
      ylab <- "Expected positives (sum of probabilities)"; xlab <- "Available inspection hours"
    } else {
      f <- d$tables$historical_frontier %>% filter(city == code, split == input$plan_split)
      if (!nrow(f)) return(empty_plot("No budget frontier for this replay set"))
      n_plans <- unique(f$plans_count)[1]
      f <- f %>% mutate(value = observed_positive)
      ylab <- sprintf("Cumulative observed positives (%d plans)", n_plans)
      xlab <- "Inspection hours per plan"
    }
    pt <- f %>% filter(budget_hours == h)
    if (!nrow(pt)) return(empty_plot("No record at this budget"))
    sub <- if (snap) sprintf("At %g hours: %.2f positives expected (single plan)", h, pt$value)
           else sprintf("At %g hours: %s cumulative over %d plans ≈ %.1f per plan",
                        h, fmt_n(pt$value), n_plans, pt$value / n_plans)
    ggplot(f, aes(budget_hours, value)) +
      geom_step(colour = "#087e83", linewidth = .8) +
      geom_vline(xintercept = h, linetype = 2, colour = "#c58d42") +
      geom_point(data = pt, aes(budget_hours, value), colour = "#a34f43", size = 2.6) +
      labs(x = xlab, y = ylab, subtitle = sub) + theme_cg_xy()
  })

  output$plan_districts <- renderPlot({
    q <- plan_candidates(); s <- plan_selected()
    if (identical(input$plan_mode, "historical") && identical(input$plan_dist_scope, "all")) {
      z <- opt$tables$historical_districts %>%
        filter(city == city_code(input$city), split == input$plan_split) %>%
        select(district, candidate, selected)
      if (!nrow(z)) return(empty_plot("No district split for this replay set"))
    } else {
      if (!nrow(q)) return(empty_plot("No candidates in current scope"))
      if (!nrow(s)) return(empty_plot("No visits at the current budget"))
      z <- q %>% count(district, name = "candidate") %>%
        left_join(s %>% count(district, name = "selected"), by = "district") %>%
        mutate(selected = ifelse(is.na(selected), 0, selected))
    }
    if (!sum(z$candidate, na.rm = TRUE)) return(empty_plot("No candidates in current scope"))
    z <- z %>% mutate(candidate_share = candidate / sum(candidate, na.rm = TRUE),
                      selected_share = if (sum(selected, na.rm = TRUE) > 0)
                        selected / sum(selected, na.rm = TRUE) else 0,
                      district = reorder(district_label(district), candidate_share)) %>%
      select(district, `Selected share` = selected_share, `Candidate share` = candidate_share) %>%
      pivot_longer(-district, names_to = "series", values_to = "share")
    ggplot(z, aes(share, district, fill = series)) +
      geom_col(position = "dodge", width = .7) +
      scale_x_continuous(labels = pct_lab) +
      scale_fill_manual(values = c("Selected share" = "#087e83", "Candidate share" = "#c9d6d2")) +
      labs(x = NULL, y = NULL) + theme_cg_xy()
  })

  plan_table_data <- reactive({
    s <- plan_selected()
    if (!nrow(s)) return(tibble())
    out <- s %>% transmute(Rank = selection_rank, Store = store_name,
                           District = district_label(district),
                           `Predicted risk` = round(100 * predicted_risk, 1),
                           `Last inspection` = format(last_known_inspection),
                           `Cumulative hours` = cumulative_hours)
    if (identical(input$plan_mode, "historical")) {
      lab <- opt$labels
      y <- lab$observed_target_y[match(s$event_id, lab$event_id)]
      out <- out %>% mutate(`Actual result` = ifelse(is.na(y), NA_character_,
                                                     ifelse(y == 1, "Positive", "Negative")),
                            .after = "Last inspection")
    }
    out
  })

  output$plan_table <- renderDT({
    out <- plan_table_data()
    if (!nrow(out)) {
      return(datatable(tibble(Note = "No visits at the current budget"),
                       rownames = FALSE, options = list(dom = "t")))
    }
    datatable(out, rownames = FALSE,
              options = list(dom = "t", paging = FALSE, searching = FALSE,
                             info = FALSE, scrollX = TRUE))
  })

  output$plan_monthly <- renderPlot({
    req(identical(input$plan_mode, "historical"))
    d <- opt; code <- city_code(input$city)
    z <- d$tables$historical_monthly %>% filter(city == code, split == input$plan_split) %>%
      mutate(month = as.Date(paste0(month, "-01")))
    if (!nrow(z)) return(empty_plot("No monthly data for this replay set"))
    s <- d$tables$historical_summary %>% filter(city == code, split == input$plan_split)
    ggplot(z, aes(month, observed_precision)) +
      geom_hline(yintercept = s$observed_precision, linetype = 2, colour = "#c58d42") +
      geom_line(colour = "#087e83", linewidth = .7) + geom_point(colour = "#087e83", size = 2) +
      scale_y_continuous(labels = pct_lab) + scale_x_date(date_labels = "%m") +
      labs(x = "Month (01 = January)", y = "Observed precision") + theme_cg_xy()
  })

  output$plan_replay_note <- renderText({
    req(identical(input$plan_mode, "historical"))
    d <- opt; code <- city_code(input$city)
    s <- d$tables$historical_summary %>% filter(city == code, split == input$plan_split)
    iv <- d$tables$historical_intervals %>% filter(city == code, split == input$plan_split)
    ci <- if (nrow(iv)) sprintf(" (95%% %.1f–%.1f%%)", 100 * iv$low95, 100 * iv$high95) else ""
    sprintf("%s replay, 36 hours fixed: %s plans · %s visits · %s observed positives · observed precision %.2f%%%s. Records ≠ distinct stores.",
            if (input$plan_split == "test") "Test" else "Validation",
            fmt_n(s$plans_count), fmt_n(s$selected_records), fmt_n(s$observed_positive),
            100 * s$observed_precision, ci)
  })

  ev <- reactive({
    if (length(evidence) == 0) return(NULL)
    evidence[[input$city]]
  })

  output$m1 <- renderValueBox({
    s <- scores %>% filter(city == input$city)
    valueBox(fmt_n(sum(s$predicted_risk >= 0.8, na.rm = TRUE)),
             "Stores scoring ≥80 · current snapshot", color = "teal")
  })

  output$m2 <- renderValueBox({
    e <- ev()
    if (is.null(e) || is.null(e$capture)) return(valueBox("—", "Top 5% capture", color = "aqua"))
    d <- e$capture
    v <- d$captured[which.min(abs(d$share - 0.05))]
    valueBox(fmt_pct(v), "Share of positives found in the top 5% of stores", color = "aqua")
  })

  output$m3 <- renderValueBox({
    e <- ev()
    if (is.null(e)) return(valueBox("—", "Top-decile calibration", color = "olive"))
    d <- e$calibration %>% filter(decile == 10)
    if (!nrow(d)) return(valueBox("—", "Top-decile calibration", color = "olive"))
    valueBox(fmt_pct(d$observed),
             sprintf("Top-decile observed rate · predicted %s", fmt_pct(d$predicted)),
             color = "olive")
  })

  output$score_survival <- renderPlot({
    s <- scores$predicted_risk[scores$city == input$city]
    if (!length(s)) return(empty_plot("No scored stores in this city"))
    grid <- seq(0, 1, length.out = 201)
    sh <- numeric(length(grid))
    for (i in seq_along(grid)) sh[i] <- mean(s >= grid[i], na.rm = TRUE)
    d <- tibble(score = 100 * grid, share = sh) %>% filter(share > 0)
    cuts <- quantile(s, c(.99, .95, .90), na.rm = TRUE)
    ggplot(d, aes(score, share)) +
      geom_step(colour = "#087e83", linewidth = .8) +
      geom_vline(xintercept = 100 * cuts, linetype = 2, colour = "#c58d42", alpha = .55) +
      scale_y_log10(labels = function(v) paste0(round(100 * v, 1), "%")) +
      labs(x = "Risk score (0–100)", y = "Share of stores scoring ≥ x (log scale)",
           subtitle = sprintf("Top 5%% cutoff %.1f (%s stores); Top 10%% cutoff %.1f (%s stores)",
                              100 * cuts[2], fmt_n(sum(s >= cuts[2])),
                              100 * cuts[3], fmt_n(sum(s >= cuts[3])))) +
      theme_cg_xy()
  })

  output$score_bands <- renderDT({
    d <- opt$tables$probability_distribution; code <- city_code(input$city)
    snap <- d %>% filter(city == code, dataset == "snapshot") %>%
      select(bin_id, probability_bin, stores = candidate_records)
    test <- d %>% filter(city == code, dataset == "test") %>%
      select(bin_id, test_n = candidate_records, observed_rate)
    if (!nrow(snap)) return(datatable(tibble(Note = "No score distribution table for this city"),
                                      rownames = FALSE, options = list(dom = "t")))
    z <- snap %>% left_join(test, by = "bin_id") %>% arrange(bin_id) %>%
      mutate(share = stores / sum(stores, na.rm = TRUE),
             pos_share = test_n * observed_rate / sum(test_n * observed_rate, na.rm = TRUE),
             observed = ifelse(is.na(observed_rate), "—", sprintf("%.1f%%", 100 * observed_rate))) %>%
      transmute(`Score band` = probability_bin, `Stores` = stores,
                `Share` = sprintf("%.1f%%", 100 * share), `Test positive rate` = observed,
                `Share of captured positives` = ifelse(is.na(pos_share), "—",
                                                       sprintf("%.1f%%", 100 * pos_share)))
    datatable(z, rownames = FALSE,
              options = list(dom = "t", paging = FALSE, searching = FALSE, info = FALSE))
  })

  output$capture_plot <- renderPlot({
    e <- ev()
    if (is.null(e) || is.null(e$capture)) return(empty_plot("No capture curve data"))
    d <- e$capture
    pt <- d %>% filter(share %in% c(.05, .10))
    ggplot(d, aes(share, captured)) +
      geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "#b1c4c5") +
      geom_line(colour = "#087e83", linewidth = .9) +
      geom_point(data = pt, colour = "#a34f43", size = 2.2) +
      geom_text(data = pt, aes(label = sprintf("%.1f%%", 100 * captured)),
                vjust = -0.9, size = 3, colour = "#a34f43") +
      geom_vline(xintercept = c(.05, .10), linetype = 3, colour = "#c58d42", alpha = .5) +
      scale_x_continuous(labels = pct_lab) + scale_y_continuous(labels = pct_lab) +
      labs(x = "Share of stores inspected by score", y = "Share of positives found") + theme_cg_xy()
  })

  output$evidence_note <- renderText({
    e <- ev()
    if (is.null(e)) return("No evidence data — run prep.R.")
    sprintf("Frozen test set · %s to %s · %s inspection records · prevalence %.1f%% · intervals from whole-month resampling (400 draws)",
            format(e$window[1], "%Y-%m"), format(e$window[2], "%Y-%m"),
            fmt_n(e$n_test), 100 * e$prevalence)
  })

  output$calibration_plot <- renderPlot({
    e <- ev()
    if (is.null(e)) return(empty_plot("No calibration data — run prep.R."))
    d <- e$calibration
    lim <- max(d$predicted, d$observed) * 1.08
    ggplot(d, aes(predicted, observed)) +
      geom_abline(slope = 1, intercept = 0, linetype = 2, colour = "#b1c4c5") +
      geom_line(colour = "#087e83", linewidth = .5) +
      geom_point(colour = "#087e83", size = 2.4) +
      scale_x_continuous(labels = pct_lab) + scale_y_continuous(labels = pct_lab) +
      coord_cartesian(xlim = c(0, lim), ylim = c(0, lim)) +
      labs(x = "Predicted risk (decile mean)", y = "Observed positive rate",
           subtitle = sprintf("Top decile: predicted %.1f%% / observed %.1f%%",
                              100 * d$predicted[d$decile == 10],
                              100 * d$observed[d$decile == 10])) + theme_cg_xy()
  })

  output$kpi1 <- renderValueBox({
    z <- current()
    valueBox(fmt_n(n_distinct(z$store_uid)),
             if (input$city == "Shenzhen") "Identities observed" else "Restaurant identities",
             color = "teal")
  })

  output$kpi2 <- renderValueBox({
    z <- current()
    n <- if (input$city == "Shenzhen") sum(z$result_valid %in% TRUE) else nrow(z)
    valueBox(fmt_n(n),
             if (input$city == "Shenzhen") "Valid inspection records" else "Cycle inspections",
             color = "aqua")
  })

  output$kpi3 <- renderValueBox({
    z <- current()
    if (input$city == "Shenzhen") {
      ok <- z$result_valid %in% TRUE
      den <- sum(ok); k <- sum(ok & z$key_items > 0, na.rm = TRUE)
      label <- "Key-item positive rate"
    } else {
      big <- z$inspection_type == "Cycle Inspection / Initial Inspection" & !is.na(z$score)
      den <- sum(big); k <- sum(big & z$score > 13, na.rm = TRUE)
      label <- "Initial score >13"
    }
    valueBox(fmt_pct(if (den > 0) k / den else NA),
             paste0(label, " (", fmt_n(k), "/", fmt_n(den), ")"), color = "olive")
  })

  output$kpi4 <- renderValueBox({
    z <- current()
    if (input$city == "Shenzhen") {
      s <- samples %>% filter(matched_uid %in% z$store_uid, is_adverse %in% TRUE,
                              publication_date >= input$dates[1], publication_date <= input$dates[2])
      g <- fact %>% filter(market == "Shenzhen", status == "Downgraded",
                           date >= input$dates[1], date <= input$dates[2]) %>%
        left_join(grade_links %>% filter(!is.na(matched_uid)) %>% select(grade_uid, matched_uid),
                  by = c("store_uid" = "grade_uid")) %>% filter(matched_uid %in% z$store_uid)
      s_ids <- unique(s$matched_uid); g_ids <- unique(g$matched_uid)
      valueBox(fmt_n(length(union(s_ids, g_ids))),
               sprintf("Stores with external alerts · adverse samples %s · Grade A downgrades %s · deduplicated",
                       fmt_n(length(s_ids)), fmt_n(length(g_ids))), color = "maroon")
    } else {
      valueBox(fmt_n(sum(chain_data()$relapsed, na.rm = TRUE)), "Repeat high-score events", color = "maroon")
    }
  })

  output$map <- renderLeaflet({
    district_leaflet(citywide(), maps[[input$city]], input$city, input$district)
  })

  observeEvent(input$map_shape_click, {
    id <- input$map_shape_click$id
    if (length(id) && id %in% maps[[input$city]]$district) {
      updateSelectInput(session, "district", selected = id)
    }
  })

  output$district_comparison <- renderPlot({
    bars_by(citywide(), "district", input$city, input$district)
  })

  output$trend <- renderPlot({
    trend_by(current(), input$city)
  })

  chain_data <- reactive({
    z <- chains %>%
      filter(initial_date >= input$dates[1], next_initial_date <= input$dates[2])
    if (input$city == "New York") z <- filter(z, store_uid %in% current()$store_uid)
    z
  })

  output$severity <- renderPlot({
    z <- current()
    if (input$city == "Shenzhen") {
      if (nrow(z) == 0) return(empty_plot())
      keep <- c("Missing / partial result", "Inconsistent counts", "Valid counts")
      d <- z %>%
        mutate(quality = ifelse(result_quality %in% keep, as.character(result_quality),
                                "Missing / partial result"),
               group = ifelse(!result_valid, quality,
                              ifelse(key_items > 0, "At least one key item",
                                     ifelse(nonconforming_total > 0, "General items only", "No violations")))) %>%
        count(group)
      ggplot(d, aes(n, reorder(group, n))) + geom_col(fill = "#087e83") + theme_cg()
    } else {
      d <- z %>% filter(!is.na(score), score <= 45) %>%
        mutate(stage = ifelse(inspection_type == "Cycle Inspection / Initial Inspection",
                              "Initial", "Recheck")) %>% count(stage, score)
      if (nrow(d) == 0) return(empty_plot("No records between 0 and 45"))
      ggplot(d, aes(score, n, fill = stage)) +
        geom_col(position = "dodge", width = .8) +
        geom_vline(xintercept = 13.5, colour = "#b9614f", linetype = 2) +
        scale_fill_manual(values = c("Initial" = "#087e83", "Recheck" = "#b6d0c6")) + theme_cg()
    }
  })

  output$change <- renderPlot({
    if (input$city == "Shenzhen") {
      z <- fact %>% filter(market == "Shenzhen",
                           date >= input$dates[1], date <= input$dates[2])
      if (input$district != "All") z <- filter(z, district == input$district)
      if (input$sector != "All") {
        links <- grade_links %>% filter(matched_uid %in% current()$store_uid)
        z <- filter(z, store_uid %in% links$grade_uid)
      }
      d <- z %>% count(batch, status) %>%
        mutate(status = recode(status, `Grade A listed` = "Grade A list",
                               Downgraded = "Downgraded", `Closed / relocated` = "Closed / relocated",
                               Renamed = "Renamed", .default = status),
               kind = ifelse(status == "Grade A list", "List entries", "Announced changes"))
      if (nrow(d) == 0) return(empty_plot("No Grade A records in current scope"))
      ggplot(d, aes(batch, n, fill = status)) +
        geom_col(position = "dodge") + facet_wrap(~ kind, ncol = 1, scales = "free_y") +
        scale_fill_manual(values = c("Grade A list" = "#087e83", "Downgraded" = "#be5b4c",
                                     "Closed / relocated" = "#c58d42", "Renamed" = "#75aa97")) +
        theme_cg()
    } else {
      flow_plot(chain_data())
    }
  })

  output$change_title <- renderText({
    if (input$city == "Shenzhen") "Grade A list changes (listed / downgraded / closed / renamed)" else "Initial → recheck → next initial chain"
  })

  output$change_note <- renderText({
    if (input$city == "Shenzhen") {
      paste(audit$grade_linked, "/", audit$grade_identities,
            "Grade A list entries are exactly linked to routine inspection identities; the list itself is a separate selection.")
    } else {
      z <- chain_data()
      if (nrow(z) == 0) "No usable follow-up chain in this window." else
        paste0("Median observed follow-up days: ", round(median(z$followup_days)), " days. A restaurant may appear in several chains.")
    }
  })

  sample_records <- reactive({
    z <- samples %>% filter(publication_date >= input$dates[1], publication_date <= input$dates[2])
    if (input$sector != "All") z <- filter(z, matched_sector == input$sector, !is.na(matched_uid))
    if (input$district != "All") z <- filter(z, matched_district == input$district)
    if (identical(input$sample_result, "adverse")) z <- filter(z, is_adverse %in% TRUE)
    if (identical(input$sample_result, "qualified")) z <- filter(z, is_adverse %in% FALSE)
    arrange(z, desc(is_adverse), desc(publication_date))
  })

  output$sampling_summary <- renderText({
    z <- sample_records()
    paste(fmt_n(nrow(z)), "product samples ·",
          sum(z$is_adverse, na.rm = TRUE), "adverse ·",
          fmt_n(n_distinct(z$matched_uid, na.rm = TRUE)), "linked identities")
  })

  output$sampling_table <- renderDT({
    z <- sample_records()
    if (nrow(z) == 0) {
      return(datatable(tibble(Note = "No samples in current scope; choose a window covering May or July 2025."),
                       rownames = FALSE, options = list(dom = "t")))
    }
    z %>%
      transmute(`Operator` = operator_name,
                `Product / result` = paste0(product, " · ", result_text),
                `Link method` = link_label(link_method),
                `Publication date` = as.character(publication_date)) %>%
      datatable(options = list(pageLength = 8, scrollX = TRUE, dom = "tp"), rownames = FALSE)
  })

}

shinyApp(ui = ui, server = server)
