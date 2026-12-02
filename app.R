# California Freshwater HAB Data Explorer
# Sources: data.ca.gov FHAB open data (reports, cases, advisories) + the FHAB Database
# Modernized provisional JSON API (lab chemistry). See R/data.R for the data layer.

library(shiny)
library(bslib)
library(dplyr)
library(plotly)
library(leaflet)
library(DT)

if (!exists("load_fhab")) source(file.path("R", "data.R"))

fhab <- load_fhab()
reports_all   <- fhab$portal$reports
cases_all     <- fhab$portal$cases
responses_all <- fhab$portal$responses
presults_all  <- fhab$portal$results
lab_all       <- fhab$lab$lab

# ---------- presentation constants ----------

INK <- "#0b0b0b"; INK2 <- "#52514e"; GRID <- "#e8e7e3"; BLUE <- "#2a78d6"
LEVEL_COL <- c("Danger" = "#d03b3b", "Warning" = "#ec835a", "Caution" = "#fab219",
               "Other notice" = "#2a78d6", "None / not recorded" = "#b5b4ad")
TIER_COL <- c("Danger" = "#d03b3b", "Warning" = "#ec835a", "Caution" = "#fab219",
              "Non-detect" = "#0ca30c")
NO_TIER_COL <- "#b5b4ad"

YEARS <- range(c(reports_all$year, lab_all$year), na.rm = TRUE)
YEARS[1] <- max(YEARS[1], 2016L)
REGIONS  <- sort(unique(na.omit(c(reports_all$region, lab_all$region))))
COUNTIES <- sort(unique(na.omit(c(reports_all$county, lab_all$county))))
WATERBODIES <- names(sort(table(reports_all$waterbody), decreasing = TRUE))

fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
short_region <- function(x) sub("^Region ", "R", x)
src_note <- function(x) {
  sprintf("%s %s", if (isTRUE(x$live)) "live," else "bundled snapshot,", format(x$as_of, "%b %d, %Y"))
}

base_layout <- function(p, ...) {
  p %>%
    layout(font = list(family = "system-ui, -apple-system, 'Segoe UI', sans-serif",
                       size = 12, color = INK2),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           margin = list(l = 10, r = 10, t = 10, b = 10),
           hoverlabel = list(bgcolor = "white", bordercolor = GRID,
                             font = list(color = INK, size = 12)),
           ...) %>%
    config(displayModeBar = FALSE)
}
ax <- function(title = "", ...) {
  list(title = list(text = title, font = list(size = 12, color = INK2)),
       gridcolor = GRID, zerolinecolor = GRID, linecolor = GRID,
       tickfont = list(color = INK2), automargin = TRUE, ...)
}
empty_plot <- function(msg = "No records match the current filters") {
  plot_ly(type = "scatter", mode = "markers") %>%
    base_layout(xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
                annotations = list(list(text = msg, showarrow = FALSE,
                                        font = list(size = 13, color = INK2))))
}
# One horizontal bar per category, single hue, longest on top.
hbar <- function(d, label, n, hover_noun) {
  d <- d[order(d[[n]]), ]
  plot_ly(d, y = factor(d[[label]], levels = d[[label]]), x = d[[n]], type = "bar",
          orientation = "h", marker = list(color = BLUE),
          hovertemplate = paste0("%{y}<br><b>%{x:,}</b> ", hover_noun, "<extra></extra>")) %>%
    base_layout(xaxis = ax(), yaxis = ax(ticksuffix = "  "), bargap = 0.35)
}

# ---------- UI ----------

stat <- function(title, id) value_box(title = title, value = textOutput(id, inline = TRUE))
chart_card <- function(title, id, sub = NULL, height = 320, ...) {
  card(full_screen = TRUE,
       card_header(title, if (!is.null(sub)) div(class = "small text-muted fw-normal", sub), ...),
       plotlyOutput(id, height = height))
}

ui <- page_navbar(
  title = "California Freshwater HAB Data Explorer",
  id = "nav",
  theme = bs_theme(version = 5, primary = "#1c5cab", "font-size-base" = "0.92rem"),
  fillable = "Map",
  header = tags$head(tags$style(HTML("
    .bslib-value-box .value-box-value { font-size: 1.7rem; }
    .bslib-value-box .value-box-title { font-size: .85rem; }
    .source-note { font-size: .75rem; color: #52514e; line-height: 1.35; }
    .leaflet-container { background: #f4f4f1; }
  "))),
  sidebar = sidebar(
    width = 285, title = "Filters",
    sliderInput("years", "Years", min = YEARS[1], max = YEARS[2], value = YEARS,
                step = 1, sep = "", ticks = FALSE),
    selectizeInput("region", "Regional Water Board", REGIONS, multiple = TRUE,
                   options = list(placeholder = "All regions")),
    selectizeInput("county", "County", COUNTIES, multiple = TRUE,
                   options = list(placeholder = "All counties")),
    selectizeInput("waterbody", "Water body", choices = NULL, multiple = TRUE,
                   options = list(placeholder = "All water bodies")),
    checkboxGroupInput("level", "Advisory level (reports)", ADVISORY_LEVELS,
                       selected = ADVISORY_LEVELS),
    actionLink("reset", "Reset filters"),
    hr(),
    div(class = "source-note",
        tags$b("Reports & advisories: "), "data.ca.gov, ", src_note(fhab$portal), tags$br(),
        tags$b("Lab results: "), "FHAB API (provisional), ", src_note(fhab$lab))
  ),

  nav_panel("Overview",
    layout_columns(fill = FALSE, col_widths = c(3, 3, 3, 3),
      stat("Bloom reports", "n_reports"),
      stat("Water bodies reported", "n_wb"),
      stat("Reports with a Danger or Warning advisory", "n_severe"),
      stat("Lab results", "n_lab")),
    layout_columns(col_widths = c(7, 5),
      chart_card("Bloom reports by year", "by_year",
                 "Coloured by the most recent advisory recommended for each report"),
      chart_card("When blooms are reported", "by_month",
                 "Reports by month of observation, all selected years")),
    layout_columns(col_widths = c(7, 5),
      chart_card("Most-reported water bodies", "top_wb", height = 380),
      chart_card("Reports by Regional Water Board", "by_region", height = 380))
  ),

  nav_panel("Map",
    card(full_screen = TRUE,
         card_header("Bloom reports and lab stations",
                     div(class = "small text-muted fw-normal",
                         "Small dots: bloom reports, coloured by advisory. ",
                         "Ringed dots: lab stations, coloured by highest cyanotoxin tier. ",
                         "Use the layer control to show either one.")),
         leafletOutput("map", height = "100%"))
  ),

  nav_panel("Lab results",
    layout_columns(fill = FALSE, col_widths = c(4, 4, 4),
      stat("Lab results", "n_lab2"),
      stat("Stations sampled", "n_stations"),
      stat("Toxin water results at Caution or above", "n_tox")),
    layout_columns(col_widths = c(5, 7),
      chart_card("Cyanotoxin water results by trigger tier", "tox_tiers",
                 "Each result compared with California's recreational trigger levels"),
      card(full_screen = TRUE,
           card_header("Results over time",
                       div(class = "small text-muted fw-normal",
                           "Log scale. Hollow points are non-detects, drawn at the reporting limit.")),
           selectInput("analyte", NULL, choices = NULL, width = "100%"),
           plotlyOutput("lab_ts", height = 330))),
    chart_card("Detections by analyte", "detect_by_analyte",
               "All lab methods: toxins, toxin genes (qPCR), pigments, nutrients, microscopy",
               height = 420)
  ),

  nav_panel("Data",
    card(fill = FALSE,
      card_header(
        div(class = "d-flex flex-wrap gap-3 align-items-end",
            selectInput("dataset", "Dataset", width = "340px", choices = c(
              "Bloom reports (data.ca.gov)" = "reports",
              "Cases (data.ca.gov)" = "cases",
              "Advisory responses (data.ca.gov)" = "responses",
              "Field & lab results (data.ca.gov)" = "presults",
              "Lab chemistry (FHAB API, provisional)" = "lab")),
            div(class = "mb-3", downloadButton("download", "Download filtered CSV",
                                               class = "btn-outline-primary btn-sm")))),
      DTOutput("table", fill = FALSE))
  ),

  nav_panel("About",
    card(max_height = "100%", markdown(sprintf("
### What this is

An explorer for **open** freshwater harmful algal bloom (FHAB) data in California.
Everything shown is public; filters on the left apply to every tab.

### Sources

| | Source | Status |
|---|---|---|
| Bloom reports, cases, advisory responses | [data.ca.gov: Surface Water - Freshwater Harmful Algal Blooms](%s) | Official staff-reviewed release (%s) |
| Lab chemistry (cyanotoxins, qPCR toxin genes, pigments, nutrients, microscopy) | [FHAB Database Modernized open-data API](%s/api/open/index.json) | **Provisional**: reflects the live database and may change as results are reviewed (%s) |

Both are fetched when the app starts. If a source can't be reached, the app falls back to a
snapshot bundled with it, and the sidebar says so.

### Reading the lab tiers

Cyanotoxin results in water (ug/L) are compared with California's recreational trigger levels:

| Toxin | Caution | Warning | Danger |
|---|---|---|---|
| Microcystins | 0.8 | 6 | 20 |
| Anatoxin-a | any detection | 20 | 90 |
| Cylindrospermopsin | 1 | 4 | 17 |
| Saxitoxin | any detection | - | - |

A tier here describes a single lab result. It is **not** a posted advisory: advisories are
issued by water body managers and are shown from the data.ca.gov files.

### Things to know

- A bloom report is coloured by the *most recent* advisory recommended for it.
- Many reports carry an early-January observation date (for example 64 on Jan 1, 2023), which
  looks like batch entry rather than winter blooms. Read the January bar with that in mind.
- About 40%% of lab results come from stations that have not been geocoded yet. They appear in
  charts and tables but not on the map, and they drop out when a region or county is selected.
- The water body filter matches report names exactly; for lab results it matches station and
  watershed names that contain the selected name.
- Veterinary results and reporter contact details are never part of either source.
- Not for deciding whether it is safe to swim. Check current advisories on the
  [California HABs Portal](https://mywaterquality.ca.gov/habs/).
", PORTAL_URL, src_note(fhab$portal), API_BASE, src_note(fhab$lab))))
  )
)

# ---------- server ----------

server <- function(input, output, session) {
  updateSelectizeInput(session, "waterbody", choices = WATERBODIES, server = TRUE)

  observeEvent(input$reset, {
    updateSliderInput(session, "years", value = YEARS)
    updateSelectizeInput(session, "region", selected = character(0))
    updateSelectizeInput(session, "county", selected = character(0))
    updateSelectizeInput(session, "waterbody", choices = WATERBODIES, selected = character(0),
                         server = TRUE)
    updateCheckboxGroupInput(session, "level", selected = ADVISORY_LEVELS)
  })

  # Records with an unusable date stay in only while the full year range is selected.
  in_years <- function(y) {
    full <- input$years[1] <= YEARS[1] && input$years[2] >= YEARS[2]
    (!is.na(y) & y >= input$years[1] & y <= input$years[2]) | (is.na(y) & full)
  }
  in_set <- function(x, sel) if (length(sel)) x %in% sel else rep(TRUE, length(x))
  place <- function(d) in_set(d$region, input$region) & in_set(d$county, input$county)

  reports <- reactive({
    d <- reports_all
    d[in_years(d$year) & place(d) & in_set(d$waterbody, input$waterbody) &
        d$level %in% input$level, ]
  })
  responses <- reactive({
    d <- responses_all
    d[in_years(d$year) & place(d) & in_set(d$waterbody, input$waterbody) &
        d$level %in% input$level, ]
  })
  cases <- reactive({
    d <- cases_all
    d[in_years(d$year) & place(d) & in_set(d$waterbody, input$waterbody), ]
  })
  presults <- reactive({
    d <- presults_all
    d[place(d) & in_set(d$waterbody, input$waterbody), ]
  })
  lab <- reactive({
    d <- lab_all
    keep <- in_years(d$year) & place(d)
    if (length(input$waterbody)) {
      hay <- tolower(paste(d$station, d$station_name, d$watershed))
      hit <- Reduce(`|`, lapply(tolower(input$waterbody), function(w) grepl(w, hay, fixed = TRUE)))
      keep <- keep & hit
    }
    d[keep, ]
  })

  # ----- overview -----
  output$n_reports <- renderText(fmt_n(nrow(reports())))
  output$n_wb      <- renderText(fmt_n(n_distinct(reports()$waterbody)))
  output$n_severe  <- renderText({
    d <- reports(); n <- sum(d$level %in% c("Danger", "Warning"))
    if (!nrow(d)) "0" else sprintf("%s (%.0f%%)", fmt_n(n), 100 * n / nrow(d))
  })
  output$n_lab <- output$n_lab2 <- renderText(fmt_n(nrow(lab())))

  output$by_year <- renderPlotly({
    d <- reports() %>% filter(!is.na(year)) %>% count(year, level)
    if (!nrow(d)) return(empty_plot())
    p <- plot_ly()
    for (lv in rev(ADVISORY_LEVELS)) {            # stack worst on top
      s <- d[d$level == lv, ]
      if (!nrow(s)) next
      p <- add_bars(p, x = s$year, y = s$n, name = lv, legendrank = match(lv, ADVISORY_LEVELS),
                    marker = list(color = LEVEL_COL[[lv]], line = list(color = "white", width = 1.5)),
                    hovertemplate = paste0("%{x} - ", lv, "<br><b>%{y:,}</b> reports<extra></extra>"))
    }
    base_layout(p, barmode = "stack", bargap = 0.3,
                xaxis = ax(dtick = 1, tickformat = "d"), yaxis = ax("Reports"),
                legend = list(orientation = "h", y = 1.14, x = 0, traceorder = "reversed",
                              font = list(color = INK2)))
  })

  output$by_month <- renderPlotly({
    d <- reports() %>% filter(!is.na(month)) %>% count(month)
    if (!nrow(d)) return(empty_plot())
    d <- merge(data.frame(month = 1:12), d, all.x = TRUE); d$n[is.na(d$n)] <- 0
    plot_ly(d, x = factor(month.abb[d$month], levels = month.abb), y = ~n, type = "bar",
            marker = list(color = BLUE),
            hovertemplate = "%{x}<br><b>%{y:,}</b> reports<extra></extra>") %>%
      base_layout(xaxis = ax(), yaxis = ax("Reports"), bargap = 0.3)
  })

  output$top_wb <- renderPlotly({
    d <- reports() %>% count(waterbody, sort = TRUE) %>% head(15)
    if (!nrow(d)) return(empty_plot())
    hbar(d, "waterbody", "n", "reports")
  })

  output$by_region <- renderPlotly({
    d <- reports() %>% filter(!is.na(region)) %>% count(region) %>%
      mutate(region = short_region(region))
    if (!nrow(d)) return(empty_plot())
    hbar(d, "region", "n", "reports")
  })

  # ----- map -----
  stations <- reactive({
    lab() %>% filter(!is.na(lat)) %>%
      group_by(station, lat, lon) %>%
      summarise(
        name = first(na.omit(c(station_name, station))),
        n = n(), from = min(sample_date, na.rm = TRUE), to = max(sample_date, na.rm = TRUE),
        tier = { t <- na.omit(tier); if (length(t)) TIER_LEVELS[min(match(t, TIER_LEVELS))] else NA_character_ },
        analytes = paste(head(unique(analyte), 6), collapse = ", "),
        .groups = "drop")
  })

  output$map <- renderLeaflet({
    r <- reports() %>% filter(!is.na(lat)) %>% arrange(desc(as.integer(level)))  # worst drawn last
    s <- stations()
    m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
      addProviderTiles(providers$Esri.WorldGrayCanvas)
    if (nrow(r)) {
      m <- addCircleMarkers(m, data = r, lng = ~lon, lat = ~lat, group = "Bloom reports",
        radius = 5, stroke = TRUE, color = "white", weight = 1,
        fillColor = unname(LEVEL_COL[as.character(r$level)]), fillOpacity = 0.9,
        popup = sprintf(
          "<b>%s</b><br>%s<br>%s County<br>Observed %s<br>Advisory: <b>%s</b><br><span style='color:#52514e'>Report %s</span>",
          htmltools::htmlEscape(r$waterbody),
          htmltools::htmlEscape(ifelse(is.na(r$landmark), "", r$landmark)),
          ifelse(is.na(r$county), "Unknown", r$county), format(r$obs_date, "%b %d, %Y"),
          ifelse(is.na(r$advisory), "not recorded", r$advisory), r$report_id))
    }
    if (nrow(s)) {
      s <- s[order(match(s$tier, rev(TIER_LEVELS)), na.last = FALSE), ]
      m <- addCircleMarkers(m, data = s, lng = ~lon, lat = ~lat, group = "Lab stations",
        radius = 6, stroke = TRUE, color = INK, weight = 1.5, opacity = 1,
        fillColor = ifelse(is.na(s$tier), NO_TIER_COL, unname(TIER_COL[s$tier])), fillOpacity = 0.95,
        popup = sprintf(
          "<b>%s</b> <span style='color:#52514e'>lab station</span><br>%s results, %s to %s<br>Highest toxin tier: <b>%s</b><br><span style='color:#52514e'>%s</span>",
          htmltools::htmlEscape(s$name), fmt_n(s$n), format(s$from, "%b %Y"), format(s$to, "%b %Y"),
          ifelse(is.na(s$tier), "no toxin water result", s$tier), htmltools::htmlEscape(s$analytes)))
    }
    pts <- rbind(r[, c("lat", "lon")], as.data.frame(s[, c("lat", "lon")]))
    if (nrow(pts)) {
      m <- fitBounds(m, min(pts$lon), min(pts$lat), max(pts$lon), max(pts$lat),
                     options = list(maxZoom = 12, padding = c(20, 20)))
    } else {
      m <- setView(m, -119.4, 37.2, zoom = 6)
    }
    m %>%
      addLayersControl(overlayGroups = c("Bloom reports", "Lab stations"),
                       options = layersControlOptions(collapsed = FALSE)) %>%
      addLegend("bottomright", title = "Advisory / toxin tier", opacity = 1,
                colors = c(LEVEL_COL[c("Danger", "Warning", "Caution")], TIER_COL[["Non-detect"]],
                           LEVEL_COL[["Other notice"]], NO_TIER_COL),
                labels = c("Danger", "Warning", "Caution", "Non-detect (lab)",
                           "Other notice (report)", "None / no toxin result"))
  })

  # ----- lab -----
  output$n_stations <- renderText(fmt_n(n_distinct(lab()$station)))
  output$n_tox <- renderText({
    t <- na.omit(lab()$tier); n <- sum(t != "Non-detect")
    if (!length(t)) "0" else sprintf("%s of %s (%.0f%%)", fmt_n(n), fmt_n(length(t)), 100 * n / length(t))
  })

  output$tox_tiers <- renderPlotly({
    d <- lab() %>% filter(!is.na(tier)) %>% count(analyte, tier)
    if (!nrow(d)) return(empty_plot("No cyanotoxin water results match the current filters"))
    tot <- tapply(d$n, d$analyte, sum)
    p <- plot_ly()
    for (tr in rev(TIER_LEVELS)) {
      s <- d[d$tier == tr, ]
      if (!nrow(s)) next
      p <- add_bars(p, y = factor(s$analyte, levels = rev(TOXINS)), x = s$n, name = tr,
                    orientation = "h", legendrank = match(tr, TIER_LEVELS),
                    customdata = 100 * s$n / tot[s$analyte],
                    marker = list(color = TIER_COL[[tr]], line = list(color = "white", width = 1.5)),
                    hovertemplate = paste0("%{y} - ", tr,
                                           "<br><b>%{x:,}</b> results (%{customdata:.0f}%)<extra></extra>"))
    }
    base_layout(p, barmode = "stack", bargap = 0.4,
                xaxis = ax("Water results"), yaxis = ax(ticksuffix = "  "),
                legend = list(orientation = "h", y = 1.14, x = 0, traceorder = "normal",
                              font = list(color = INK2)))
  })

  analyte_choices <- reactive({
    d <- lab() %>% filter(!is.na(value), !is.na(unit), !is.na(sample_date)) %>%
      count(analyte, unit, sort = TRUE) %>% filter(n >= 3)
    if (!nrow(d)) return(character(0))
    d <- d[order(-(d$analyte %in% TOXINS & d$unit == "ug/L"), -d$n), ]
    setNames(paste(d$analyte, d$unit, sep = "|"), sprintf("%s (%s)", d$analyte, d$unit))
  })
  observe({
    ch <- analyte_choices()
    keep <- isolate(input$analyte)
    updateSelectInput(session, "analyte", choices = ch,
                      selected = if (!is.null(keep) && keep %in% ch) keep else ch[1])
  })

  output$lab_ts <- renderPlotly({
    req(input$analyte)
    key <- strsplit(input$analyte, "|", fixed = TRUE)[[1]]
    d <- lab() %>% filter(analyte == key[1], unit %in% key[2], !is.na(sample_date),
                          status != "No result")
    pos <- d %>% filter(status == "Detected", !is.na(value), value > 0)
    if (!nrow(pos)) return(empty_plot("No quantified results for this analyte"))
    floor_v <- min(pos$value) / 2
    nd <- d %>% filter(status == "Non-detect") %>%
      mutate(y = ifelse(!is.na(rl) & rl > 0, rl, floor_v))
    tip <- function(x, val) sprintf("<b>%s</b><br>%s<br>%s", htmltools::htmlEscape(x$station),
                                    format(x$sample_date, "%b %d, %Y"), val)
    p <- plot_ly()
    if (nrow(nd)) {
      p <- add_markers(p, data = nd, x = ~sample_date, y = ~y, name = "Non-detect",
                       marker = list(symbol = "circle-open", size = 7, color = "#8a8983",
                                     line = list(width = 1.5)),
                       text = tip(nd, "Non-detect"), hoverinfo = "text")
    }
    tiered <- any(!is.na(pos$tier))
    groups <- if (tiered) intersect(rev(TIER_LEVELS), unique(pos$tier)) else "Detected"
    for (g in groups) {
      s <- if (tiered) pos[pos$tier %in% g, ] else pos
      col <- if (tiered) TIER_COL[[g]] else BLUE
      p <- add_markers(p, data = s, x = ~sample_date, y = ~value,
                       name = if (g == "Non-detect") "Detected, below Caution" else g,
                       marker = list(size = 8, color = col, line = list(color = "white", width = 1)),
                       text = tip(s, sprintf("<b>%s</b> %s", signif(s$value, 3), key[2])),
                       hoverinfo = "text")
    }
    shapes <- list(); notes <- list()
    trig <- if (tiered) TRIGGERS[[key[1]]] else NULL
    for (nm in names(trig)[!is.na(trig)]) {
      shapes[[length(shapes) + 1]] <- list(type = "line", xref = "paper", x0 = 0, x1 = 1,
        y0 = trig[[nm]], y1 = trig[[nm]],
        line = list(color = TIER_COL[[tools::toTitleCase(nm)]], width = 1.5, dash = "dash"))
      notes[[length(notes) + 1]] <- list(xref = "paper", x = 1, xanchor = "right",
        y = log10(trig[[nm]]), yanchor = "bottom", showarrow = FALSE,
        text = sprintf("%s %s", tools::toTitleCase(nm), trig[[nm]]),
        font = list(size = 11, color = INK2))
    }
    base_layout(p, xaxis = ax(), yaxis = ax(key[2], type = "log"),
                shapes = shapes, annotations = notes,
                legend = list(orientation = "h", y = 1.12, x = 0, font = list(color = INK2)))
  })

  output$detect_by_analyte <- renderPlotly({
    d <- lab() %>% filter(status != "No result") %>% count(analyte, status)
    if (!nrow(d)) return(empty_plot())
    tot <- sort(tapply(d$n, d$analyte, sum), decreasing = TRUE)
    tot <- head(tot, 18)
    d <- d[d$analyte %in% names(tot), ]
    cols <- c("Detected" = BLUE, "Non-detect" = "#cfcec8")
    p <- plot_ly()
    for (st in c("Detected", "Non-detect")) {
      s <- d[d$status == st, ]
      if (!nrow(s)) next
      p <- add_bars(p, y = factor(s$analyte, levels = rev(names(tot))), x = s$n, name = st,
                    orientation = "h", customdata = 100 * s$n / tot[s$analyte],
                    marker = list(color = cols[[st]], line = list(color = "white", width = 1.5)),
                    hovertemplate = paste0("%{y} - ", st,
                                           "<br><b>%{x:,}</b> results (%{customdata:.0f}%)<extra></extra>"))
    }
    base_layout(p, barmode = "stack", bargap = 0.35,
                xaxis = ax("Results"), yaxis = ax(ticksuffix = "  "),
                legend = list(orientation = "h", y = 1.08, x = 0, traceorder = "normal",
                              font = list(color = INK2)))
  })

  # ----- data -----
  table_data <- reactive({
    d <- switch(input$dataset,
      reports = reports() %>% select(-month),
      cases = cases(), responses = responses(), presults = presults(), lab = lab())
    d %>% mutate(across(where(is.factor), as.character))
  })
  output$table <- renderDT({
    datatable(table_data(), rownames = FALSE, filter = "top", class = "compact stripe hover",
              options = list(pageLength = 25, scrollX = TRUE, dom = "frtip"))
  }, server = TRUE)
  output$download <- downloadHandler(
    filename = function() sprintf("fhab_%s_%s.csv", input$dataset, Sys.Date()),
    content = function(file) write.csv(table_data(), file, row.names = FALSE, na = "")
  )
}

shinyApp(ui, server)
