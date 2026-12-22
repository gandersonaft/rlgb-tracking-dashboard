# RLGB radio tracking dashboard. Data come from data/rlgb.rds, rebuilt by build_data.R each time a station reports.
library(shiny); library(bslib); library(dplyr); library(ggplot2); library(plotly); library(DT); library(tidyr); library(leaflet)

d <- readRDS("data/rlgb.rds")
stn_cols <- c("RLGB-1" = "#1b9e77", "RLGB-2" = "#d95f02", "RLGB-3" = "#7570b3", "Mobile" = "#e7298a")
if (is.null(d$mtrack)) d$mtrack <- tibble(session = character(), t = as.POSIXct(character()), lat = numeric(), lon = numeric())
if (!"lat" %in% names(d$events)) d$events <- d$events |> mutate(lat = NA_real_, lon = NA_real_)
st_levels <- c("Heard at a station", "Mobile only", "Never heard")

fish <- d$rel |>
  mutate(fish = sprintf("T%02d", tag)) |>
  left_join(d$events |> group_by(tag) |>
              summarise(events = n(), bursts = sum(bursts_decoded), first_seen = min(start_utc), last_seen = max(start_utc),
                        stations = paste(sort(unique(station)), collapse = ", "), best_db = max(sig_max_db, na.rm = TRUE),
                        at_station = any(station != "Mobile")),
            by = "tag") |>
  mutate(status = case_when(at_station %in% TRUE ~ "Heard at a station",
                            !is.na(events) | handheld ~ "Mobile only",   # mobile receiver, incl. early handheld records in the release log
                            TRUE ~ "Never heard"),
         status = factor(status, st_levels)) |>
  arrange(tag)

ev_days <- range(as.Date(d$events$start_utc))
days_all <- seq(ev_days[1], max(ev_days), by = 'day')
latest <- d$power |> group_by(station) |> slice_max(hour_utc, n = 1, with_ties = FALSE) |> ungroup()

# Station alerts: a station that has stopped reporting, or a resting battery voltage that disagrees with the charge estimate.
# (The estimate is worked out from charge counting and can drift; a LiFePO4 battery at rest on 12.9 V or less is low whatever it says.)
built <- as.POSIXct(sub(" UTC$", "", d$built_utc), tz = "UTC")
rested <- d$power |> filter(pv_w_mean == 0, abs(charge_a_mean) < 0.5) |>
  group_by(station) |> slice_max(hour_utc, n = 1, with_ties = FALSE) |> ungroup()
alerts <- bind_rows(
  d$status |> mutate(hrs = as.numeric(difftime(built, as.POSIXct(reported_utc, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), units = "hours"))) |>
    filter(hrs > 30) |>
    transmute(station, text = sprintf("No report for %.0f hours (last report %s UTC).", hrs, sub("Z$", "", sub("T", " ", reported_utc)))),
  rested |> filter(batt_v_mean < 12.6) |>
    transmute(station, text = sprintf("Battery nearly empty: %.2f V at rest (%s UTC).", batt_v_mean, format(hour_utc, "%d %b %H:%M"))),
  rested |> filter(batt_v_mean >= 12.6, batt_v_mean < 12.9, soc_est_pct_end >= 40) |>
    transmute(station, text = sprintf("Voltage at rest is %.2f V, which is low for a charge estimate of %.0f%%; the estimate may be too high (%s UTC).",
                                      batt_v_mean, soc_est_pct_end, format(hour_utc, "%d %b %H:%M")))) |>
  arrange(station)
alert_ui <- if (nrow(alerts) == 0) div(class = "alert alert-success", "No station alerts.") else
  tagList(lapply(seq_len(nrow(alerts)), function(i) div(class = "alert alert-danger", strong(alerts$station[i]), " ", alerts$text[i])))

# 14-day forecast (built by solar_forecast.R into data/rlgb.rds); the app only reads it. NULL when the weather fetch failed.
fc <- d$forecast
fc_ok <- is.list(fc) && is.data.frame(fc$daily) && nrow(fc$daily) > 0 && is.data.frame(fc$summary) && is.data.frame(fc$calibration)
fc_na <- card(card_header("Battery charge and solar forecast"),
              p(class = "text-muted", "The 14-day weather forecast is not available for this update; it returns with the next update."))
fc_note <- paste("Forecast from Open-Meteo (tilted irradiance and the ECMWF 51-member ensemble), calibrated on each station's own power log.",
                 "Bands show weather uncertainty only, not the uncertainty in each station's starting charge, which is an estimate (it counts charge in and",
                 "out and can drift until the battery reaches float). Charging stops below 2 C at all three stations (resuming at 4 C). The Days left with no sun figure is how long the battery would last from its starting charge with no solar at all, down to a 10% reserve, at the recent load.")
# Plain-English forecast: one card per station. The label comes from the lowest charge in the next 14 days in a poor-weather case.
chg_eff <- 0.92   # charge efficiency assumed by solar_forecast.R
verdict <- function(low) if (low < 20) c("Act", "danger") else if (low < 40) c("Watch", "warning") else c("OK", "success")
fc_st <- if (fc_ok) fc$calibration |> left_join(fc$summary, by = "station") |> mutate(use_wh = load_w * 24 / chg_eff) else NULL
fc_card <- function(r) {
  v <- verdict(r$min_soc_14d_p10); change <- r$soc_7d_p50 - r$soc_start_pct
  trend <- if (change < -5) "Running down this week." else if (change > 5) "Recovering this week." else "Holding steady this week."
  card(card_header(div(class = "d-flex gap-2 align-items-center", strong(r$station), span(class = paste0("badge text-bg-", v[2]), v[1]))),
       p(strong(trend), sprintf("Now about %.0f%%. In 7 days about %.0f%% (likely %.0f to %.0f%%). In 14 days about %.0f%% (%.0f to %.0f%%).",
                                r$soc_start_pct, r$soc_7d_p50, r$soc_7d_p10, r$soc_7d_p90, r$soc_14d_p50, r$soc_14d_p10, r$soc_14d_p90)),
       p(sprintf("Lowest in 14 days if the weather is poor: %.0f%%.", r$min_soc_14d_p10), br(),
         sprintf("With no sun at all it would last about %.0f days.", r$days_no_sun), br(),
         sprintf("It uses about %.0f Wh a day.", r$use_wh),
         if (r$cold_days_det > 0) tagList(br(), sprintf("Frost may stop charging on %d day(s).", as.integer(r$cold_days_det))),
         if (r$snow_days_det > 0) tagList(br(), sprintf("Snow is forecast on %d day(s).", as.integer(r$snow_days_det))),
         if (!is.na(r$soc_flag) && nzchar(r$soc_flag)) tagList(br(), paste("Note:", r$soc_flag))))
}
fc_words_ui <- if (fc_ok) tagList(
  h5("Forecast summary"),
  layout_column_wrap(width = "260px", fill = FALSE, !!!lapply(seq_len(nrow(fc_st)), function(i) fc_card(fc_st[i, ]))),
  accordion(open = FALSE,
    accordion_panel("What do these terms mean?",
      tags$dl(tags$dt("Charge estimate"), tags$dd("Worked out by counting current into and out of the battery. It can drift, and is reset after a full charge."),
              tags$dt("Likely range"), tags$dd("An 8 in 10 chance of landing inside it, from 51 slightly different weather forecasts. It does not include any error in the starting estimate."),
              tags$dt("Lowest in 14 days if the weather is poor"), tags$dd("The worst point in a poor-weather case (1 chance in 10 of being worse)."),
              tags$dt("With no sun at all"), tags$dd("How long the battery would last with no charging, down to 10%, at the recent rate of use."),
              tags$dt("OK, Watch, Act"), tags$dd("From the lowest poor-weather point: OK is 40% or more, Watch is 20 to 40%, Act is under 20%."))),
    accordion_panel("Full forecast figures", DTOutput("fc_tbl")))) else NULL
stns <- sort(unique(d$power$station))
tab_keys <- c("All together", stns)
key_id <- function(prefix, k) paste0(prefix, "_", if (k == "All together") "all" else gsub("-", "", k))
stn_tabs <- function(prefix, height)
  do.call(navset_pill, c(lapply(tab_keys, function(k) nav_panel(k, plotlyOutput(key_id(prefix, k), height = height))),
                         list(id = paste0(prefix, "_tab"))))
reset_btn <- function(id) actionButton(id, "Reset view", class = "btn-sm btn-outline-primary align-self-start")

# hourly rows with the missing hours left blank (so lines break instead of bridging a gap), and daily solar totals
hourly <- d$power |> group_by(station) |>
  group_modify(function(x, g) tibble(hour_utc = seq(min(x$hour_utc), max(x$hour_utc), by = 3600)) |> left_join(x, by = "hour_utc")) |>
  ungroup()
day_tot <- d$power |> mutate(day = as.Date(hour_utc)) |> group_by(station, day) |>
  summarise(wh = sum(pv_w_mean * minutes / 60, na.rm = TRUE), hours = sum(minutes > 0, na.rm = TRUE),
            peak = suppressWarnings(max(pv_w_max, na.rm = TRUE)),
            soc = dplyr::last(soc_est_pct_end[is.finite(soc_est_pct_end)], default = NA_real_), .groups = "drop") |>
  mutate(wh = ifelse(hours > 0, wh, NA), peak = ifelse(is.finite(peak), peak, NA)) |>
  group_by(station) |> complete(day = seq(min(day), max(day), by = "day")) |> ungroup()

# fish calendar, journey and day/night cards
swatch <- function(col, label) span(class = "me-3 small", span(style = paste0("display:inline-block;width:11px;height:11px;margin-right:4px;background:", col)), label)
cal_ui <- card(
  card_header("Fish calendar: where each fish was heard, day by day"),
  radioButtons("cal_span", NULL, c("Last 30 days", "Full range"), selected = "Last 30 days", inline = TRUE),
  reset_btn("cal_reset"),
  div(lapply(names(stn_cols), function(n) swatch(stn_cols[[n]], n)), swatch("#e8a39a", "station not recording")),
  plotlyOutput("cal", height = 640),
  p(class = "text-muted small", "Each row is a fish and each square a day. The colour is the receiver that heard it most that day; darker means more signals.",
    "The three rows at the top show whether each station was recording, so you can tell \"no fish\" from \"station down\". Tap a square for details."))
journey_ui <- card(
  card_header("Fish journey: distance up the river over time"),
  selectInput("journey_fish", NULL, c("All fish together" = "all", setNames(as.character(fish$tag), fish$fish))),
  reset_btn("journey_reset"),
  div(lapply(names(stn_cols), function(n) swatch(stn_cols[[n]], n)), swatch("#111111", "release")),
  plotlyOutput("journey", height = 460),
  p(class = "text-muted small", "Kilometres up the main river, measured along an approximate river line. A station hears fish within roughly 100 m to a few hundred metres,",
    "and a mobile point is where the receiver was, so positions are approximate. Lines join one record to the next; they do not show the route or timing in between."))
daynight_ui <- card(
  card_header("Day or night: when each fish was in range of a station"),
  reset_btn("dn_reset"),
  plotlyOutput("daynight", height = 560),
  p(class = "text-muted small", "Share of the hours in which a station heard each fish that were in darkness. The dashed line is how much of this period is dark:",
    "a dark bar ending near the line means no preference, well short of it means heard more by day, well past it more at night.",
    "This is when a fish was within range, not how active it was, and fish with only a few hours (number beside the name) tell little. Mobile surveys are left out."))

hist_ui <- card(
  card_header("Measured: battery charge, solar energy per day and peak panel power"),
  radioButtons("hist_span", NULL, c("Last 14 days", "Last 30 days", "Full range"), selected = "Full range", inline = TRUE),
  reset_btn("hist_reset"),
  stn_tabs("hist", 620),
  p(class = "text-muted small", "Drag across a chart to zoom in; Reset view puts it back.",
    "RLGB-1 charge before 16 Dec came from its BMS, which was stuck near 100%, so it is not reliable."))
comb_ui <- if (fc_ok) card(
  card_header("Forecast: solar energy per day and battery charge, last 14 days and next 14"),
  reset_btn("comb_reset"),
  stn_tabs("comb", 560),
  p(strong("How to read it."), "The two halves share the same days, so read straight down.",
    "On All together each colour is a station, solid for measured and dashed for forecast; the rest of this note is about the single-station tabs.",
    "Orange bars are the energy the panel put in each day, in watt-hours (Wh). The dashed red line is what the station uses in a day:",
    "a bar above it means the battery gains that day, a bar below it means the battery loses.",
    "Paler bars are forecast, and the thin line on each shows the likely range of weather (8 in 10).",
    "The blue line is the charge estimate, dashed once it is a forecast, with the same range shaded.",
    "A blue triangle marks a day when frost is expected to stop charging.",
    "A thin line with no bar means at least half the weather runs have no charge at all that day, because of frost.")) else NULL
fc_soc_ui <- if (fc_ok) card(card_header("Battery charge: last 14 days and 14-day forecast (%)"), reset_btn("fcsoc_reset"), stn_tabs("fcsoc", 360),
                             p(class = "text-muted small", fc_note)) else fc_na
ui <- page_navbar(
  title = "RLGB radio tracking", theme = bs_theme(version = 5, preset = "flatly"),
  fillable = FALSE,   # let each tab scroll at its natural height instead of squeezing every card onto one screen
  header = tags$head(tags$meta(name = "robots", content = "noindex, nofollow, noarchive")),
  nav_panel("Fish",
    layout_columns(fill = FALSE,
      value_box("Heard at a station", paste0(sum(fish$status == "Heard at a station"), " of ", nrow(fish)), theme = "success"),
      value_box("Mobile receiver only", sum(fish$status == "Mobile only"), theme = "info"),
      value_box("Never heard", sum(fish$status == "Never heard"), theme = "secondary"),
      value_box("Latest decoded day (UTC)", d$last_day)),
    card(card_header("Every fish"), DTOutput("fish_tbl")),
    cal_ui,
    journey_ui,
    daynight_ui,
    card(card_header("Detections by time"), reset_btn("timeline_reset"), plotlyOutput("timeline", height = 420))),
  nav_panel("Stations",
    alert_ui,
    h5("Are the stations OK?"),
    uiOutput("now_panel"),
    hist_ui,
    comb_ui,
    fc_words_ui,
    fc_soc_ui,
    card(card_header("Battery temperature (C); charging stops below 2 C (dashed line)"), reset_btn("temp_reset"),
         plotlyOutput("temp", height = 300))),
  nav_panel("Map",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        sliderInput("days", "Dates (UTC)", min = ev_days[1], max = max(ev_days), value = range(ev_days), timeFormat = "%d %b", step = 1, animate = TRUE),
        selectInput("fish_sel", "Fish", c("All fish" = "all", setNames(as.character(fish$tag), fish$fish))),
        actionButton("map_reset", "Reset map view", class = "btn-sm btn-outline-primary"),
        helpText("Fish are shown at the receiver that heard them; a receiver hears fish within roughly 100 m to a few hundred metres. ",
                 "Pink dots: fish heard by the mobile receiver, placed where the receiver was at the strongest burst (the fish is within a few hundred metres of it). ",
                 "Thin pink lines: mobile survey routes. ",
                 "With one fish selected, the line joins the release site to each detection in time order. Early mobile records from before 18 Nov (release log) have no map position.")),
      leafletOutput("map", height = 560),
      card(card_header("Detections in the selected dates"), DTOutput("map_tbl")))),
  nav_panel("Data",
    card(card_header("Download"),
         p(class = "text-muted small", "Spreadsheet files (CSV) of what this dashboard shows. Times are UTC."),
         div(class = "d-flex flex-wrap gap-2",
             downloadButton("dl_fish", "Fish summary", class = "btn-sm btn-outline-primary"),
             downloadButton("dl_events", "All detections", class = "btn-sm btn-outline-primary"),
             downloadButton("dl_days", "Station days: solar and charge", class = "btn-sm btn-outline-primary"))),
    card(card_header("Station reports"), DTOutput("status_tbl")),
    card(card_header("Receiver activity: pulses per day"), reset_btn("pulses_reset"), plotlyOutput("pulses", height = 300)),
    p(class = "text-muted small", paste("Built", d$built_utc, "from the station decoder packages in the private repo. Only decoder-confirmed events",
      "after each fish's release are shown; mobile receiver events need 3 or more confirmed bursts; mobile records from before 18 Nov come from the release log. Bench beacons (T21-T23) are excluded."))))

server <- function(input, output, session) {
  # ---- are the stations OK now
  output$now_panel <- renderUI({
    now <- Sys.time()
    badge <- function(label, v) span(class = paste0("badge text-bg-", v[2]), paste0(label, ": ", v[1]))
    layout_column_wrap(width = "260px", fill = FALSE, !!!lapply(stns, function(s) {
      l <- latest |> filter(station == s)
      reported <- as.POSIXct(d$status$reported_utc[d$status$station == s][1], format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      age <- as.numeric(difftime(now, reported, units = "hours"))   # reports are due about 08, 12, 16 and 20 UTC
      day <- as.Date(l$hour_utc)
      wh <- day_tot$wh[day_tot$station == s & day_tot$day == day]
      f <- if (fc_ok) fc_st[fc_st$station == s, ] else NULL
      bad <- c(if (isTRUE(age > 30) || is.na(age)) "no report for over a day",
               if (isTRUE(l$soc_est_pct_end < 30)) "charge under 30%",
               if (any(grepl("nearly empty", alerts$text[alerts$station == s]))) "battery nearly empty")
      warn <- c(if (isTRUE(age > 14 && age <= 30)) "a report is overdue",
                if (isTRUE(l$soc_est_pct_end >= 30 && l$soc_est_pct_end < 50)) "charge under 50%",
                if (any(grepl("low for a charge", alerts$text[alerts$station == s]))) "voltage low for the estimate")
      v <- if (length(bad)) c("Act", "danger") else if (length(warn)) c("Watch", "warning") else c("OK", "success")
      card(card_header(div(class = "d-flex flex-wrap gap-2 align-items-center", strong(s), badge("Now", v),
                           if (!is.null(f) && nrow(f)) badge("14 days", verdict(f$min_soc_14d_p10)))),
           div(class = "fs-3", sprintf("%.0f%%", l$soc_est_pct_end), span(class = "fs-6 text-muted", " charge")),
           p(sprintf("%.2f V, %.1f C at %s UTC.", l$batt_v_mean, l$temp_c_mean, format(l$hour_utc, "%d %b %H:%M")), br(),
             if (length(wh) && is.finite(wh)) sprintf("Solar on %s%s: %.0f Wh", format(day, "%d %b"), if (day == as.Date(now, tz = "UTC")) " so far" else "", wh[1]) else "No solar figure for the latest day",
             if (!is.null(f) && nrow(f)) sprintf(" (uses about %.0f a day).", f$use_wh) else ".", br(),
             if (!is.null(f) && nrow(f)) tagList(sprintf("Would last about %.0f days with no sun.", f$days_no_sun), br()),
             if (is.na(age)) "No report time." else sprintf("Last report %s UTC (%.0f h ago).", format(reported, "%d %b %H:%M", tz = "UTC"), age),
             if (length(c(bad, warn))) tagList(br(), strong(paste0("Why: ", paste(c(bad, warn), collapse = ", "), ".")))))
    }))
  })

  # ---- fish calendar
  light <- function(col, f) grDevices::rgb(t(255 - (255 - grDevices::col2rgb(col)) * f), maxColorValue = 255)
  output$cal <- renderPlotly({
    input$cal_reset; span_sel <- req(input$cal_span)
    end <- as.Date(max(c(d$power$hour_utc, d$events$start_utc)))
    start <- if (span_sel == "Full range") as.Date(min(d$events$start_utc)) else end - 29
    days <- seq(start, end, by = "day")
    ev <- d$events |> mutate(day = as.Date(start_utc)) |> filter(day >= start) |>
      group_by(tag, day, station) |> summarise(b = sum(bursts_decoded), .groups = "drop") |>
      group_by(tag, day) |> summarise(main = station[which.max(b)], total = sum(b),
                                      txt = paste(sprintf("%s: %d signals", station, as.integer(b)), collapse = "<br>"), .groups = "drop")
    tags <- sort(fish$tag)
    ylab <- c(sprintf("T%02d", rev(tags)), paste("on", rev(stns)))   # bottom to top
    z <- matrix(5.5, length(ylab), length(days), dimnames = list(ylab, NULL))   # 5.5 = empty square
    tx <- matrix("", length(ylab), length(days), dimnames = list(ylab, NULL))
    for (t in tags) tx[sprintf("T%02d", t), ] <- sprintf("T%02d %s: not heard", t, format(days, "%d %b"))
    kind <- match(ev$main, names(stn_cols)) - 1
    for (i in seq_len(nrow(ev))) {
      r <- sprintf("T%02d", ev$tag[i]); k <- match(ev$day[i], days)
      z[r, k] <- kind[i] + 0.05 + 0.9 * min(1, log10(1 + ev$total[i]) / log10(201))
      tx[r, k] <- sprintf("%s %s<br>%s", r, format(ev$day[i], "%d %b"), ev$txt[i])
    }
    for (s in stns) {
      x <- d$rec[d$rec$station == s, ]; r <- paste("on", s)
      h <- x$hours[match(days, x$day)]; h[is.na(h) & nrow(x) > 0 & days >= min(x$day)] <- 0
      z[r, ] <- ifelse(is.na(h), 5.5, ifelse(h == 0, 4.6, match(s, names(stn_cols)) - 1 + 0.05 + 0.9 * pmin(h, 24) / 24))
      tx[r, ] <- sprintf("%s %s: %s", s, format(days, "%d %b"),
                         ifelse(is.na(h), "not yet set up", ifelse(h == 0, "not recording", sprintf("recording %d h", as.integer(h)))))
    }
    cols <- c(unname(stn_cols), "#c0392b")
    scale <- c(unlist(lapply(0:4, function(i) list(list(i / 6, light(cols[i + 1], 0.35)), list((i + 1) / 6 - 1e-6, cols[i + 1]))), recursive = FALSE),
               list(list(5 / 6, "#eef0f2"), list(1, "#eef0f2")))
    plot_ly(x = days, y = ylab, z = z, type = "heatmap", colorscale = scale, zmin = 0, zmax = 6, showscale = FALSE,
            xgap = 1, ygap = 2, text = tx, hoverinfo = "text") |>
      layout(yaxis = list(type = "category", categoryorder = "array", categoryarray = ylab, tickfont = list(size = 10), title = ""),
             xaxis = list(title = ""), margin = list(l = 58, r = 4, t = 4, b = 30)) |>
      config(displayModeBar = FALSE)
  })

  # ---- fish journey
  output$journey <- renderPlotly({
    input$journey_reset; sel <- req(input$journey_fish)
    e <- d$events |> filter(!is.na(km)) |> mutate(fish = sprintf("T%02d", tag))
    r <- d$rel |> filter(!is.na(release_km), !is.na(release_dt)) |> mutate(fish = sprintf("T%02d", tag))
    if (sel != "all") { e <- e |> filter(tag == as.integer(sel)); r <- r |> filter(tag == as.integer(sel)) }
    path <- bind_rows(r |> transmute(tag, t = release_dt, km = release_km), e |> transmute(tag, t = start_utc, km)) |> arrange(tag, t)
    path <- bind_rows(lapply(split(path, path$tag), function(x) bind_rows(x, tibble(tag = x$tag[1], t = x$t[nrow(x)], km = NA_real_))))
    g <- plot_ly()
    if (nrow(path)) g <- g |> add_trace(type = "scatter", mode = "lines", x = path$t, y = path$km, hoverinfo = "skip", showlegend = FALSE,
                                        line = list(color = if (sel == "all") "rgba(120,120,120,0.35)" else "#555555", width = if (sel == "all") 1 else 1.5))
    for (s in names(stn_cols)) {
      x <- e |> filter(station == s)
      if (!nrow(x)) next
      g <- g |> add_trace(type = "scatter", mode = "markers", x = x$start_utc, y = x$km, name = s, showlegend = FALSE,
                          marker = list(color = stn_cols[[s]], size = if (sel == "all") 7 else 10, line = list(color = "#ffffff", width = 1)),
                          hoverinfo = "text", hovertext = sprintf("%s %s<br>%s UTC, %d signals<br>km %.1f", x$fish, s, format(x$start_utc, "%d %b %H:%M"),
                                                                  as.integer(x$bursts_decoded), x$km))
    }
    if (nrow(r)) g <- g |> add_trace(type = "scatter", mode = "markers", x = r$release_dt, y = r$release_km, name = "release", showlegend = FALSE,
                                     marker = list(color = "#111111", size = 9, symbol = "diamond"), hoverinfo = "text",
                                     hovertext = sprintf("%s released %s<br>%s", r$fish, format(r$release_dt, "%d %b"), r$release_reach))
    st <- d$stations |> filter(!is.na(km))
    g |> layout(yaxis = list(title = "km up the river", range = c(0, max(c(st$km, e$km, r$release_km), na.rm = TRUE) + 0.7)),
                xaxis = list(title = "", range = list(min(d$rel$release_dt, na.rm = TRUE) - 86400, max(d$power$hour_utc) + 86400)),
                margin = list(l = 45, r = 6, t = 6, b = 30),
                shapes = lapply(seq_len(nrow(st)), function(i) list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = st$km[i], y1 = st$km[i],
                                                                    line = list(color = stn_cols[[st$station[i]]], width = 1, dash = "dash"))),
                annotations = lapply(seq_len(nrow(st)), function(i) list(xref = "paper", x = 0, xanchor = "left", y = st$km[i], yanchor = "bottom",
                                                                         text = st$station[i], showarrow = FALSE, font = list(size = 10, color = "#666666")))) |>
      config(displayModeBar = FALSE)
  })

  # ---- day or night
  # sun above the horizon at the river (NOAA's short solar position formula)
  sun_up <- function(t, lat = 56.03, lon = -5.2) {
    n <- as.numeric(t) / 86400 + 2440587.5 - 2451545
    mean_l <- (280.460 + 0.9856474 * n) %% 360; g <- ((357.528 + 0.9856003 * n) %% 360) * pi / 180
    lam <- (mean_l + 1.915 * sin(g) + 0.020 * sin(2 * g)) * pi / 180; eps <- (23.439 - 0.0000004 * n) * pi / 180
    dec <- asin(sin(eps) * sin(lam)); ra <- atan2(cos(eps) * sin(lam), cos(lam))
    ha <- (((18.697374558 + 24.06570982441908 * n) %% 24) * 15 + lon) * pi / 180 - ra
    asin(sin(lat * pi / 180) * sin(dec) + cos(lat * pi / 180) * cos(dec) * cos(ha)) * 180 / pi > -0.833
  }
  output$daynight <- renderPlotly({
    input$dn_reset
    ev <- d$events |> filter(station != "Mobile") |>
      transmute(tag, a = floor(as.numeric(start_utc) / 3600), b = pmax(a, floor(as.numeric(coalesce(end_utc, start_utc)) / 3600)))
    req(nrow(ev) > 0)
    hh <- tibble(tag = rep(ev$tag, ev$b - ev$a + 1), hr = unlist(Map(seq, ev$a, ev$b))) |> distinct() |>
      mutate(dark = !sun_up(hr * 3600 + 1800))
    x <- hh |> group_by(tag) |> summarise(n = n(), dark = 100 * mean(dark), .groups = "drop") |> arrange(desc(tag)) |>
      mutate(lab = sprintf("T%02d (%d h)", tag, n))
    night <- 100 * mean(!sun_up(seq(as.numeric(min(d$events$start_utc)), as.numeric(max(d$power$hour_utc)), by = 900)))
    plot_ly() |>
      add_bars(x = x$dark, y = x$lab, orientation = "h", name = "In darkness", marker = list(color = "#34495e"), hoverinfo = "text",
               hovertext = sprintf("%s: %.0f%% of %d hours in darkness", sprintf("T%02d", x$tag), x$dark, x$n)) |>
      add_bars(x = 100 - x$dark, y = x$lab, orientation = "h", name = "In daylight", marker = list(color = "#f2b134"), hoverinfo = "text",
               hovertext = sprintf("%s: %.0f%% of %d hours in daylight", sprintf("T%02d", x$tag), 100 - x$dark, x$n)) |>
      layout(barmode = "stack", legend = list(orientation = "h", x = 0, y = 1.01, yanchor = "bottom", traceorder = "normal"),
             xaxis = list(title = "% of hours heard", range = c(0, 100)),
             yaxis = list(title = "", type = "category", categoryorder = "array", categoryarray = x$lab, tickfont = list(size = 10)),
             margin = list(l = 72, r = 8, t = 8, b = 40),
             shapes = list(list(type = "line", x0 = night, x1 = night, yref = "paper", y0 = 0, y1 = 1,
                                line = list(color = "#c0392b", width = 2, dash = "dash")))) |>
      config(displayModeBar = FALSE)
  })

  # ---- downloads (the same data the dashboard shows)
  csv <- function(name, data) downloadHandler(filename = function() paste0(name, "_", d$last_day, ".csv"),
                                              content = function(file) write.csv(data(), file, row.names = FALSE, na = ""))
  stamp <- function(t) format(t, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  output$dl_fish <- csv("rlgb_fish", function() fish |> transmute(
    fish, released = release_date_utc, reach = release_reach, status = as.character(status), first_heard = stamp(first_seen),
    last_heard = stamp(last_seen), receivers = stations, events, signals = bursts, best_db = round(best_db, 1)))
  output$dl_events <- csv("rlgb_detections", function() d$events |> arrange(start_utc) |> transmute(
    fish = sprintf("T%02d", tag), receiver = station, start_utc = stamp(start_utc), end_utc = stamp(end_utc), signals = bursts_decoded,
    best_db = sig_max_db, river_km = round(km, 2), mobile_receiver_lat = lat, mobile_receiver_lon = lon))
  output$dl_days <- csv("rlgb_station_days", function() day_tot |> filter(hours > 0) |> transmute(
    station, day, hours_of_power_data = hours, solar_wh = round(wh, 1), peak_panel_w = peak, charge_pct_end_of_day = soc))

  output$fish_tbl <- renderDT({
    t <- fish |> transmute(Fish = fish, Released = release_date_utc, Reach = release_reach, Status = status,
                           `First heard` = format(first_seen, "%d %b %H:%M"), `Last heard` = format(last_seen, "%d %b %H:%M"),
                           Station = coalesce(stations, ifelse(handheld, "Mobile (release log)", NA)), Events = events, Bursts = bursts, `Best dB` = round(best_db, 1))
    datatable(t, rownames = FALSE, options = list(pageLength = 20, dom = "t")) |>
      formatStyle("Status", backgroundColor = styleEqual(st_levels, c("#d4edda", "#d1ecf1", "#e9ecef")))
  })
  output$timeline <- renderPlotly({
    input$timeline_reset
    e <- d$events |> mutate(fish = factor(sprintf("T%02d", tag), sprintf("T%02d", 20:1)))
    p <- ggplot(e, aes(start_utc, fish, colour = station, size = bursts_decoded,
                       text = sprintf("%s %s<br>%s to %s<br>%d bursts, best %.1f dB", fish, station, format(start_utc, "%d %b %H:%M"),
                                      format(end_utc, "%H:%M"), as.integer(bursts_decoded), sig_max_db))) +
      geom_point(alpha = .6) + scale_colour_manual(values = stn_cols) + scale_size_area(max_size = 6, guide = "none") +
      scale_y_discrete(drop = FALSE) + labs(x = NULL, y = NULL, colour = NULL) + theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  picked <- function(k) if (k == "All together") stns else k
  top_legend <- list(orientation = "h", x = 0, y = 1.01, yanchor = "bottom")
  hist_plot <- function(key, span) {
    all <- key == "All together"; end <- max(d$power$hour_utc)
    from <- if (span == "Last 14 days") end - 14 * 86400 else if (span == "Last 30 days") end - 30 * 86400 else min(d$power$hour_utc)
    p1 <- plot_ly(); p2 <- plot_ly(); p3 <- plot_ly()
    for (s in picked(key)) {
      a <- hourly |> filter(station == s, hour_utc >= from)
      b <- day_tot |> filter(station == s, day >= as.Date(from)) |> mutate(x = as.POSIXct(paste(day, "12:00"), tz = "UTC"))
      cc <- if (all) stn_cols[[s]] else "#2a78d6"; cs <- if (all) stn_cols[[s]] else "#d08a00"; cp <- if (all) stn_cols[[s]] else "#8a5200"
      txt <- sprintf("%s %s: %.0f Wh, peak %.0f W", s, format(b$day, "%d %b"), b$wh, b$peak)
      p1 <- p1 |> add_trace(type = "scatter", mode = "lines", x = a$hour_utc, y = a$soc_est_pct_end, name = s, legendgroup = s,
                            line = list(color = cc, width = 2), hoverinfo = "text",
                            hovertext = sprintf("%s %s UTC: charge %.0f%%", s, format(a$hour_utc, "%d %b %H:%M"), a$soc_est_pct_end))
      p2 <- if (all) p2 |> add_trace(type = "scatter", mode = "lines+markers", x = b$x, y = b$wh, name = s, legendgroup = s, showlegend = FALSE,
                                     line = list(color = cs, width = 2), marker = list(color = cs, size = 5), hoverinfo = "text", hovertext = txt)
            else p2 |> add_bars(x = b$x, y = b$wh, name = s, showlegend = FALSE, marker = list(color = cs), hoverinfo = "text", hovertext = txt)
      p3 <- p3 |> add_trace(type = "scatter", mode = "lines+markers", x = b$x, y = b$peak, name = s, legendgroup = s, showlegend = FALSE,
                            line = list(color = cp, width = 2), marker = list(color = cp, size = 5), hoverinfo = "text", hovertext = txt)
    }
    subplot(p1 |> layout(yaxis = list(title = "Charge (%)", range = c(0, 105))),
            p2 |> layout(yaxis = list(title = "Solar (Wh/day)", rangemode = "tozero")),
            p3 |> layout(yaxis = list(title = "Peak power (W)", rangemode = "tozero")),
            nrows = 3, shareX = TRUE, titleY = TRUE, margin = 0.025) |>
      layout(showlegend = all, legend = top_legend, margin = list(l = 50, r = 8, t = 8, b = 40)) |>
      config(displayModeBar = FALSE)
  }
  for (k in tab_keys) local({
    key <- k
    output[[key_id("hist", key)]] <- renderPlotly({ input$hist_reset; hist_plot(key, input$hist_span) })
  })
  if (fc_ok) {
    comb_data <- function(st) {
      today <- as.Date(built)
      seen <- d$power |> filter(station == st, as.Date(hour_utc) >= today - 13) |> arrange(hour_utc) |> group_by(day = as.Date(hour_utc)) |>
        summarise(wh = sum(pv_w_mean * minutes / 60, na.rm = TRUE), hours = sum(minutes > 0, na.rm = TRUE),
                  soc = dplyr::last(soc_est_pct_end[is.finite(soc_est_pct_end)], default = NA_real_), .groups = "drop")
      ob <- tibble(day = seq(today - 13, today, by = "day")) |> left_join(seen, by = "day") |>
        mutate(wh = ifelse(coalesce(hours, 0) > 0, wh, NA))
      list(today = today, ob = ob, f = fc$daily |> filter(station == st, day > today) |> arrange(day),
           from = ob |> filter(is.finite(soc)) |> slice_tail(n = 1))   # the forecast lines start at the last reading
    }
    lab <- function(x) format(x, "%a %d %b")
    comb_join <- function(p1, p2, today) {
      split <- paste(today, "12:00:00")
      subplot(p1, p2, nrows = 2, shareX = TRUE, titleY = TRUE, heights = c(0.48, 0.52), margin = 0.04) |>
        layout(barmode = "overlay", legend = top_legend, margin = list(l = 50, r = 8, t = 8, b = 40),
               shapes = list(list(type = "line", xref = "x", yref = "paper", x0 = split, x1 = split, y0 = 0, y1 = 1,
                                  line = list(color = "#888888", width = 1, dash = "dot")))) |>
        config(displayModeBar = FALSE)
    }
    comb_all <- function() {
      p1 <- plot_ly(); p2 <- plot_ly()
      for (s in stns) {
        x <- comb_data(s); ob <- x$ob; f <- x$f; from <- x$from; col <- stn_cols[[s]]
        p1 <- p1 |>
          add_trace(type = "scatter", mode = "lines", x = ob$day, y = ob$soc, name = s, legendgroup = s, line = list(color = col, width = 3),
                    hoverinfo = "text", hovertext = sprintf("%s %s: charge %.0f%%", s, lab(ob$day), ob$soc)) |>
          add_trace(type = "scatter", mode = "lines", x = c(from$day, f$day), y = c(from$soc, f$soc_p50), name = s, legendgroup = s,
                    showlegend = FALSE, line = list(color = col, width = 3, dash = "dash"), hoverinfo = "text",
                    hovertext = c(sprintf("%s %s: charge %.0f%%", s, lab(from$day), from$soc),
                                  sprintf("%s %s: about %.0f%% (%.0f to %.0f)", s, lab(f$day), f$soc_p50, f$soc_p10, f$soc_p90)))
        p2 <- p2 |>
          add_trace(type = "scatter", mode = "lines+markers", x = ob$day, y = ob$wh, name = s, legendgroup = s, showlegend = FALSE,
                    line = list(color = col, width = 2), marker = list(color = col, size = 5), hoverinfo = "text",
                    hovertext = sprintf("%s %s: %.0f Wh in", s, lab(ob$day), ob$wh)) |>
          add_trace(type = "scatter", mode = "lines", x = f$day, y = f$pv_wh_p50, name = s, legendgroup = s, showlegend = FALSE,
                    line = list(color = col, width = 2, dash = "dash"), hoverinfo = "text",
                    hovertext = sprintf("%s %s: about %.0f Wh (%.0f to %.0f)", s, lab(f$day), f$pv_wh_p50, f$pv_wh_p10, f$pv_wh_p90))
      }
      comb_join(p1 |> layout(yaxis = list(title = "Charge (%)", range = c(0, 105))),
                p2 |> layout(yaxis = list(title = "Solar (Wh per day)", rangemode = "tozero")), as.Date(built))
    }
    comb_one <- function(st) {
      x <- comb_data(st); today <- x$today; ob <- x$ob; f <- x$f; from <- x$from
      use <- fc_st$use_wh[fc_st$station == st]
      fx <- c(from$day, f$day)
      p1 <- plot_ly() |>
        add_ribbons(x = fx, ymin = c(from$soc, f$soc_p10), ymax = c(from$soc, f$soc_p90), fillcolor = "rgba(42,120,214,0.18)",
                    line = list(width = 0), showlegend = FALSE, hoverinfo = "skip") |>
        add_trace(type = "scatter", mode = "lines", x = ob$day, y = ob$soc, name = "Charge", line = list(color = "#2a78d6", width = 3),
                  hoverinfo = "text", hovertext = sprintf("%s: charge %.0f%%", lab(ob$day), ob$soc)) |>
        add_trace(type = "scatter", mode = "lines", x = fx, y = c(from$soc, f$soc_p50), name = "Charge forecast",
                  line = list(color = "#2a78d6", width = 3, dash = "dash"), hoverinfo = "text",
                  hovertext = c(sprintf("%s: charge %.0f%%", lab(from$day), from$soc),
                                sprintf("%s: about %.0f%% (%.0f to %.0f)", lab(f$day), f$soc_p50, f$soc_p10, f$soc_p90))) |>
        layout(yaxis = list(title = "Charge (%)", range = c(0, 105)))
      top <- 1.08 * max(c(use * 1.3, ob$wh, f$pv_wh_p90), na.rm = TRUE)
      cold <- f |> filter(cold_lost_wh_det > 15)
      p2 <- plot_ly() |>
        add_bars(x = ob$day, y = ob$wh, name = "Solar in", marker = list(color = "#d08a00"), hoverinfo = "text",
                 hovertext = sprintf("%s%s: %.0f Wh in, station uses about %.0f", lab(ob$day), ifelse(ob$day == today, " (so far)", ""), ob$wh, use)) |>
        add_bars(x = f$day, y = f$pv_wh_p50, name = "Solar forecast", marker = list(color = "rgba(208,138,0,0.45)"),
                 error_y = list(type = "data", symmetric = FALSE, array = pmax(f$pv_wh_p90 - f$pv_wh_p50, 0),
                                arrayminus = pmax(f$pv_wh_p50 - f$pv_wh_p10, 0), color = "#666666", thickness = 1, width = 0),
                 hoverinfo = "text", hovertext = sprintf("%s: about %.0f Wh (%.0f to %.0f), station uses about %.0f",
                                                         lab(f$day), f$pv_wh_p50, f$pv_wh_p10, f$pv_wh_p90, use)) |>
        add_trace(type = "scatter", mode = "lines", x = c(today - 13, max(f$day)), y = c(use, use), name = "Used per day",
                  line = list(color = "#c0392b", width = 2, dash = "dash"), hoverinfo = "skip")
      if (nrow(cold)) p2 <- p2 |> add_trace(type = "scatter", mode = "markers", x = cold$day, y = rep(top * 0.97, nrow(cold)),
                                            name = "Frost", marker = list(symbol = "triangle-up", color = "#2c7fb8", size = 9), hoverinfo = "text",
                                            hovertext = sprintf("%s: frost may stop charging", lab(cold$day)))
      comb_join(p1, p2 |> layout(yaxis = list(title = "Solar (Wh per day)", range = c(0, top))), today)
    }
    fcsoc_plot <- function(key) {
      end <- max(d$power$hour_utc)
      g <- plot_ly()
      for (s in picked(key)) {
        col <- stn_cols[[s]]; rgb <- grDevices::col2rgb(col)
        a <- hourly |> filter(station == s, hour_utc >= end - 14 * 86400)
        f <- bind_rows(fc$anchor |> filter(station == s) |> transmute(time, p10 = soc_p10, p50 = soc_p50, p90 = soc_p90),
                       fc$daily |> filter(station == s) |> transmute(time = as.POSIXct(day + 1), p10 = soc_p10, p50 = soc_p50, p90 = soc_p90))
        g <- g |>
          add_ribbons(x = f$time, ymin = f$p10, ymax = f$p90, fillcolor = sprintf("rgba(%d,%d,%d,0.18)", rgb[1], rgb[2], rgb[3]),
                      line = list(width = 0), legendgroup = s, showlegend = FALSE, hoverinfo = "skip") |>
          add_trace(type = "scatter", mode = "lines", x = a$hour_utc, y = a$soc_est_pct_end, name = s, legendgroup = s,
                    line = list(color = col, width = 2), hoverinfo = "text",
                    hovertext = sprintf("%s %s UTC: %.0f%% (estimate)", s, format(a$hour_utc, "%d %b %H:%M"), a$soc_est_pct_end)) |>
          add_trace(type = "scatter", mode = "lines", x = f$time, y = f$p50, name = s, legendgroup = s, showlegend = FALSE,
                    line = list(color = col, width = 2, dash = "dash"), hoverinfo = "text",
                    hovertext = sprintf("%s end of %s: forecast %.0f%% (%.0f to %.0f)", s, format(f$time - 3600, "%d %b"), f$p50, f$p10, f$p90))
      }
      g |> layout(yaxis = list(title = "Charge (%)", range = c(0, 105)), showlegend = TRUE, legend = top_legend,
                  margin = list(l = 50, r = 8, t = 8, b = 40),
                  shapes = lapply(c(30, 20), function(v) list(type = "line", xref = "paper", x0 = 0, x1 = 1, y0 = v, y1 = v,
                                                              line = list(color = "#888888", width = 1, dash = "dot")))) |>
        config(displayModeBar = FALSE)
    }
    for (k in tab_keys) local({
      key <- k
      output[[key_id("comb", key)]] <- renderPlotly({ input$comb_reset; if (key == "All together") comb_all() else comb_one(key) })
      output[[key_id("fcsoc", key)]] <- renderPlotly({ input$fcsoc_reset; fcsoc_plot(key) })
    })
    output$fc_tbl <- renderDT({
      cs <- fc$calibration; sm <- fc$summary
      t <- cs |> left_join(sm, by = "station") |> transmute(
        Station = station,
        `Starting charge` = sprintf("%.0f%% (%s%s)", soc_start_pct, ifelse(soc_source == "BMS", "BMS", "estimate"),
                                    ifelse(is.finite(soc_unc_pct), sprintf(", +/-%.0f%%", soc_unc_pct), "")),
        `7 days: median (10 to 90%)` = sprintf("%.0f%% (%.0f to %.0f)", soc_7d_p50, soc_7d_p10, soc_7d_p90),
        `14 days: median (10 to 90%)` = sprintf("%.0f%% (%.0f to %.0f)", soc_14d_p50, soc_14d_p10, soc_14d_p90),
        `Days left with no sun` = sprintf("%.0f", days_no_sun),
        `Chance below 30% / 20%` = sprintf("%.0f%% / %.0f%%", 100 * prob_lt30, 100 * prob_lt20),
        `Cold cut-off days` = cold_days_det,
        `Calibration` = ifelse(is.finite(cal_r2), sprintf("R2 %.2f, %d days%s", cal_r2, cal_days, ifelse(provisional, ", provisional", "")),
                              sprintf("default gain%s", ifelse(provisional, ", provisional", ""))),
        Note = ifelse(is.na(soc_flag), "", soc_flag))
      datatable(t, rownames = FALSE, options = list(dom = "t", scrollX = TRUE),
                caption = paste("Generated", fc$generated_utc, "- the next 14 days from tomorrow (UTC)."))
    })
  }
  output$temp <- renderPlotly({
    input$temp_reset
    ggplotly(ggplot(d$power, aes(hour_utc, temp_c_mean, colour = station)) + geom_line() +
      geom_hline(yintercept = 2, linetype = 2, colour = "grey40") + scale_colour_manual(values = stn_cols) +
      labs(x = NULL, y = "C", colour = NULL) + theme_minimal())
  })
  observeEvent(input$map_reset, {
    leafletProxy("map") |> fitBounds(min(d$stations$lon) - .01, min(d$stations$lat) - .01, max(d$stations$lon) + .01, max(d$stations$lat) + .01)
  })
  ev_sel <- reactive({
    e <- d$events |> filter(as.Date(start_utc) >= input$days[1], as.Date(start_utc) <= input$days[2])
    if (input$fish_sel != "all") e <- e |> filter(tag == as.integer(input$fish_sel))
    e |> mutate(fish = sprintf("T%02d", tag))
  })
  output$map <- renderLeaflet({
    leaflet() |> addProviderTiles(providers$OpenStreetMap) |>
      fitBounds(min(d$stations$lon) - .01, min(d$stations$lat) - .01, max(d$stations$lon) + .01, max(d$stations$lat) + .01)
  })
  observe({
    req(input$map_zoom)   # wait until the map has been drawn (it is on a hidden tab at first)
    e <- ev_sel()
    per <- e |> filter(station != "Mobile") |> group_by(station, fish) |> summarise(b = sum(bursts_decoded), f = min(start_utc), l = max(start_utc), .groups = "drop") |>
      mutate(line = sprintf("%s: %s bursts, %s to %s", fish, format(b, big.mark = ","), format(f, "%d %b"), format(l, "%d %b")))
    st <- d$stations |> left_join(per |> group_by(station) |> summarise(n_fish = n(), txt = paste(line, collapse = "<br>")), by = "station") |>
      mutate(n_fish = coalesce(n_fish, 0L), txt = ifelse(is.na(txt), "No fish in these dates", txt))
    rel_sites <- d$rel |> filter(!is.na(release_lat)) |> group_by(release_lat, release_lon, release_reach) |>
      summarise(fish = paste(sprintf("T%02d", tag), collapse = ", "), .groups = "drop")
    m <- leafletProxy("map") |> clearMarkers() |> clearShapes() |>
      addCircleMarkers(data = rel_sites, lng = ~release_lon, lat = ~release_lat, radius = 6, color = "#6c757d", fillOpacity = .8, weight = 2,
                       popup = ~paste0("<b>Release site</b> (", release_reach, ")<br>", fish), label = ~paste("Release:", release_reach)) |>
      addCircleMarkers(data = st, lng = ~lon, lat = ~lat, radius = ~8 + 4 * sqrt(n_fish), color = ~unname(stn_cols[station]), fillOpacity = .6, weight = 3,
                       popup = ~paste0("<b>", station, "</b><br>", n_fish, " fish<br>", txt), label = ~paste0(station, ": ", n_fish, " fish"),
                       labelOptions = labelOptions(noHide = TRUE, direction = "right", offset = c(12, 0)))
    rt <- d$mtrack |> filter(as.Date(t) >= input$days[1], as.Date(t) <= input$days[2])
    for (s in unique(rt$session)) {
      r <- rt[rt$session == s, ]
      m <- m |> addPolylines(lng = r$lon, lat = r$lat, color = "#e7298a", weight = 2, opacity = .5,
                             label = paste("Mobile route", format(min(r$t), "%d %b %H:%M"), "to", format(max(r$t), "%H:%M")))
    }
    mob <- e |> filter(station == "Mobile", !is.na(lat))
    if (nrow(mob)) m <- m |> addCircleMarkers(data = mob, lng = ~lon, lat = ~lat, radius = 7, color = "#e7298a", fillOpacity = .8, weight = 2,
                       popup = ~sprintf("<b>%s</b> heard on the mobile receiver<br>%s to %s<br>%d bursts, best %.1f dB",
                                        fish, format(start_utc, "%d %b %H:%M"), format(end_utc, "%H:%M"), as.integer(bursts_decoded), sig_max_db),
                       label = ~paste(fish, "(mobile)"))
    if (input$fish_sel != "all" && nrow(e) > 0) {
      r1 <- d$rel |> filter(tag == as.integer(input$fish_sel))
      path <- e |> arrange(start_utc) |> left_join(rename(d$stations, slat = lat, slon = lon), by = "station") |>
        mutate(lat = coalesce(lat, slat), lon = coalesce(lon, slon)) |> filter(!is.na(lat)) |>
        filter(station == "Mobile" | station != lag(station, default = "")) |> select(lon, lat)
      if (nrow(r1) && !is.na(r1$release_lat)) path <- bind_rows(tibble(lon = r1$release_lon, lat = r1$release_lat), path)
      if (nrow(path) > 1) m <- m |> addPolylines(lng = path$lon, lat = path$lat, color = "#c0392b", weight = 3, dashArray = "6")
    }
  })
  output$map_tbl <- renderDT({
    t <- ev_sel() |> group_by(Fish = fish, Station = station, Day = as.Date(start_utc)) |>
      summarise(Events = n(), Bursts = sum(bursts_decoded), From = format(min(start_utc), "%H:%M"), To = format(max(end_utc), "%H:%M"), `Best dB` = round(max(sig_max_db), 1), .groups = "drop") |>
      arrange(desc(Day), Fish)
    datatable(t, rownames = FALSE, options = list(pageLength = 8, dom = "tp"))
  })
  output$status_tbl <- renderDT(datatable(d$status |> transmute(Station = station, `Reported (UTC)` = reported_utc, `Last power line` = last_power_line),
                                          rownames = FALSE, options = list(dom = "t", scrollX = TRUE)))
  output$pulses <- renderPlotly({
    input$pulses_reset
    s <- d$sysh |> mutate(day = as.Date(hour_utc)) |> group_by(station, day) |> summarise(pulses = sum(pulses, na.rm = TRUE), .groups = "drop")
    ggplotly(ggplot(s, aes(day, pulses, colour = station)) + geom_line() + scale_y_log10() + scale_colour_manual(values = stn_cols) +
      labs(x = NULL, y = "pulses (log)", colour = NULL) + theme_minimal())
  })
}
shinyApp(ui, server)
