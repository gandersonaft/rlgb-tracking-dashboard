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
comb_ui <- if (fc_ok) card(
  card_header("Solar energy per day and battery charge: last 14 days and next 14"),
  radioButtons("comb_stn", NULL, fc_st$station, selected = fc_st$station[which.min(fc_st$min_soc_14d_p10)], inline = TRUE),
  plotlyOutput("comb", height = 520),
  p(strong("How to read it."), "The two halves share the same days, so read straight down.",
    "Orange bars are the energy the panel put in each day, in watt-hours (Wh). The dashed red line is what the station uses in a day:",
    "a bar above it means the battery gains that day, a bar below it means the battery loses.",
    "Paler bars are forecast, and the thin line on each shows the likely range of weather (8 in 10).",
    "The blue line is the charge estimate, dashed once it is a forecast, with the same range shaded.",
    "A blue triangle marks a day when frost is expected to stop charging.",
    "A thin line with no bar means at least half the weather runs have no charge at all that day, because of frost.")) else NULL
fc_soc_ui <- if (fc_ok) card(card_header("Battery charge: last 14 days and 14-day forecast (%)"), plotlyOutput("fc_soc", height = 340),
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
    card(card_header("Detections by time"), plotlyOutput("timeline", height = 420))),
  nav_panel("Stations",
    alert_ui,
    layout_columns(fill = FALSE, !!!lapply(seq_len(nrow(latest)), function(i)
      value_box(latest$station[i], sprintf("%.0f%%", latest$soc_est_pct_end[i]), 
                sprintf("%.2f V, %.1f C at %s", latest$batt_v_mean[i], latest$temp_c_mean[i], format(latest$hour_utc[i], "%d %b %H:%M")),
                theme = "primary"))),
    comb_ui,
    fc_words_ui,
    fc_soc_ui,
    card(card_header("Battery charge estimate, whole study (%)"), plotlyOutput("soc", height = 300)),
    card(card_header("Solar energy per day (Wh) and peak panel power (W), whole study"), plotlyOutput("solar", height = 300)),
    card(card_header("Battery temperature (C); charging stops below 2 C (dashed line)"), plotlyOutput("temp", height = 300))),
  nav_panel("Map",
    layout_sidebar(
      sidebar = sidebar(width = 300,
        sliderInput("days", "Dates (UTC)", min = ev_days[1], max = max(ev_days), value = range(ev_days), timeFormat = "%d %b", step = 1, animate = TRUE),
        selectInput("fish_sel", "Fish", c("All fish" = "all", setNames(as.character(fish$tag), fish$fish))),
        helpText("Fish are shown at the receiver that heard them; a receiver hears fish within roughly 100 m to a few hundred metres. ",
                 "Pink dots: fish heard by the mobile receiver, placed where the receiver was at the strongest burst (the fish is within a few hundred metres of it). ",
                 "Thin pink lines: mobile survey routes. ",
                 "With one fish selected, the line joins the release site to each detection in time order. Early mobile records from before 18 Nov (release log) have no map position.")),
      leafletOutput("map", height = 560),
      card(card_header("Detections in the selected dates"), DTOutput("map_tbl")))),
  nav_panel("Data",
    card(card_header("Station reports"), DTOutput("status_tbl")),
    card(card_header("Receiver activity: pulses per day"), plotlyOutput("pulses", height = 300)),
    p(class = "text-muted small", paste("Built", d$built_utc, "from the station decoder packages in the private repo. Only decoder-confirmed events",
      "after each fish's release are shown; mobile receiver events need 3 or more confirmed bursts; mobile records from before 18 Nov come from the release log. Bench beacons (T21-T23) are excluded."))))

server <- function(input, output, session) {
  output$fish_tbl <- renderDT({
    t <- fish |> transmute(Fish = fish, Released = release_date_utc, Reach = release_reach, Status = status,
                           `First heard` = format(first_seen, "%d %b %H:%M"), `Last heard` = format(last_seen, "%d %b %H:%M"),
                           Station = coalesce(stations, ifelse(handheld, "Mobile (release log)", NA)), Events = events, Bursts = bursts, `Best dB` = round(best_db, 1))
    datatable(t, rownames = FALSE, options = list(pageLength = 20, dom = "t")) |>
      formatStyle("Status", backgroundColor = styleEqual(st_levels, c("#d4edda", "#d1ecf1", "#e9ecef")))
  })
  output$timeline <- renderPlotly({
    e <- d$events |> mutate(fish = factor(sprintf("T%02d", tag), sprintf("T%02d", 20:1)))
    p <- ggplot(e, aes(start_utc, fish, colour = station, size = bursts_decoded,
                       text = sprintf("%s %s<br>%s to %s<br>%d bursts, best %.1f dB", fish, station, format(start_utc, "%d %b %H:%M"),
                                      format(end_utc, "%H:%M"), as.integer(bursts_decoded), sig_max_db))) +
      geom_point(alpha = .6) + scale_colour_manual(values = stn_cols) + scale_size_area(max_size = 6, guide = "none") +
      scale_y_discrete(drop = FALSE) + labs(x = NULL, y = NULL, colour = NULL) + theme_minimal()
    ggplotly(p, tooltip = "text")
  })
  output$soc <- renderPlotly(ggplotly(ggplot(d$power, aes(hour_utc, soc_est_pct_end, colour = station)) + geom_line() +
    scale_colour_manual(values = stn_cols) + labs(x = NULL, y = "%", colour = NULL) + theme_minimal()))
  output$solar <- renderPlotly({
    s <- d$power |> mutate(day = as.Date(hour_utc)) |> group_by(station, day) |>
      summarise(wh = sum(pv_w_mean * minutes / 60, na.rm = TRUE), peak = max(pv_w_max, na.rm = TRUE), .groups = "drop")
    s$peak[!is.finite(s$peak)] <- NA
    ggplotly(ggplot(s, aes(day, wh, colour = station, group = station, text = sprintf("%s %s<br>%.0f Wh, peak %.0f W", station, day, wh, peak))) +
      geom_line() + geom_point() + scale_colour_manual(values = stn_cols) + labs(x = NULL, y = "Wh per day", colour = NULL) + theme_minimal(), tooltip = "text")
  })
  if (fc_ok) {
    output$fc_soc <- renderPlotly({
      obs <- d$power |> filter(hour_utc >= max(hour_utc) - 14 * 86400, is.finite(soc_est_pct_end))
      fd <- bind_rows(fc$anchor |> transmute(station, time, p10 = soc_p10, p50 = soc_p50, p90 = soc_p90),
                      fc$daily |> transmute(station, time = as.POSIXct(day + 1), p10 = soc_p10, p50 = soc_p50, p90 = soc_p90))
      p <- ggplot() +
        geom_ribbon(data = fd, aes(time, ymin = p10, ymax = p90, fill = station, group = station), alpha = .18) +
        geom_line(data = obs, aes(hour_utc, soc_est_pct_end, colour = station, group = station,
                                  text = sprintf("%s %s UTC<br>%.0f%% (estimate)", station, format(hour_utc, "%d %b %H:%M"), soc_est_pct_end))) +
        geom_line(data = fd, aes(time, p50, colour = station, group = station,
                                 text = sprintf("%s end of %s<br>forecast %.0f%% (10 to 90%%: %.0f to %.0f%%)", station,
                                                format(time - 3600, "%d %b"), p50, p10, p90)), linetype = 2) +
        geom_hline(yintercept = c(30, 20), linetype = 3, colour = "grey50") +
        scale_colour_manual(values = stn_cols) + scale_fill_manual(values = stn_cols, guide = "none") +
        labs(x = NULL, y = "%", colour = NULL) + theme_minimal()
      g <- ggplotly(p, tooltip = "text")
      seen <- character()   # one clean legend entry per station (plotly names the grouped traces "(RLGB-1,1)")
      for (i in seq_along(g$x$data)) {
        nm <- g$x$data[[i]]$name
        if (is.null(nm) || !grepl("^\\(RLGB-[0-9]", nm)) next
        st <- sub("^\\((RLGB-[0-9]).*$", "\\1", nm)
        g$x$data[[i]]$name <- st
        g$x$data[[i]]$showlegend <- !st %in% seen
        seen <- c(seen, st)
      }
      g
    })
    output$comb <- renderPlotly({
      st <- req(input$comb_stn); today <- as.Date(built)
      seen <- d$power |> filter(station == st, as.Date(hour_utc) >= today - 13) |> arrange(hour_utc) |> group_by(day = as.Date(hour_utc)) |>
        summarise(wh = sum(pv_w_mean * minutes / 60, na.rm = TRUE), hours = sum(minutes > 0, na.rm = TRUE),
                  soc = dplyr::last(soc_est_pct_end[is.finite(soc_est_pct_end)], default = NA_real_), .groups = "drop")
      ob <- tibble(day = seq(today - 13, today, by = "day")) |> left_join(seen, by = "day") |>
        mutate(wh = ifelse(coalesce(hours, 0) > 0, wh, NA))
      f <- fc$daily |> filter(station == st, day > today) |> arrange(day)
      use <- fc_st$use_wh[fc_st$station == st]
      from <- ob |> filter(is.finite(soc)) |> slice_tail(n = 1)   # the forecast lines start at the last reading
      fx <- c(from$day, f$day)
      lab <- function(x) format(x, "%a %d %b")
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
      p2 <- p2 |> layout(yaxis = list(title = "Solar (Wh per day)", range = c(0, top)))
      split <- paste(today, "12:00:00")
      subplot(p1, p2, nrows = 2, shareX = TRUE, titleY = TRUE, heights = c(0.48, 0.52), margin = 0.04) |>
        layout(barmode = "overlay", legend = list(orientation = "h", x = 0, y = 1.01, yanchor = "bottom"), margin = list(l = 50, r = 8, t = 8, b = 40),
               shapes = list(list(type = "line", xref = "x", yref = "paper", x0 = split, x1 = split, y0 = 0, y1 = 1,
                                  line = list(color = "#888888", width = 1, dash = "dot")))) |>
        config(displayModeBar = FALSE)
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
  output$temp <- renderPlotly(ggplotly(ggplot(d$power, aes(hour_utc, temp_c_mean, colour = station)) + geom_line() +
    geom_hline(yintercept = 2, linetype = 2, colour = "grey40") + scale_colour_manual(values = stn_cols) +
    labs(x = NULL, y = "C", colour = NULL) + theme_minimal()))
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
    s <- d$sysh |> mutate(day = as.Date(hour_utc)) |> group_by(station, day) |> summarise(pulses = sum(pulses, na.rm = TRUE), .groups = "drop")
    ggplotly(ggplot(s, aes(day, pulses, colour = station)) + geom_line() + scale_y_log10() + scale_colour_manual(values = stn_cols) +
      labs(x = NULL, y = "pulses (log)", colour = NULL) + theme_minimal())
  })
}
shinyApp(ui, server)
