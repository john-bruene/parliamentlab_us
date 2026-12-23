# R/politicians.R
#
# "Who is that?" Every point in every chart carries the member's bioguide id.
# Clicking one sends it to input$member_click, and server.R opens the card
# built here.

PARTY_COLORS <- c("Democrat" = "#2166ac", "Republican" = "#c0392b", "Independent" = "#7a7a7a")

# Points colored by `color`, each one clickable. `data` needs Name, bioguide,
# Party and District.
member_plot <- function(data, x, y, color, palette = NULL, title = NULL,
                        xlab = NULL, ylab = NULL, size = 1.6) {
  data <- data[is.finite(data[[x]]) & is.finite(data[[y]]), , drop = FALSE]
  data$.tip <- sprintf("<b>%s</b><br>%s, %s%s", data$Name, data$Party, data$District,
                       if ("Cluster" %in% names(data)) paste0("<br>Cluster ", data$Cluster) else "")
  p <- ggplot2::ggplot(data, ggplot2::aes(.data[[x]], .data[[y]], color = .data[[color]])) +
    suppressWarnings(ggplot2::geom_point(ggplot2::aes(text = .tip, key = bioguide), size = size, alpha = 0.85)) +
    ggplot2::labs(title = title, x = xlab, y = ylab, color = color) +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 16, face = "bold"))
  if (!is.null(palette)) p <- p + ggplot2::scale_color_manual(values = palette)
  p
}

# Set by www/mobile.js
on_phone <- function() {
  session <- shiny::getDefaultReactiveDomain()
  !is.null(session) && identical(session$input$phone, "yes")
}

# ggplot -> plotly, with the click wired up and the zoom tools out of the way.
# On a phone the titles shrink and the legend moves below, so the points get the width.
clickable <- function(p, legend = TRUE, phone = on_phone()) {
  g <- if (inherits(p, "plotly")) p else plotly::ggplotly(p, tooltip = "text")
  g <- plotly::layout(g, showlegend = legend, dragmode = FALSE,
                      xaxis = list(fixedrange = TRUE), yaxis = list(fixedrange = TRUE),
                      hoverlabel = list(align = "left"))
  if (phone && !inherits(p, "plotly"))
    g <- plotly::layout(g, title = list(font = list(size = 15)), margin = list(l = 45, r = 8),
                        xaxis = list(title = list(font = list(size = 12))),
                        yaxis = list(title = list(font = list(size = 12))),
                        legend = list(orientation = "h", x = 0, y = -0.3, font = list(size = 11), title = list(text = "")))
  g <- plotly::config(g, displayModeBar = FALSE, scrollZoom = FALSE)
  htmlwidgets::onRender(g, "function(el) {
    // Scrolling past a chart with a finger is not a click, and neither is the
    // mouse click that a touch screen sends after a tap it has already reported.
    var from = null, swiped = false, last = 0;
    el.addEventListener('touchstart', function(e) { from = e.touches[0]; swiped = e.touches.length > 1; }, {capture: true, passive: true});
    el.addEventListener('touchmove', function(e) {
      var t = e.touches[0];
      if (from && Math.abs(t.clientX - from.clientX) + Math.abs(t.clientY - from.clientY) > 10) swiped = true;
    }, {capture: true, passive: true});
    el.addEventListener('pointerdown', function(e) { if (e.pointerType === 'mouse') swiped = false; }, true);
    el.on('plotly_click', function(e) {
      if (swiped || Date.now() - last < 600) return;
      last = Date.now();
      var pt = e.points[0], k = pt.data.key;
      if (Array.isArray(k)) k = k[pt.pointNumber];
      if (Array.isArray(k)) k = k[0];
      if (k) Shiny.setInputValue(el.id === 'parliamentPlot' ? 'seat_click' : 'member_click', k, {priority: 'event'});
    });
  }")
}

# A histogram in which every member is one square. Same shape as a bar chart,
# but each square is somebody. `width` is the room for the bars in pixels.
member_histogram <- function(data, var, label, palette = PARTY_COLORS, bins = 44, width = 600) {
  d <- data[is.finite(as.numeric(data[[var]])), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  v <- as.numeric(d[[var]])
  r <- range(v)
  step <- if (diff(r) > 0) diff(r) / bins else 1
  # Whole-number measures (age) get whole-number bins
  if (all(v == round(v)) && diff(r) <= 90) step <- max(1, round(step))
  d$bin <- r[1] + (floor((v - r[1]) / step + 1e-9) + 0.5) * step
  d <- d[order(d$bin, match(d$Party, names(palette)), v), ]
  d$row <- stats::ave(d$bin, d$bin, FUN = seq_along)
  d$tip <- sprintf("<b>%s</b><br>%s, %s<br>%s: %s", d$Name, d$Party, d$District, label,
                   format(round(as.numeric(d[[var]]), 2), trim = TRUE))
  plotly::plot_ly(d, x = ~bin, y = ~row, color = ~factor(Party, names(palette)), colors = palette,
                  key = ~bioguide, text = ~tip, hoverinfo = "text", type = "scatter", mode = "markers",
                  marker = list(symbol = "square", size = max(3, min(9, 330 / max(d$row), width / bins)),
                                line = list(width = 0.5, color = "white"))) |>
    plotly::layout(xaxis = list(title = label, zeroline = FALSE),
                   yaxis = list(title = "Number of members", zeroline = FALSE, rangemode = "tozero"),
                   legend = list(orientation = "h", x = 0.5, xanchor = "center", y = 1.08))
}

state_flag <- function(code) {
  f <- sprintf("state_flags/%s.png", tolower(code))
  if (length(code) == 1 && !is.na(code) && file.exists(file.path("www", f)))
    shiny::tags$img(src = f, width = "24px", alt = "", style = "border:1px solid #ddd; margin-right:5px;")
}

politician_photo <- function(m) {
  if (!is.na(m$Photo) && file.exists(file.path("www", m$Photo)))
    shiny::tags$img(src = m$Photo, class = "pol-photo", alt = paste("Portrait of", m$Name))
  else shiny::tags$div(class = "pol-nophoto", "No photo available")
}

politician_facts <- function(m) shiny::tagList(
  shiny::tags$p(shiny::tags$span(class = "pol-badge", style = paste0("background:", PARTY_COLORS[[m$Party]]), m$Party)),
  shiny::tags$p(shiny::strong("State: "), state_flag(m$StateCode), m$State),
  shiny::tags$p(shiny::strong(if (m$title == "Senator") "Seat: " else "District: "), m$District),
  shiny::tags$p(shiny::strong("Age: "), if (is.na(m$Age)) "unknown" else m$Age),
  shiny::tags$p(shiny::strong("Years in Congress: "), if (m$Experience < 0.1) "first term" else m$Experience)
)

# One line of the metrics table: the member, their party, the chamber.
metric_row <- function(label, m, all, var, fmt) {
  if (!var %in% names(all) || is.na(m[[var]])) return(NULL)
  mid <- function(v) fmt(stats::median(v, na.rm = TRUE))
  shiny::tags$tr(shiny::tags$td(label), shiny::tags$td(class = "num", shiny::strong(fmt(m[[var]]))),
                 shiny::tags$td(class = "num", mid(all[[var]][all$Party == m$Party])),
                 shiny::tags$td(class = "num", mid(all[[var]])))
}

politician_card <- function(m, all, plot_id) {
  pct <- function(v) sprintf("%.0f%%", 100 * v)
  num <- function(v) sprintf("%.2f", v)
  int <- function(v) format(round(v), big.mark = ",", trim = TRUE)
  shiny::tagList(
    shiny::tags$div(class = "pol-head", politician_photo(m), shiny::tags$div(
      politician_facts(m),
      if ("Cluster" %in% names(m) && !is.na(m$Cluster))
        shiny::tags$p(shiny::strong("Cluster: "), as.character(m$Cluster)))),
    shiny::tags$table(class = "pol-table",
      shiny::tags$tr(shiny::tags$th("In this Congress"), shiny::tags$th(style = "text-align:right", m$Name),
                     shiny::tags$th(style = "text-align:right", paste0("Typical ", m$Party)),
                     shiny::tags$th(style = "text-align:right", "Whole chamber")),
      metric_row("Position, -1 liberal to +1 conservative", m, all, "NP1", num),
      metric_row("Votes attended", m, all, "Attendance_Score", pct),
      metric_row("Votes with their party", m, all, "loyalty_score", pct),
      metric_row("Bills written", m, all, "BILLS", int),
      metric_row("Bills co-signed", m, all, "COSPONSORED", int),
      metric_row("Bills that became law", m, all, "LAWS", int)),
    shiny::plotOutput(plot_id, height = "210px"),
    shiny::tags$p(shiny::tags$a(href = m$CV, target = "_blank", "Official biography"))
  )
}

# Position term by term, against the middle of both parties
career_plot <- function(id, name, chamber, careers, trend) {
  own <- careers[careers$bioguide == id & careers$Chamber == chamber, ]
  mid <- trend[trend$Chamber == chamber & trend$Score == "NP1", ]
  ggplot2::ggplot(mid, ggplot2::aes(Year, median, color = Party)) +
    ggplot2::geom_line(linewidth = 0.8, alpha = 0.45) +
    ggplot2::geom_line(data = own, ggplot2::aes(y = NP1), color = "black", linewidth = 1) +
    ggplot2::geom_point(data = own, ggplot2::aes(y = NP1), color = "black", size = 2.6) +
    ggplot2::scale_color_manual(values = PARTY_COLORS) +
    ggplot2::scale_x_continuous(breaks = seq(2001, 2025, 4)) +
    ggplot2::labs(title = "Position over time", x = NULL, y = NULL,
                  subtitle = paste0("Black: ", name, ". Colored: the middle of each party.")) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "none", panel.grid.minor = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold"))
}
