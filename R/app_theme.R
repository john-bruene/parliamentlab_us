# Application theme, shared plotting helpers and the member profile card.
#
# Visual identity follows the EU version: a plain title bar, a grey selector
# strip, a step navbar, and pastel callout boxes carrying the explanatory text.
# The point is that the two projects should look like the same tool applied to
# a different parliament.

PARTY_COLOURS <- c(
  Democrat = "#1E6FB8",
  Republican = "#CE2D26",
  Independent = "#7A7A7A"
)

# Qualitative palette for groups, distinct from the party colours so a chart
# coloured by group is never mistaken for one coloured by party.
CLUSTER_COLOURS <- c(
  "#E8A33D", "#4C6EF5", "#12B886", "#D6336C", "#7048E8",
  "#1098AD", "#F76707", "#5C940D", "#C2255C", "#0B7285",
  "#845EF7", "#2B8A3E"
)

CHAMBER_ROWS <- c(House = 12L, Senate = 6L)

# Callout backgrounds, matching the EU version's palette.
CALLOUT_LAVENDER <- "#E8E6F5"
CALLOUT_CREAM <- "#FDF0DC"
CALLOUT_GREEN <- "#D9F0D9"
CALLOUT_BLUE <- "#D8E8F7"


app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bootswatch = "flatly",
    base_font = bslib::font_google("Source Sans 3"),
    heading_font = bslib::font_google("Source Sans 3"),
    primary = "#1E4C7A"
  )
}


#' Pastel callout box, the EU version's main explanatory device.
callout <- function(..., background = CALLOUT_LAVENDER) {
  shiny::div(
    style = sprintf(
      "background:%s; border-radius:6px; padding:14px 18px; margin-bottom:14px;
       text-align:justify; line-height:1.5;", background
    ),
    ...
  )
}


#' Rounded instruction panel used on the home page.
mode_panel <- function(title, ..., background = CALLOUT_GREEN) {
  shiny::div(
    style = sprintf(
      "background:%s; border-radius:22px; padding:20px 26px; height:100%%;",
      background
    ),
    shiny::h4(shiny::tags$em(title),
              style = "border-bottom:2px solid rgba(0,0,0,0.25);
                       padding-bottom:6px; margin-bottom:14px;"),
    ...
  )
}


theme_parliamentlab <- function(base_size = 13) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 3),
      plot.subtitle = ggplot2::element_text(colour = "grey35"),
      plot.caption = ggplot2::element_text(colour = "grey45", hjust = 0),
      legend.position = "bottom"
    )
}


ordinal_congress <- function(n) {
  suffix <- if (n %% 100 %in% 11:13) "th" else {
    switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  }
  paste0(n, suffix)
}


congress_years <- function(n) {
  start <- 1789 + (n - 1) * 2
  sprintf("%d-%d", start, start + 1)
}


#' Named colour vector for a set of group labels.
group_palette <- function(labels) {
  labels <- sort(unique(labels[!is.na(labels)]))
  out <- rep(CLUSTER_COLOURS, length.out = length(labels))
  names(out) <- labels
  out
}


# ── Member profile ───────────────────────────────────────────────────────────

#' Web path to a member's portrait, or NULL when none was downloaded.
#'
#' Portraits live in www/portraits and are fetched by
#' scripts/download_portraits.R. Members without one are normal, especially in
#' earlier Congresses.
portrait_src <- function(bioguide_id) {
  if (is.null(bioguide_id) || is.na(bioguide_id) || !nzchar(bioguide_id)) {
    return(NULL)
  }
  rel <- file.path("portraits", paste0(bioguide_id, ".jpg"))
  if (file.exists(file.path("www", rel))) rel else NULL
}


#' Placeholder shown when a member has no portrait.
portrait_placeholder <- function() {
  shiny::div(
    style = "width:150px; aspect-ratio:225/275; display:flex; align-items:center;
             justify-content:center; background:#f0f0f0; border:1px solid #ddd;
             border-radius:4px; color:#888; font-size:12px; text-align:center;",
    "No photo available"
  )
}


#' One labelled row of the profile card.
profile_row <- function(label, value) {
  if (is.null(value) || (length(value) == 1L && is.na(value))) return(NULL)
  shiny::tags$p(
    style = "margin-bottom:4px;",
    shiny::tags$strong(paste0(label, ": ")), value
  )
}


#' Profile card for one member.
#'
#' @param m Single-row data.table of member attributes.
member_profile <- function(m) {
  if (is.null(m) || nrow(m) == 0L) {
    return(shiny::div(
      style = "color:#6c757d;",
      shiny::h5("No member selected"),
      shiny::p("Click any point in a chart to see who it is.")
    ))
  }
  m <- m[1]
  src <- portrait_src(m$bioguide_id)

  district <- if (!is.null(m$district_code) && !is.na(m$district_code)) {
    if (m$district_code == 0) "At large" else as.character(m$district_code)
  } else NULL

  shiny::tagList(
    shiny::h5(m$bioname, style = "margin-bottom:10px;"),
    if (!is.null(src)) {
      shiny::tags$img(src = src, width = "150px",
                      style = "border-radius:4px; margin-bottom:10px;", alt = "")
    } else portrait_placeholder(),
    shiny::div(
      style = sprintf("display:inline-block; padding:2px 10px; border-radius:10px;
                       background:%s; color:white; font-size:13px;
                       margin-bottom:10px;",
                      PARTY_COLOURS[[m$party_name]] %||% "#7A7A7A"),
      m$party_name
    ),
    profile_row("State", m$state_abbrev),
    profile_row("District", district),
    profile_row("Group", m$cluster_label),
    profile_row("Position this Congress",
                if (!is.na(m$nokken_poole_dim1)) round(m$nokken_poole_dim1, 3)),
    profile_row("Career position",
                if (!is.na(m$nominate_dim1)) round(m$nominate_dim1, 3)),
    profile_row("Votes cast",
                if (!is.null(m$participation) && !is.na(m$participation)) {
                  sprintf("%.0f%% of roll calls", m$participation * 100)
                }),
    if (!is.null(m$born) && !is.na(m$born)) {
      profile_row("Born", as.integer(m$born))
    }
  )
}


`%||%` <- function(a, b) if (is.null(a) || is.na(a)) b else a
