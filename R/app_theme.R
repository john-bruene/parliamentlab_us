# Application theme and shared plotting helpers.
#
# Colour and typography decisions live here so the modules stay about content.

PARTY_COLOURS <- c(
  Democrat = "#1E6FB8",
  Republican = "#CE2D26",
  Independent = "#7A7A7A"
)

# Qualitative palette for cluster labels. Deliberately distinct from the party
# colours, so a chart coloured by cluster is never mistaken for one coloured by
# party.
CLUSTER_COLOURS <- c(
  "#4C6EF5", "#F59F00", "#12B886", "#E8590C", "#7048E8",
  "#1098AD", "#D6336C", "#5C940D", "#C2255C", "#495057",
  "#0B7285", "#A61E4D"
)

CHAMBER_ROWS <- c(House = 12L, Senate = 6L)


#' Application theme.
app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bootswatch = "flatly",
    base_font = bslib::font_google("Source Sans 3"),
    heading_font = bslib::font_google("Source Serif 4"),
    primary = "#1E4C7A"
  )
}


#' Shared ggplot theme.
theme_parliamentlab <- function(base_size = 13) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2),
      plot.subtitle = ggplot2::element_text(colour = "grey35"),
      plot.caption = ggplot2::element_text(colour = "grey45", hjust = 0),
      legend.position = "bottom"
    )
}


#' Colour scale for cluster labels.
cluster_scale <- function(labels) {
  labels <- sort(unique(labels[!is.na(labels)]))
  values <- rep(CLUSTER_COLOURS, length.out = length(labels))
  names(values) <- labels
  ggplot2::scale_colour_manual(values = values, na.value = "grey80",
                               name = "Group")
}


#' Ordinal name of a Congress, e.g. 119 -> "119th".
ordinal_congress <- function(n) {
  suffix <- if (n %% 100 %in% 11:13) "th" else {
    switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  }
  paste0(n, suffix)
}


#' Calendar years covered by a Congress.
#'
#' The nth Congress convenes in January of the year given by this arithmetic and
#' sits for two years.
congress_years <- function(n) {
  start <- 1789 + (n - 1) * 2
  sprintf("%d-%d", start, start + 1)
}


#' Seating chart for one chamber.
#'
#' Uses the local seating geometry copied from the EU version, which is the one
#' piece of code genuinely shared between the two projects.
#'
#' @param members data.table with party_name and a colouring column.
#' @param colour_by Column name to colour seats by.
#' @param chamber "House" or "Senate".
#' @param palette Named colour vector.
seating_plot <- function(members, colour_by, chamber, palette) {
  members <- members[!is.na(get(colour_by))]
  if (nrow(members) == 0L) return(empty_plot("No members to display"))

  # Order left to right by party, then by first-dimension position within party,
  # so the chart reads as a political spectrum rather than an arbitrary order.
  members <- members[order(
    factor(party_name, levels = c("Democrat", "Independent", "Republican")),
    nokken_poole_dim1
  )]

  # One row per member with a seat each, which is how the EU version calls this.
  # The frame must carry more than one column: parliament_data_local() subsets
  # with `[i, ]`, which would drop a single-column frame to a vector.
  seats <- data.frame(
    seat_group = as.character(members[[colour_by]]),
    member = members$bioname,
    stringsAsFactors = FALSE
  )

  layout <- parliament_data_local(
    election_data = seats,
    parl_rows = CHAMBER_ROWS[[chamber]],
    type = "semicircle",
    party_seats = rep(1L, nrow(seats))
  )

  layout$seat_group <- factor(layout$seat_group,
                              levels = unique(seats$seat_group))

  ggplot2::ggplot(layout, ggplot2::aes(x = x, y = y, colour = seat_group)) +
    geom_parliament_seats_local(size = if (chamber == "House") 2.6 else 5) +
    ggplot2::scale_colour_manual(values = palette, na.value = "grey80",
                                 name = NULL) +
    ggplot2::coord_equal() +
    theme_ggparliament_local(legend = TRUE)
}


#' Placeholder used when a panel has nothing to show.
empty_plot <- function(message) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = message,
                      colour = "grey40", size = 5) +
    ggplot2::theme_void()
}


#' Standard caption naming the source and the active filter.
source_caption <- function(threshold, rollcalls_included = NULL,
                           rollcalls_total = NULL) {
  base <- "Source: Voteview (UCLA), roll-call records."
  if (threshold <= 0) {
    filter_note <- "All recorded votes included."
  } else {
    filter_note <- sprintf(
      "Votes with under %.0f%% of those voting on the losing side excluded.",
      threshold * 100
    )
  }
  counts <- if (!is.null(rollcalls_included) && !is.null(rollcalls_total)) {
    sprintf(" %d of %d votes retained.", rollcalls_included, rollcalls_total)
  } else ""
  paste0(base, " ", filter_note, counts)
}
