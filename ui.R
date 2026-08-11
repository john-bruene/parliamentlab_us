# ParliamentLab US - user interface.
#
# Thin assembly only. Each tab's interface lives in its own module under R/,
# so this file stays readable; the EU version's single 115 KB ui.R is the thing
# being avoided. See CLAUDE.md, "Layout".

library(shiny)
library(bslib)

source("R/parliament_local.R")
source("R/app_theme.R")
source("R/app_data.R")
source("R/measures.R")
source("R/clustering.R")
source("R/mod_reference.R")
source("R/mod_exploration.R")
source("R/mod_clustering.R")
source("R/mod_diagnostics.R")
source("R/mod_timeline.R")

.available <- available_congresses()
CONGRESS_CHOICES <- sort(unique(.available$congress), decreasing = TRUE)

fluidPage(
  theme = app_theme(),
  title = "ParliamentLab US",

  tags$head(tags$style(HTML("
    .app-header { padding: 0.75rem 1rem 0.25rem 1rem; }
    .app-header h2 { margin-bottom: 0; font-weight: 600; }
    .app-header .subtitle { color: #6c757d; font-size: 0.95rem; }
    .control-bar { background:#f4f6f8; border-radius:0.5rem;
                   padding:0.6rem 1rem; margin:0.5rem 0 1rem 0; }
    .control-bar .form-group { margin-bottom: 0; }
  "))),

  div(
    class = "app-header",
    h2("ParliamentLab US"),
    div(class = "subtitle",
        "Roll-call voting in the US Congress, 103rd to present")
  ),

  div(
    class = "control-bar",
    fluidRow(
      column(
        3,
        selectInput("congress", "Congress", choices = CONGRESS_CHOICES,
                    selected = max(CONGRESS_CHOICES))
      ),
      column(
        2,
        radioButtons("chamber", "Chamber", choices = c("House", "Senate"),
                     selected = "House", inline = TRUE)
      ),
      column(
        7,
        sliderInput(
          "threshold",
          "Exclude votes with less than this share on the losing side",
          min = 0, max = 0.20, value = 0, step = 0.01,
          width = "100%", post = "", ticks = FALSE
        )
      )
    )
  ),

  navset_tab(
    id = "main_tabs",
    nav_panel("Introduction", introduction_ui("intro")),
    nav_panel("Explore a Congress", exploration_ui("explore")),
    nav_panel("Groups within parties", clustering_ui("cluster")),
    nav_panel("Diagnostics", diagnostics_ui("diag")),
    nav_panel("Over time", timeline_ui("time")),
    nav_panel("Reference", reference_ui("ref"))
  )
)
