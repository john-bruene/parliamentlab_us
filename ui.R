# ParliamentLab US - user interface.
#
# Shaped after the EU version: a plain title, a grey selector strip, and a step
# navbar. Each step's interface lives in its own module under R/.

library(shiny)
library(bslib)
library(plotly)

# Member names carry accents, and Voteview publishes them as UTF-8. Under a C
# or US-ASCII locale R renders those as escape sequences rather than letters,
# so a name like HERNANDEZ appears mangled in profiles and tables. Set a UTF-8
# locale before any data is read.
local({
  for (loc in c("en_US.UTF-8", "C.UTF-8", "UTF-8")) {
    if (suppressWarnings(Sys.setlocale("LC_CTYPE", loc)) != "") break
  }
})

source("R/parliament_local.R")
source("R/app_theme.R")
source("R/app_plots.R")
source("R/app_data.R")
source("R/measures.R")
source("R/clustering.R")
source("R/mod_home.R")
source("R/mod_explore.R")
source("R/mod_cluster.R")
source("R/mod_results.R")

.available <- available_congresses()
CONGRESS_CHOICES <- sort(unique(.available$congress), decreasing = TRUE)
names(CONGRESS_CHOICES) <- sprintf("%s Congress (%s)",
                                   vapply(CONGRESS_CHOICES, ordinal_congress, ""),
                                   vapply(CONGRESS_CHOICES, congress_years, ""))

fluidPage(
  theme = app_theme(),
  title = "ParliamentLab US",

  tags$head(tags$style(HTML("
    body { background:#ffffff; }
    .pl-title { font-size:30px; font-weight:400; padding:14px 4px 10px 4px; }
    .pl-selector { background:#f5f5f5; padding:10px 14px; }
    .pl-selector .form-group { margin-bottom:0; }
    .pl-selector label { font-weight:700; }
    .nav-tabs { background:#f8f9fa; border-bottom:1px solid #dee2e6; }
    .nav-tabs .nav-link { color:#6c757d; font-size:15px; }
    .nav-tabs .nav-link.active { color:#212529; font-weight:700; }
    .tab-content { padding-top:22px; }
  "))),

  div(class = "pl-title",
      "ParliamentLab US: A Cluster Analysis of Voting Behavior in the US Congress"),

  div(
    class = "pl-selector",
    fluidRow(
      column(4, selectInput("congress", "Congress:", choices = CONGRESS_CHOICES,
                            selected = max(CONGRESS_CHOICES), width = "100%")),
      column(3, radioButtons("chamber", "Chamber:",
                             choices = c("House", "Senate"),
                             selected = "House", inline = TRUE)),
      column(5, div(style = "padding-top:28px; color:#6c757d;",
                    "Switch Congress or chamber at any time."))
    )
  ),

  tabsetPanel(
    id = "main_tabs",
    tabPanel(icon("home"), home_ui("home")),
    tabPanel("Step 1: Explore", explore_ui("explore")),
    tabPanel("Step 2: Clustering", cluster_ui("cluster")),
    tabPanel("Step 3: Results", results_ui("results")),
    tabPanel(icon("book"), reference_ui("ref"))
  )
)
