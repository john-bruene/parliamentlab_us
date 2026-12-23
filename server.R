library(shiny)
library(DT)
library(ggplot2)
library(dplyr)
library(cluster)
library(clusterCrit)
library(sortable)
library(plotly)
library(umap)
library(dbscan)
library(FactoMineR)
library(packcircles)
library(ggiraph)
library(sf)
library(reactable)
library(tidyr)
library(sparkline)
library(scales)
library(gridExtra)

# Show visitors a generic error message instead of raw R errors,
# which can leak file paths and internals on the public site
options(shiny.sanitize.errors = TRUE)

# Names like Luján and Velázquez need a UTF-8 locale; some hosts start R in "C"
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  for (loc in c("en_US.UTF-8", "C.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) break
}

# Null-coalescing operator (available in R 4.4+, replicated here for safety)
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b

source("R/parliament_local.R")   # seating plan and waffle chart
source("R/mca_specific.R")       # MCA with absences set aside
source("R/scaling.R")            # UMAP and MCA on the votes
source("R/members.R")            # the member table and cluster numbering
source("R/politicians.R")        # clickable charts and the politician card

# ── Data loading ─────────────────────────────────────────────────────────────
# Built by scripts/build_app_data.R and scripts/precompute_all.R. The small
# tables are read once at startup. The vote tables are read when someone first
# opens a term, then shared by every session in this R process; they are
# read-only after load.
STATES        <- readRDS("data/states.rds")
CAREERS       <- readRDS("data/careers.rds")
TREND         <- readRDS("data/trend.rds")
best_defaults <- readRDS("data/best_defaults.rds")
five_thirty   <- read.csv("www/clustered_congress.csv")

.data_cache <- new.env(parent = emptyenv())

load_term <- function(key) {
  if (is.null(.data_cache[[key]])) .data_cache[[key]] <- readRDS(paste0("data/", key, "_umap.rds"))
  .data_cache[[key]]
}

load_votes_meta <- function(key) {
  if (is.null(.data_cache$votes_meta)) {
    meta <- readRDS("data/votes_meta.rds")
    .data_cache$votes_meta <- split(meta, meta$Key)
  }
  .data_cache$votes_meta[[key]]
}

.congress_label <- function(key) sprintf("%sth Congress (%d–%d), %s", substring(key, 2),
  1787L + 2L * as.integer(substring(key, 2)), 1788L + 2L * as.integer(substring(key, 2)),
  if (startsWith(key, "H")) "House" else "Senate")

ACTIVITY_COLS <- c("BILLS", "RESOLUTIONS", "COSPONSORED", "AMENDMENTS", "PASSED", "LAWS")
VOTE_COLS     <- c("Party", "State", "District")
BIO_COLS      <- c("title", "birthdate", "Gender", "CV")

# Topics that can have a score; which ones do depends on the Congress
TOPICS <- c("Economy", "Budget", "Healthcare", "Defense", "Foreign Policy", "Energy Environment",
            "Justice", "Immigration", "Social", "Agriculture", "Transport", "Government")
topic_col <- function(topic) paste0(gsub(" ", "_", topic), "_Score")

# What Step 3 offers, in plain words
EXPLORE_VARS <- c(
  "Position (this Congress)" = "NP1", "Position (whole career)" = "DW1",
  "Votes with own party" = "loyalty_score", "On the winning side" = "Winning_Score",
  "Attendance" = "Attendance_Score", "Activity" = "Activity_Index",
  "Age" = "Age_At_Start", "Years in Congress" = "Experience_at_Start",
  setNames(topic_col(TOPICS), paste("Yea votes:", TOPICS)))

SEAT_ORDER   <- c("Democrat" = 1, "Independent" = 2, "Republican" = 3)

placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 5, color = "grey45", lineheight = 1.4) +
    theme_void()
}


shinyServer(function(input, output, session) {

  # Congress and chamber together name a term: "H119" is the 119th House
  selected_term <- reactive({
    req(input$congress, input$chamber)
    paste0(input$chamber, input$congress)
  })
  chamber_name <- reactive(if (startsWith(selected_term(), "H")) "House" else "Senate")
  data_react   <- reactive(load_term(selected_term()))
  # Set by www/mobile.js. Phones get the same charts, drawn for a narrow screen.
  is_phone     <- reactive(on_phone())
  position_label <- reactive(if (is_phone()) "Liberal  <  position  >  Conservative"
                             else "More liberal  <  voting position  >  More conservative")

  # ── Who is that? ───────────────────────────────────────────────────────────
  # One handler for every chart in the app.
  open_politician <- function(id) {
    all <- current_members()
    m <- all[all$bioguide %in% id, , drop = FALSE]
    # The FiveThirtyEight example in Step 1 is the 118th House, whatever is selected above
    side <- chamber_name()
    if (!nrow(m)) {
      all <- member_frame(load_term("H118"))
      m <- all[all$bioguide %in% id, , drop = FALSE]
      side <- "House"
    }
    if (!nrow(m)) return(invisible())
    output$careerPlot <- renderPlot(career_plot(m$bioguide, m$Name, side, CAREERS, TREND))
    showModal(modalDialog(politician_card(m, all, "careerPlot"), title = m$Name,
                          easyClose = TRUE, footer = modalButton("Close")))
  }
  observeEvent(input$member_click, open_politician(input$member_click))

  # The members of this term with whatever clusters and maps are current
  current_members <- reactive(datasets$members %||% member_frame(data_react()))

  clusterPlotObject <- reactiveVal(NULL)
  finalClusterPlotObject <- reactiveVal(NULL)

  # Shows a placeholder until the first clustering run
  output$clusterPlot <- renderPlotly({
    obj <- clusterPlotObject()
    if (is.null(obj)) return(clickable(placeholder_plot("Select a clustering method\nand press Run"), legend = FALSE))
    clickable(obj)
  })

  generateClusterPlot <- function(data, clustering_columns, method_name, num_clusters) {
    plot_title <- if (method_name == "HDBSCAN") paste("HDBSCAN with minPts =", num_clusters)
                  else paste(method_name, "with", num_clusters, "Clusters")
    member_plot(data[!is.na(data$Cluster), ], clustering_columns[1], clustering_columns[2], "Cluster",
                title = plot_title, xlab = "Dimension 1", ylab = "Dimension 2")
  }

  output$downloadPlots <- downloadHandler(
    filename = function() "plots.pdf",
    content = function(file) {
      req(clusterPlotObject(), finalClusterPlotObject())
      pdf(file, width = 16.54, height = 5.84)
      # on.exit so the device closes even if grid.arrange() fails
      on.exit(dev.off(), add = TRUE)
      suppressWarnings(grid.arrange(finalClusterPlotObject(), clusterPlotObject(), ncol = 2))
    }
  )

  ####################
  ### DATA PREPARATION ###

  datasets <- reactiveValues(
    members = NULL,            # member table with current maps and clusters
    mergedData = NULL,
    cleanedData = NULL,
    engineeredData = NULL,
    transformedData = NULL,
    variable_contributions = NULL
  )

  preview_cols <- c("full", "title", VOTE_COLS, "X1", "X2", "X3", "birthdate", "Gender", "CV", ACTIVITY_COLS)

  observeEvent(input$mergeDatasets, {
    d <- data_react()
    parts <- list(
      "Voteview (votes)"   = c("full", VOTE_COLS, grep("^X[0-9]+$", names(d), value = TRUE)),
      "Biographies"        = c("full", BIO_COLS),
      "GovInfo (activity)" = c("full", ACTIVITY_COLS))
    chosen <- parts[input$datasetsToMerge]
    if (!length(chosen)) {
      showNotification("Pick at least one dataset.", type = "warning")
      return(NULL)
    }
    mergedData <- Reduce(function(a, b) merge(a, b, by = "full", all.x = TRUE),
                         lapply(unname(chosen), function(cols) d[, cols]))
    datasets$mergedData <- mergedData
    datasets$cleanedData <- mergedData
  })

  output$mergedDataPreview <- DT::renderDataTable({
    validate(need(datasets$mergedData, "Press Generate Dataset to combine the sources."))
    datasets$mergedData %>% select(any_of(preview_cols))
  }, options = list(scrollX = TRUE))

  ### Data Cleaning ###

  output$naReplaceChoices <- renderUI({
    if (!is.null(datasets$mergedData)) {
      checkboxGroupInput("replaceNAColumns", "Replace NA with 0 in:",
                         choices = intersect(preview_cols, names(datasets$mergedData)),
                         selected = intersect(ACTIVITY_COLS, names(datasets$mergedData)))
    } else {
      p("No dataset yet. Press Generate Dataset in the Data Merging tab first.")
    }
  })

  observeEvent(input$replaceNAWithZero, {
    if (!is.null(datasets$cleanedData) && !is.null(input$replaceNAColumns)) {
      datasets$cleanedData <- datasets$cleanedData %>%
        mutate(across(any_of(input$replaceNAColumns) & where(is.numeric), ~ replace(., is.na(.), 0)))
    }
  })

  # Apply NA Rules (for rows and columns)
  observeEvent(input$applyNARules, {
    if (!is.null(datasets$cleanedData)) {
      d <- datasets$cleanedData
      d <- d[rowSums(is.na(d)) <= input$naThreshold * ncol(d), ]
      d <- d[, colSums(is.na(d)) <= input$naThreshold * nrow(d)]
      datasets$cleanedData <- d
    }
  })

  output$cleanedDataPreview <- DT::renderDataTable({
    req(datasets$cleanedData)
    datasets$cleanedData %>% select(any_of(preview_cols))
  }, options = list(scrollX = TRUE))

  # Plot missing values (only for columns with missing data)
  output$missingValuesPlot <- renderPlot({
    req(datasets$cleanedData)
    missing_count <- colSums(is.na(datasets$cleanedData))
    columns_with_na <- missing_count[missing_count > 0]
    if (length(columns_with_na) > 0) {
      barplot(columns_with_na, las = 2, col = "lightblue",
              main = "Missing Values per Variable", ylab = "Number of Missing Values")
    } else {
      plot.new()
      title(main = "No Missing Values")
    }
  })

  ##########################

  explanations <- list(
    "Loyalty Index" = div(
      h5(strong("Loyalty Score Formula:")),
      p("How often a member votes the way most of their party votes. Absences are ignored. Independents are compared with the party they caucus with."),
      withMathJax(p("$$ Loyalty~Score = \\frac{Votes~with~Party}{Votes~Cast} $$"))
    ),
    "Attendance Rate" = div(
      h5(strong("Attendance Rate Formula:")),
      p("How many of the roll calls held while they were in office a member took part in."),
      withMathJax(p("$$ Attendance~Rate = \\frac{Votes~Cast}{Roll~Calls~while~in~Office} $$"))
    ),
    "Experience" = div(
      h5(strong("Experience Formula:")),
      p("Years served in the House and Senate before this Congress began."),
      withMathJax(p("$$ Experience = \\sum Years~in~Office~before~this~Congress $$"))
    ),
    "Activity Index" = div(
      h5(strong("Activity Index Formula:")),
      p("Bills and resolutions written, bills co-signed, amendments offered, bills passed and laws made. Each is compared with the chamber average, then averaged. For the 107th Congress only bills written, passed and enacted are available."),
      withMathJax(p("$$ Activity~Index = scale \\left( \\frac{1}{n} \\sum scale(Activity~Types) \\right) $$"))
    ),
    "Winning Index" = div(
      h5(strong("Winning Score Formula:")),
      p("Runs from -1, always on the losing side, to +1, always on the winning side."),
      withMathJax(p("$$ Winning~Score = \\frac{Votes~with~Majority - Votes~against~Majority}{Votes~Cast} $$"))
    ),
    "Age" = div(
      h5(strong("Age Formula:")),
      p("Age on the day the Congress convened."),
      withMathJax(p("$$ Age = Start~of~Congress - Date~of~Birth $$"))
    ),
    "Topic Scores" = div(
      h5(strong("Topic Scores Formula:")),
      p("How often a member voted yea on the final votes in a policy area. Voting yea means supporting what the majority brought to the floor, so the parties swap places when control of the chamber changes."),
      withMathJax(p("$$ Topic~Score = \\frac{Yea~Votes~on~Topic}{Votes~Cast~on~Topic} $$")),
      p("You can choose the topic scores you want to create. Topics with fewer than three final votes in a Congress are left out."),
      checkboxGroupInput("topicColumns", "Choose topics:", choices = TOPICS, selected = TOPICS[1:6])
    )
  )

  # List to store names of engineered features
  engineered_features <- reactiveVal(c())

  observeEvent(input$applyFeatureEngineering, {
    if (is.null(datasets$cleanedData)) {
      showNotification("Press Generate Dataset in the Data Merging tab first.", type = "warning")
      return()
    }
    source_data <- data_react()
    engineeredData <- datasets$cleanedData
    rows <- match(engineeredData$full, source_data$full)

    feature_cols <- c("Loyalty Index" = "loyalty_score", "Attendance Rate" = "Attendance_Score",
                      "Experience" = "Experience_at_Start", "Activity Index" = "Activity_Index",
                      "Winning Index" = "Winning_Score", "Age" = "Age_At_Start")
    added <- c()
    for (feature in intersect(names(feature_cols), input$featureEngineeringOptions)) {
      name <- gsub(" ", "_", feature)
      engineeredData[[name]] <- source_data[[feature_cols[[feature]]]][rows]
      added <- c(added, name)
    }
    if ("Topic Scores" %in% input$featureEngineeringOptions) {
      for (name in topic_col(input$topicColumns %||% TOPICS[1:6])) {
        v <- source_data[[name]][rows]
        if (all(is.na(v))) next          # too few votes on it in this Congress
        engineeredData[[name]] <- v
        added <- c(added, name)
      }
    }
    datasets$engineeredData <- engineeredData
    engineered_features(added)
  })

  feature_select <- function(id) renderUI({
    f <- engineered_features()
    if (!length(f)) return(NULL)
    selectInput(id, "Variable to Visualize:", choices = f, selected = if ("Age" %in% f) "Age" else f[1])
  })
  output$variableSelectorUI  <- feature_select("selectedVariable")
  output$variableSelectorUI1 <- feature_select("selectedVariable1")

  output$featureExplanation <- renderUI({
    selected <- input$featureEngineeringOptions
    if (length(selected)) unname(explanations[selected])
    else p("Please select one or more features to view their explanations.")
  })

  feature_hist <- function(data, var, what, col) {
    v <- data[[var]]
    if (is.numeric(v) && any(is.finite(v))) {
      hist(v, main = paste(what, "of", gsub("_", " ", var)), xlab = gsub("_", " ", var), col = col, border = "black")
    } else if (is.factor(v)) {
      barplot(table(v), main = paste("Binned Distribution of", gsub("_", " ", var)), col = col, border = "black")
    } else {
      plot.new()
      title(main = paste(var, "cannot be plotted"))
    }
  }

  output$featureDistributionPlot <- renderPlot({
    req(input$selectedVariable1, datasets$engineeredData)
    feature_hist(datasets$engineeredData, input$selectedVariable1, "Distribution", "skyblue")
  })

  ### Data Transformation ###

  bins <- list(
    noChanges = "Drag variables that require no changes here",
    standardScaling = "Drag variables to apply Standard Scaling",
    minMaxScaling = "Drag variables to apply Min-Max Scaling",
    logScaling = "Drag variables to apply Log Scaling",
    binning = "Drag variables to apply Binning")

  # `where`: feature name -> bin
  fill_bins <- function(where) {
    lapply(names(bins), function(bin) {
      labels <- names(where)[where == bin]
      output[[paste0(bin, "BinUI")]] <- renderUI(rank_list(
        text = bins[[bin]], labels = if (length(labels)) labels else NULL,
        input_id = paste0(bin, "Bin"), options = sortable_options(group = "transformGroup")))
    })
  }

  observeEvent(engineered_features(), {
    f <- engineered_features()
    fill_bins(setNames(rep("noChanges", length(f)), f))
  })

  observeEvent(input$applyRecommended, {
    f <- engineered_features()
    where <- setNames(rep("minMaxScaling", length(f)), f)     # topic scores
    known <- c(Attendance_Rate = "noChanges", Age = "noChanges", Experience = "logScaling",
               Loyalty_Index = "standardScaling", Winning_Index = "standardScaling",
               Activity_Index = "standardScaling")
    hit <- intersect(names(known), f)
    where[hit] <- known[hit]
    fill_bins(where)
  })

  observeEvent(input$applyTransformation, {
    if (is.null(datasets$engineeredData)) {
      showNotification("Apply Feature Engineering first.", type = "warning")
      return()
    }
    d <- datasets$engineeredData
    f <- engineered_features()
    for (v in intersect(input$standardScalingBin, f)) d[[v]] <- as.numeric(scale(d[[v]]))
    for (v in intersect(input$minMaxScalingBin, f)) d[[v]] <- scales::rescale(d[[v]])
    for (v in intersect(input$logScalingBin, f)) if (all(d[[v]] >= 0, na.rm = TRUE)) d[[v]] <- log1p(d[[v]])
    for (v in intersect(input$binningBin, f)) {
      d[[v]] <- if (v == "Attendance_Rate") {
        cut(d[[v]], breaks = c(0, 0.5, 0.75, 0.9, 0.98, 1), include.lowest = TRUE,
            labels = c("up to 50%", "up to 75%", "up to 90%", "up to 98%", "up to 100%"))
      } else cut(d[[v]], breaks = 4, labels = FALSE, include.lowest = TRUE)
    }
    datasets$transformedData <- d %>% mutate(across(where(is.double), ~ round(.x, 2)))
  })

  output$beforeTransformPlot <- renderPlot({
    req(input$selectedVariable, datasets$engineeredData)
    feature_hist(datasets$engineeredData, input$selectedVariable, "Original Distribution", "lightblue")
  })

  output$afterTransformPlot <- renderPlot({
    validate(need(datasets$transformedData, "Press Apply Transformation to see the result."))
    req(input$selectedVariable)
    feature_hist(datasets$transformedData, input$selectedVariable, "Transformed Distribution", "salmon")
  })

  ######### FINAL

  output$transformedDataExists <- reactive(!is.null(datasets$transformedData))
  outputOptions(output, "transformedDataExists", suspendWhenHidden = FALSE)

  output$downloadFinalData <- downloadHandler(
    filename = function() paste0("final_dataset_", selected_term(), ".csv"),
    content = function(file) {
      req(datasets$transformedData)
      write.csv(datasets$transformedData, file, row.names = FALSE)
    }
  )

  output$summaryStats <- DT::renderDataTable({
    req(datasets$transformedData)
    if (isTRUE(input$show_full_data)) datasets$transformedData
    else datasets$transformedData %>% select(any_of(c("full", VOTE_COLS, engineered_features()))) %>% head(10)
  }, options = list(pageLength = 10, scrollX = TRUE))

  ###################
  ### EXPLORATORY ###

  # Step 3 works without Step 2. If features have been transformed there, the
  # transformed values are added to the member table under their Step 2 names.
  explo_data <- reactive({
    d <- member_frame(data_react())
    t <- datasets$transformedData
    if (!is.null(t)) for (f in engineered_features())
      d[[paste0(f, "_transformed")]] <- as.numeric(t[[f]])[match(d$full, t$full)]
    d
  })

  output$variableSelectorUI2 <- renderUI({
    d <- explo_data()
    usable <- vapply(EXPLORE_VARS, function(v) any(!is.na(d[[v]])), NA)
    mine <- grep("_transformed$", names(d), value = TRUE)
    choices <- list("Measures" = as.list(EXPLORE_VARS[usable]))
    if (length(mine)) choices[["Your transformed variables"]] <-
      as.list(setNames(mine, gsub("_", " ", sub("_transformed", "", mine))))
    keep <- isolate(input$selectedVariable2)
    selectInput("selectedVariable2", "Variable to Visualize:", choices = choices,
                selected = if (!is.null(keep) && keep %in% unlist(choices)) keep else "NP1")
  })

  # The chosen measure and its name in plain words
  explo_var <- reactive({
    req(input$selectedVariable2 %in% names(explo_data()))
    v <- input$selectedVariable2
    list(name = v, label = if (v %in% EXPLORE_VARS) names(EXPLORE_VARS)[match(v, EXPLORE_VARS)]
                           else gsub("_", " ", sub("_transformed", " (transformed)", v)))
  })

  ##### SUMMARY TABLE #####
  output$summaryTable <- renderUI({
    v <- explo_var()
    s <- explo_data() %>%
      mutate(value = as.numeric(.data[[v$name]]), Party = factor(Party, names(SEAT_ORDER))) %>%
      group_by(Party) %>%
      summarise(Average = mean(value, na.rm = TRUE), Lowest = min(value, na.rm = TRUE),
                Highest = max(value, na.rm = TRUE), Members = n())
    num <- function(name) colDef(name = name, format = colFormat(digits = 2), minWidth = 56)
    reactable(s, bordered = TRUE, striped = TRUE, highlight = TRUE, pagination = FALSE,
              columns = list(
                Party = colDef(minWidth = 86, style = function(value)
                  list(fontWeight = "bold", color = PARTY_COLORS[[as.character(value)]])),
                Average = num("Average"), Lowest = num("Lowest"), Highest = num("Highest"), Members = colDef(minWidth = 62)),
              theme = reactableTheme(backgroundColor = "white", borderColor = "#bbb", cellPadding = "5px"))
  })

  ##### HISTOGRAM #####
  output$partyHistogram <- renderPlotly({
    v <- explo_var()
    label <- if (v$name %in% c("NP1", "DW1")) position_label() else v$label
    clickable(member_histogram(explo_data(), v$name, label, width = if (is_phone()) 280 else 600,
                               bins = if (is_phone()) 32 else if (chamber_name() == "House") 44 else 26))
  })

  ##### MAP #####
  output$stateMapPlot <- renderGirafe({
    v <- explo_var()
    by_state <- explo_data() %>%
      group_by(State) %>%
      summarise(value = mean(as.numeric(.data[[v$name]]), na.rm = TRUE), n = n())
    m <- left_join(STATES, by_state, by = "State")
    m$tip <- sprintf("%s: %.2f (%d member%s)", m$State, m$value, m$n, ifelse(m$n == 1, "", "s"))
    # Position has a natural middle and two natural colors; the rest do not
    fill <- if (v$name %in% c("NP1", "DW1"))
      scale_fill_gradient2(name = NULL, low = PARTY_COLORS[["Democrat"]], mid = "#f2f2f2",
                           high = PARTY_COLORS[["Republican"]], midpoint = 0, limits = c(-0.7, 0.7), oob = squish)
    else scale_fill_viridis_c(name = NULL, option = "magma", direction = -1, begin = 0.2, end = 0.9)
    g <- ggplot(m) +
      geom_sf_interactive(aes(fill = value, tooltip = tip, data_id = State), color = "white", linewidth = 0.3) +
      fill +
      labs(title = paste("Average by state:", v$label)) +
      theme_void() +
      theme(plot.title = element_text(size = 15, face = "bold", hjust = 0.5), legend.position = "bottom",
            legend.key.width = unit(1.4, "cm"))
    girafe(ggobj = g, width_svg = 8, height_svg = 5.6,
           options = list(opts_toolbar(saveaspng = FALSE), opts_selection(type = "none"),
                          opts_hover(css = "stroke:#222;stroke-width:1.5;")))
  })

  # Top 3 and bottom 3 states
  output$tabletop <- renderReactable({
    v <- explo_var()
    ranked <- explo_data() %>%
      group_by(State) %>%
      summarise(value = mean(as.numeric(.data[[v$name]]), na.rm = TRUE)) %>%
      filter(is.finite(value)) %>%
      arrange(desc(value)) %>%
      mutate(Rank = row_number())
    result <- bind_rows(head(ranked, 3), tail(ranked, 3)) %>% select(Rank, State, value)
    reactable(result, bordered = TRUE, highlight = TRUE, striped = TRUE, defaultPageSize = 6,
              columns = list(
                Rank = colDef(align = "center", style = list(fontWeight = "bold"), cell = function(value) {
                  if (value <= 3) tagList(icon("arrow-up", style = "color: #1a9641;"), value)
                  else tagList(icon("arrow-down", style = "color: #d73027;"), value)
                }),
                State = colDef(style = list(fontWeight = "bold")),
                value = colDef(name = v$label, format = colFormat(digits = 2), align = "center")),
              theme = reactableTheme(headerStyle = list(backgroundColor = "#f5f5f5"), borderColor = "#ddd"))
  })

  ##########################
  ### DIMENSION REDUCTION ###

  # The three maps live side by side as columns of the member table:
  #   NP1, NP2 / DW1, DW2   published scores: this Congress / whole career
  #   UMAP1, UMAP2          whole chamber
  #   UMAP1_red ...         whole chamber, final votes only
  #   UMAP1_in ...          each party on its own
  # and the same for MCA. "Run UMAP" overwrites the columns it is asked for.
  map_suffix <- reactive({
    if (identical(input$compare_scope, "party")) "_in"
    else if (isTRUE(input$use_final_votes_only)) "_red" else ""
  })

  map_cols <- function(mapping, data) {
    if (mapping == "NOMINATE") return(if (identical(input$nominate_score, "DW")) c("DW1", "DW2") else c("NP1", "NP2"))
    cols <- paste0(mapping, 1:10, map_suffix())
    cols[cols %in% names(data)]
  }

  map_plot <- function(mapping, colorless = FALSE) {
    data <- current_members()
    cols <- map_cols(mapping, data)
    title <- switch(mapping,
      NOMINATE = if (cols[1] == "DW1") "NOMINATE, whole career" else "NOMINATE, this Congress",
      MCA = "Multiple Correspondence Analysis (MCA)", UMAP = "UMAP")
    axes <- if (mapping == "NOMINATE") c(if (is_phone()) "Liberal  <  first dimension  >  Conservative"
                                         else "More liberal  <  first dimension  >  More conservative", "Second dimension")
            else paste(mapping, 1:2)
    if (map_suffix() == "_in" && mapping != "NOMINATE") title <- paste0(title, ", each party on its own")
    palette <- if (colorless) setNames(rep("black", length(PARTY_COLORS)), names(PARTY_COLORS)) else PARTY_COLORS
    member_plot(data[setdiff(names(data), "Cluster")], cols[1], cols[2], "Party", palette,
                title = title, xlab = axes[1], ylab = axes[2])
  }

  output$dwnomPlot <- renderPlotly(clickable(map_plot("NOMINATE", isTRUE(input$color_switch)), legend = FALSE))
  output$mcaPlot   <- renderPlotly(clickable(map_plot("MCA", isTRUE(input$color_switch)), legend = FALSE))
  output$umapPlot  <- renderPlotly(clickable(map_plot("UMAP", isTRUE(input$color_switch)), legend = FALSE))
  output$dwNomPlotUI <- renderUI(plotlyOutput("dwnomPlot"))
  output$mcaPlotUI   <- renderUI(plotlyOutput("mcaPlot"))
  output$umapPlotUI  <- renderUI(plotlyOutput("umapPlot"))

  # The members and votes the settings leave in, for a live run
  votes_to_map <- function(attendance) {
    d <- data_react()
    meta <- load_votes_meta(selected_term())
    keep <- !is.na(meta$minority_share) & meta$minority_share >= input$min_dissent / 100
    if (isTRUE(input$use_final_votes_only)) keep <- keep & meta$final_vote == 1
    rows <- which(d$Coverage >= attendance / 100 & is.finite(d$NP1))
    if (sum(keep) < 20 || length(rows) < 30) {
      showNotification(sprintf("Only %d votes and %d members are left with these settings. Loosen them a little.",
                               sum(keep), length(rows)), type = "warning", duration = 8)
      return(NULL)
    }
    list(rows = rows, votes = d[rows, paste0("X", meta$Vote_ID[keep])],
         caucus = d$Caucus[rows], position = d$NP1[rows])
  }

  store_map <- function(mapping, rows, xy) {
    m <- current_members()
    suffix <- isolate(map_suffix())
    m[paste0(mapping, 1:10, suffix)] <- NULL
    for (i in seq_len(ncol(xy))) {
      m[[paste0(mapping, i, suffix)]] <- NA_real_
      m[[paste0(mapping, i, suffix)]][rows] <- xy[, i]
    }
    datasets$members <- m
  }

  observeEvent(input$runMCA, {
    v <- votes_to_map(input$absenceThreshold)
    req(v)
    withProgress(message = "Running MCA...", value = 0.3, {
      fit <- mca_votes_xy(v$votes, ncp = input$mca_ncp, position = v$position)
      xy <- if (input$compare_scope == "party")
        inside_party(v$caucus, function(r) mca_votes_xy(v$votes[r, ], input$mca_ncp, v$position[r])$xy)
      else fit$xy
      # Contributions always describe the whole-chamber map
      contrib <- fit$contrib[, 1:2]
      contrib$Variable <- rownames(fit$contrib)
      datasets$variable_contributions <- contrib
      store_map("MCA", v$rows, xy)
    })
  })

  observeEvent(input$runUMAP, {
    v <- votes_to_map(input$absenceThreshold_umap)
    req(v)
    withProgress(message = "Running UMAP...", value = 0.3, {
      one <- function(r) umap_votes(v$votes[r, ], input$umap_n_neighbors, input$umap_min_dist, input$umap_spread,
                                    min(input$umap_n_components %||% 2, 10), v$position[r])
      xy <- if (input$compare_scope == "party") inside_party(v$caucus, one) else one(seq_along(v$rows))
      store_map("UMAP", v$rows, xy)
    })
  })

  output$downloadContrib <- downloadHandler(
    filename = function() paste0("variable_contributions_", Sys.Date(), ".csv"),
    content = function(file) {
      req(datasets$variable_contributions)
      write.csv(datasets$variable_contributions, file, row.names = FALSE)
    }
  )

  # Which policy areas shape the MCA axes
  output$topicContributions <- renderTable({
    contrib <- datasets$variable_contributions
    if (is.null(contrib)) return(data.frame(Message = "Run MCA to see which topics shape the map."))
    contrib$Vote_ID <- as.integer(sub("^X(\\d+)_.*", "\\1", contrib$Variable))
    out <- contrib %>%
      left_join(load_votes_meta(selected_term())[c("Vote_ID", "main_policy_name")], by = "Vote_ID") %>%
      mutate(`Vote Topic` = ifelse(is.na(main_policy_name), "No bill attached", main_policy_name)) %>%
      group_by(`Vote Topic`) %>%
      summarise(`Dim 1` = sum(`Dim 1`, na.rm = TRUE), `Dim 2` = sum(`Dim 2`, na.rm = TRUE)) %>%
      mutate(Share = (`Dim 1` + `Dim 2`) / sum(`Dim 1` + `Dim 2`)) %>%
      arrange(desc(Share)) %>%
      slice_head(n = 5)
    mutate(out, Share = sprintf("%.1f%%", 100 * Share))
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  ###########################

  selected_mapping <- reactiveVal("NOMINATE")

  observeEvent(input$select_mapping, {
    sel <- input$select_mapping
    rows <- c(dwnom = "NOMINATE", mca = "MCA", umap = "UMAP")
    for (r in names(rows)) local({
      on <- r == sel
      shinyjs::toggleClass(selector = paste0(".", r, "_plot_row"), class = "highlight", condition = on)
      output[[paste0("icon_", r)]] <- renderUI(if (on) icon("crown", style = "color: gold; font-size: 3em;"))
    })
    selected_mapping(if (sel %in% names(rows)) rows[[sel]] else NULL)
  })

  output$finalClusterPlot <- renderPlotly({
    validate(need(selected_mapping(), "Pick a map in the Dimensionality Reduction tab first."))
    p <- map_plot(selected_mapping())
    finalClusterPlotObject(p)
    clickable(p, legend = FALSE)
  })

  ############################
  ### CLUSTERING ###

  get_selected_data <- function() datasets$members

  # What produced the current Cluster column, and on which coordinates
  last_run <- reactiveValues(method = NULL, param = NULL, cols = NULL, mapping = NULL)
  robust_results <- reactiveVal(NULL)
  clusteringCompleted <- reactiveVal(FALSE)

  recluster <- function(coords, method, value) {
    switch(method,
           "HDBSCAN" = if (any(grepl("_in$", colnames(coords)))) hdbscan_by_side(coords, value)
                       else dbscan::hdbscan(coords, minPts = value)$cluster,
           "K-Means" = kmeans(coords, centers = value, nstart = 25, iter.max = 50)$cluster,
           "PAM"     = cluster::pam(coords, k = value, cluster.only = TRUE))
  }

  run_clustering <- function(method, param) {
    if (is.null(selected_mapping())) {
      showNotification("Pick a map (NOMINATE, MCA or UMAP) in the Dimensionality Reduction tab first.", type = "warning", duration = 6)
      return()
    }
    data <- current_members()
    cols <- map_cols(selected_mapping(), data)
    ok <- complete.cases(data[cols]) & data$Coverage >= 0.25
    set.seed(123)
    cl <- left_to_right(recluster(as.matrix(data[ok, cols]), method, param), data$NP1[ok])
    data$Cluster <- factor(NA, levels = levels(cl))
    data$Cluster[ok] <- cl
    datasets$members <- data
    last_run$method <- method
    last_run$param <- param
    last_run$cols <- cols
    last_run$mapping <- selected_mapping()
    robust_results(NULL)
    clusteringCompleted(TRUE)
    clusterPlotObject(generateClusterPlot(data, cols, method, param))
    data[ok, cols]
  }

  generate_elbow_plot <- function(coords, current_k, max_clusters = 10) {
    sse <- vapply(1:max_clusters, function(k) kmeans(coords, centers = k, nstart = 10, iter.max = 50)$tot.withinss, 0)
    # Return the render object: the caller assigns it to the right output
    renderPlot({
      plot(1:max_clusters, sse, type = "b", pch = 19, col = "blue",
           xlab = "Number of Clusters", ylab = "Total Within Sum of Squares (SSE)",
           main = "Elbow Method for Optimal Clustering")
      abline(v = current_k, col = "red", lty = 2)
    })
  }

  observeEvent(input$runKMeans, {
    coords <- run_clustering("K-Means", input$kmeans_k)
    if (!is.null(coords)) output$elbowPlotK <- generate_elbow_plot(coords, input$kmeans_k)
  })
  observeEvent(input$runPAM, {
    coords <- run_clustering("PAM", input$pam_k)
    if (!is.null(coords)) output$elbowPlotPAM <- generate_elbow_plot(coords, input$pam_k)
  })
  observeEvent(input$runHDBSCAN, run_clustering("HDBSCAN", input$hdbscan_minPts))

  output$downloadData <- downloadHandler(
    filename = function() paste0("clustered_data_", selected_term(), ".csv"),
    content = function(file) write.csv(req(get_selected_data()), file, row.names = FALSE)
  )

  ### METRICS ###

  metrics_data <- eventReactive(input$runMetrics, {
    data <- req(get_selected_data())
    data <- data[!is.na(data$Cluster), ]
    if (isTRUE(input$ignore_first_cluster)) data <- data[data$Cluster != 0, ]
    list(coords = as.matrix(data[last_run$cols]), clusters = as.integer(droplevels(data$Cluster)))
  })
  metrics_ready <- function(on) {
    validate(need(input$runMetrics > 0, "Press Calculate Metrics."), need(on, "Switched off."))
    m <- metrics_data()
    validate(need(length(unique(m$clusters)) > 1, "Needs at least two clusters."))
    m
  }

  output$silhouettePlot <- renderPlot({
    m <- metrics_ready(input$enable_silhouette)
    s <- silhouette(m$clusters, dist(m$coords))
    silhouette_gg(s, mean(s[, "sil_width"]))
  })

  # One bar against two reference lines
  index_bar <- function(value, name, good, fair, color, digits) {
    ggplot() +
      geom_col(aes(x = name, y = value), fill = color, width = 0.4) +
      geom_hline(yintercept = good, linetype = "dashed", color = "#1a9641") +
      geom_hline(yintercept = fair, linetype = "dashed", color = "#e6ab02") +
      annotate("text", x = 1, y = value, vjust = -0.6, label = round(value, digits), size = 5) +
      coord_cartesian(ylim = c(0, max(good, fair, value) * 1.15)) +
      labs(title = name, x = NULL, y = "Index Value") +
      theme_minimal() +
      theme(plot.title = element_text(size = 16, face = "bold"), axis.text.x = element_blank())
  }
  output$dbIndexPlot <- renderPlot({
    m <- metrics_ready(input$enable_dbindex)
    v <- intCriteria(m$coords, m$clusters, crit = "Davies_Bouldin")$davies_bouldin
    index_bar(v, "Davies-Bouldin Index", 0.5, 1.5, if (v < 0.5) "#1a9641" else if (v < 1.5) "#e6ab02" else "#d73027", 3)
  })
  output$chIndexPlot <- renderPlot({
    m <- metrics_ready(input$enable_chindex)
    v <- intCriteria(m$coords, m$clusters, crit = "Calinski_Harabasz")$calinski_harabasz
    index_bar(v, "Calinski-Harabasz Index", 3000, 1500, if (v > 3000) "#1a9641" else if (v > 1500) "#e6ab02" else "#d73027", 1)
  })

  output$elbowPlot <- renderPlot({
    m <- metrics_ready(input$enable_elbow)
    set.seed(123)
    k <- length(unique(m$clusters))
    df <- data.frame(Clusters = 1:10, SSE = vapply(1:10, function(k) kmeans(m$coords, k, nstart = 10, iter.max = 50)$tot.withinss, 0))
    ggplot(df, aes(Clusters, SSE)) +
      geom_line(color = "blue") + geom_point(color = "blue") +
      geom_vline(xintercept = k, color = "red", linetype = "dashed") +
      annotate("text", x = k + 0.3, y = max(df$SSE), label = paste("Selected K =", k), color = "red", hjust = 0) +
      labs(title = "Elbow Method for Optimal Clustering", x = "Number of Clusters",
           y = "Total Within-Cluster Sum of Squares (SSE)") +
      theme_minimal() +
      theme(plot.title = element_text(size = 16, face = "bold"))
  })

  # Cluster Stability (Bootstrapping)
  output$stabilityPlot <- renderPlot({
    m <- metrics_ready(input$enable_bootstrap)
    n_boot <- isolate(input$num_bootstrap) %||% 100
    set.seed(123)
    withProgress(message = "Calculating cluster stability...", value = 0.3, {
      ari <- replicate(n_boot, {
        i <- sample(nrow(m$coords), replace = TRUE)
        km <- kmeans(m$coords[i, ], centers = length(unique(m$clusters)), nstart = 10, iter.max = 50)
        mclust::adjustedRandIndex(m$clusters[i], km$cluster)
      })
    })
    ggplot(data.frame(ARI = ari), aes(ARI)) +
      geom_histogram(binwidth = 0.05, boundary = 0, fill = "lightblue", color = "black") +
      geom_vline(xintercept = mean(ari), color = "red", linetype = "dashed") +
      coord_cartesian(xlim = c(0, 1)) +
      labs(title = "Cluster Stability (Adjusted Rand Index)", subtitle = paste("Mean ARI =", round(mean(ari), 3)),
           x = "Adjusted Rand Index", y = "Frequency") +
      theme_minimal() +
      theme(plot.title = element_text(size = 16, face = "bold"), plot.subtitle = element_text(color = "red"))
  })

  ############################
  ### CLUSTER ROBUSTNESS   ###
  ############################
  # Answers: "Would I get the same clusters if I changed something that
  # should not matter?" Two checks:
  #   1. Parameter sensitivity sweep: re-runs the last clustering method
  #      over a range of parameter values (minPts or k).
  #   2. Per-cluster bootstrap stability: mean Jaccard similarity between
  #      each original cluster and its best match after re-clustering
  #      bootstrap samples (Hennig 2007; > 0.75 stable, < 0.5 dissolved).

  observeEvent(input$runRobustness, {
    if (is.null(last_run$method)) {
      showNotification("Please run a clustering method in the Clustering Methods tab first (or load the recommended results).", type = "warning", duration = 6)
      return()
    }
    data <- get_selected_data()
    req(data)
    if (!"Cluster" %in% colnames(data)) {
      showNotification("No cluster assignment found. Please run a clustering method first.", type = "warning", duration = 6)
      return()
    }
    xy <- last_run$cols

    method <- last_run$method
    param  <- last_run$param
    ignore_noise <- method == "HDBSCAN" && isTRUE(input$robust_ignore_noise)

    pts <- data[complete.cases(data[, xy]) & !is.na(data$Cluster), ]
    coords <- as.matrix(pts[, xy])
    orig_clusters <- as.integer(as.character(pts$Cluster))
    n <- nrow(coords)

    withProgress(message = "Running robustness analysis...", value = 0, {

      # ── 1. Parameter sensitivity sweep ──────────────────────────────────────
      set.seed(123)
      if (method == "HDBSCAN") {
        rng <- input$robust_minpts_range %||% c(4, 20)
        sweep_vals <- seq(rng[1], rng[2], by = 2)
      } else {
        rng <- input$robust_k_range %||% c(2, 10)
        sweep_vals <- seq(rng[1], rng[2])
      }
      full_dist <- dist(coords)

      sweep_list <- lapply(sweep_vals, function(v) {
        cl <- recluster(coords, method, v)
        noise_share <- if (method == "HDBSCAN") mean(cl == 0) else NA_real_
        keep <- if (ignore_noise) cl != 0 else rep(TRUE, length(cl))
        n_cl <- length(unique(cl[keep]))
        sil <- if (n_cl >= 2 && sum(keep) > n_cl) {
          d <- if (all(keep)) full_dist else dist(coords[keep, , drop = FALSE])
          mean(silhouette(as.integer(factor(cl[keep])), d)[, "sil_width"])
        } else NA_real_
        incProgress(0.5 / length(sweep_vals), detail = paste("Testing parameter", v))
        data.frame(value = v, n_clusters = n_cl, noise_share = noise_share, silhouette = sil)
      })
      sweep_df <- do.call(rbind, sweep_list)

      # ── 2. Per-cluster bootstrap Jaccard stability ──────────────────────────
      set.seed(123)
      B <- input$robust_n_boot %||% 50
      clus_ids <- sort(unique(orig_clusters))
      if (ignore_noise) clus_ids <- setdiff(clus_ids, 0)
      jac_mat <- matrix(NA_real_, nrow = B, ncol = length(clus_ids))

      for (b in seq_len(B)) {
        idx <- sample.int(n, replace = TRUE)
        boot_cl <- recluster(coords[idx, , drop = FALSE], method, param)
        for (ci in seq_along(clus_ids)) {
          orig_members <- unique(idx[orig_clusters[idx] == clus_ids[ci]])
          if (length(orig_members) == 0) next
          best <- 0
          for (bc in unique(boot_cl)) {
            if (method == "HDBSCAN" && bc == 0) next
            boot_members <- unique(idx[boot_cl == bc])
            jac <- length(intersect(orig_members, boot_members)) /
                   length(union(orig_members, boot_members))
            if (jac > best) best <- jac
          }
          jac_mat[b, ci] <- best
        }
        incProgress(0.5 / B, detail = paste("Bootstrap sample", b, "of", B))
      }
      jac_df <- data.frame(Cluster = factor(clus_ids),
                           Jaccard = colMeans(jac_mat, na.rm = TRUE))

      robust_results(list(method = method, param = param, n_boot = B,
                          sweep = sweep_df, jac = jac_df))
    })
  })

  # Dynamic sweep-range slider depending on the active method
  output$robustSweepUI <- renderUI({
    if (is.null(last_run$method)) {
      return(p("Run a clustering method in the 'Clustering Methods' tab first. The stress test repeats whatever you ran last.",
               style = "color:#777;"))
    }
    if (last_run$method == "HDBSCAN") {
      tagList(
        p(strong("Active method:"), paste0(" HDBSCAN (minPts = ", last_run$param, ")")),
        sliderInput("robust_minpts_range", "minPts range to test:",
                    min = 4, max = 40, value = c(4, 20), step = 2)
      )
    } else {
      tagList(
        p(strong("Active method:"), paste0(" ", last_run$method, " (k = ", last_run$param, ")")),
        sliderInput("robust_k_range", "Number of clusters (k) to test:",
                    min = 2, max = 12, value = c(2, 10), step = 1)
      )
    }
  })

  # Plain-language summary above the plots
  output$robustVerdict <- renderUI({
    res <- robust_results()
    if (is.null(res)) {
      return(div(class = "info-callout",
                 p("Pick the settings and press ",
                   strong("Run the Stress Test"),
                   ". The app repeats your last clustering with different settings and on reshuffled data to see whether the clusters hold up.")))
    }
    param_lab <- if (res$method == "HDBSCAN") "minPts" else "k"
    n_stable  <- sum(res$jac$Jaccard > 0.75)
    n_total   <- nrow(res$jac)
    mean_jac  <- mean(res$jac$Jaccard)
    came_back <- if (n_stable == n_total) {
      sprintf("All %d clusters", n_total)
    } else {
      sprintf("%d of the %d clusters", n_stable, n_total)
    }
    # Judge by how many clusters held up, not by the average alone: a couple of
    # very solid clusters can pull the mean above 0.75 while half the groups
    # are falling apart, which would read as far too reassuring.
    frac_stable <- n_stable / n_total
    verdict <- if (frac_stable == 1) {
      "You can trust these groups."
    } else if (frac_stable >= 0.5) {
      "Trust the solid ones and treat the rest as hints rather than findings."
    } else {
      "Most of these groups do not survive reshuffling. Try different settings or another method."
    }
    div(class = "info-callout",
        p(strong("The result: "),
          sprintf("the app re-ran %s (%s = %s) on %d random samples of the members. %s came back reliably, with an average recovery score of %.2f out of 1. %s",
                  res$method, param_lab, res$param, res$n_boot, came_back, mean_jac, verdict)))
  })

  # Panel 1: parameter sensitivity sweep
  output$sensitivityPlot <- renderPlot({
    res <- robust_results()
    if (is.null(res)) {
      return(placeholder_plot("Press 'Run the Stress Test' to see\nwhat different settings would give you"))
    }
    df <- res$sweep
    param_lab <- if (res$method == "HDBSCAN") "minPts" else "k"

    # The cluster count is only worth plotting for HDBSCAN, where the
    # algorithm decides how many clusters there are. For K-Means and PAM the
    # count is the setting the user typed in, so the panel would just draw the
    # line y = x and tell nobody anything.
    long <- rbind(
      data.frame(value = df$value, metric = "Cluster quality (silhouette)", y = df$silhouette),
      if (res$method == "HDBSCAN")
        data.frame(value = df$value, metric = "Number of clusters found", y = df$n_clusters),
      if (res$method == "HDBSCAN")
        data.frame(value = df$value, metric = "Share of members left unclustered", y = df$noise_share)
    )
    long$metric <- factor(long$metric,
                          levels = c("Cluster quality (silhouette)", "Number of clusters found",
                                     "Share of members left unclustered"))

    ggplot(long, aes(x = value, y = y)) +
      geom_line(color = "#2c7fb8") +
      geom_point(color = "#2c7fb8", size = 2) +
      geom_vline(xintercept = res$param, color = "red", linetype = "dashed") +
      facet_wrap(~metric, ncol = 1, scales = "free_y") +
      labs(title = "Same data, different settings",
           subtitle = paste("The red line marks the", param_lab, "you used"),
           x = param_lab, y = NULL) +
      theme_minimal() +
      theme(plot.title = element_text(size = 16, face = "bold"),
            strip.text = element_text(size = 12, face = "bold"))
  })

  # How to read the sweep: the answer differs by method, because with
  # K-Means and PAM the number of clusters is chosen by the user, while
  # HDBSCAN works it out from the data.
  output$sensitivityNote <- renderUI({
    res <- robust_results()
    method <- if (is.null(res)) last_run$method else res$method
    if (identical(method, "HDBSCAN")) {
      p("minPts sets how many members a group needs before HDBSCAN accepts it as a cluster. The algorithm then works out how many clusters the data contains, so these lines can genuinely surprise you. What you want is a flat stretch around the red mark: the same number of clusters, similar quality, and no jump in the share of members left out.")
    } else {
      p("With K-Means and PAM you tell the algorithm how many clusters to find, so it always returns exactly that many. The number of clusters is your choice, not a result, which is why it is not plotted here. The real question is whether the split gets cleaner or messier. A peak marks the k that separates members best, and a flat stretch means your exact choice hardly matters.")
    }
  })

  # Panel 2: per-cluster bootstrap Jaccard stability
  output$jaccardPlot <- renderPlot({
    res <- robust_results()
    if (is.null(res)) {
      return(placeholder_plot("Press 'Run the Stress Test' to see\nwhether the clusters come back"))
    }
    jd <- res$jac
    jd$state <- cut(jd$Jaccard, breaks = c(-Inf, 0.5, 0.75, Inf),
                    labels = c("falls apart", "shaky", "solid"))

    ggplot(jd, aes(x = Cluster, y = Jaccard, fill = state)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = sprintf("%.2f", Jaccard)), vjust = -0.4, size = 4.5) +
      geom_hline(yintercept = 0.75, linetype = "dashed", color = "grey40") +
      geom_hline(yintercept = 0.5,  linetype = "dotted", color = "grey40") +
      annotate("text", x = 0.55, y = 0.77, label = "solid", hjust = 0, size = 3.5, color = "grey40") +
      annotate("text", x = 0.55, y = 0.52, label = "shaky", hjust = 0, size = 3.5, color = "grey40") +
      scale_fill_manual(values = c("solid" = "#1b9e77", "shaky" = "#e6ab02", "falls apart" = "#d95f02"),
                        drop = FALSE) +
      coord_cartesian(ylim = c(0, 1.05)) +
      labs(title = "The Re-Run Test",
           subtitle = paste0("How completely each cluster is recovered, averaged over ",
                             res$n_boot, " re-runs (1 = fully)"),
           x = "Cluster", y = "Recovery score", fill = NULL) +
      theme_minimal() +
      theme(plot.title = element_text(size = 16, face = "bold"),
            legend.position = "bottom")
  })

  ############################
  ### STEP 1: THE FIVETHIRTYEIGHT EXAMPLE ###

  output$clusterPlot_538 <- renderPlotly({
    # ── Data preparation ───────────────────────────────────────────────────────
    # For k=8: use the pre-existing 538 cluster labels from the CSV directly.
    # k-Means cluster numbers are arbitrary — mapping them post-hoc to names
    # like "Progressive Democrats" is unreliable. The CSV already has the
    # correct 5 Republican / 3 Democrat split from the original 538 analysis.
    if (input$clusters == 8) {
      cluster_data <- five_thirty %>%
        filter(!is.na(dw_nominate_dim1), !is.na(dw_nominate_dim2),
               !is.na(cluster), cluster != "") %>%
        mutate(nominate_dim1  = dw_nominate_dim1,
               nominate_dim2  = dw_nominate_dim2,
               cluster_label  = cluster)
    } else {
      set.seed(123)
      cluster_data <- five_thirty %>%
        filter(!is.na(dw_nominate_dim1), !is.na(dw_nominate_dim2)) %>%
        mutate(nominate_dim1 = dw_nominate_dim1,
               nominate_dim2 = dw_nominate_dim2)
      km <- kmeans(cluster_data[, c("nominate_dim1", "nominate_dim2")],
                   centers = input$clusters, nstart = 25)
      generic_labels <- paste("Group", 1:input$clusters)
      cluster_data$cluster_label <- factor(km$cluster,
                                           levels = 1:input$clusters,
                                           labels = generic_labels)
    }

    # ── Colour palette ─────────────────────────────────────────────────────────
    group_colors <- c("Moderate Republicans"     = "#fc8d62",
                      "Compromise Conservatives" = "#66c2a5",
                      "Old Guard Republicans"    = "#8da0cb",
                      "Far-Right Establishment"  = "#e78ac3",
                      "Far-Right Obstructionists"= "#a6d854",
                      "Progressive Democrats"    = "#ffd92f",
                      "Core Democrats"           = "#e5c494",
                      "Moderate Democrats"       = "#b3b3b3",
                      "Freedom Caucus"           = "#d53e4f",
                      "Group 1"  = "#1f77b4", "Group 2"  = "#ff7f0e",
                      "Group 3"  = "#2ca02c", "Group 4"  = "#d62728",
                      "Group 5"  = "#9467bd", "Group 6"  = "#8c564b",
                      "Group 7"  = "#e377c2", "Group 8"  = "#7f7f7f",
                      "Group 9"  = "#bcbd22", "Group 10" = "#17becf")

    # ── Plot ───────────────────────────────────────────────────────────────────
    h118 <- load_term("H118")
    row <- match(cluster_data$icpsr, h118$icpsr)
    cluster_data$bioguide <- h118$bioguide[row]
    cluster_data$Name     <- cluster_data$name
    cluster_data$Party    <- c(D = "Democrat", R = "Republican")[cluster_data$party]
    cluster_data$District <- cluster_data$district
    cluster_data$Group    <- cluster_data$cluster_label
    cluster_data$cluster  <- NULL
    by_party <- isTRUE(input$use_party_colors)
    clickable(member_plot(cluster_data, "nominate_dim1", "nominate_dim2", if (by_party) "Party" else "Group",
                          if (by_party) PARTY_COLORS else group_colors, size = 2.4,
                          title = paste("Congressional votes,", input$clusters, "groups"),
                          xlab = "Dimension 1 (liberal to conservative)",
                          ylab = if (is_phone()) "Dim. 2 (anti- to pro-establishment)" else "Dimension 2 (anti-establishment to establishment)"))
  })




  output$clusterPie <- renderPlot({
    # ── Data preparation (same logic as clusterPlot_538) ──────────────────────
    if (input$clusters == 8) {
      cluster_data <- five_thirty %>%
        filter(!is.na(dw_nominate_dim1), !is.na(dw_nominate_dim2),
               !is.na(cluster), cluster != "") %>%
        mutate(cluster_label = cluster)
    } else {
      set.seed(123)
      cluster_data <- five_thirty %>%
        filter(!is.na(dw_nominate_dim1), !is.na(dw_nominate_dim2))
      km <- kmeans(cluster_data[, c("dw_nominate_dim1", "dw_nominate_dim2")],
                   centers = input$clusters, nstart = 25)
      generic_labels <- paste("Group", 1:input$clusters)
      cluster_data$cluster_label <- factor(km$cluster,
                                           levels = 1:input$clusters,
                                           labels = generic_labels)
    }

    # Summarize party composition per cluster
    cluster_summary <- cluster_data %>%
      group_by(cluster_label, party) %>%
      summarise(Members = n(), .groups = "drop")

    # ── Plot ───────────────────────────────────────────────────────────────────
    if (input$use_party_colors) {
      ggplot(cluster_summary, aes(x = "", y = Members, fill = party)) +
        geom_bar(stat = "identity", width = 1, color = "black") +
        coord_polar("y") +
        labs(title = "Cluster Proportions by Party",
             fill = "Party") +
        scale_fill_manual(values = c("D" = "#2166ac", "R" = "#d6604d"),
                          labels = c("D" = "Democrat", "R" = "Republican")) +
        theme_minimal() +
        theme(legend.position = "bottom")
    } else {
      group_colors <- c("Moderate Republicans"     = "#fc8d62",
                        "Compromise Conservatives" = "#66c2a5",
                        "Old Guard Republicans"    = "#8da0cb",
                        "Far-Right Establishment"  = "#e78ac3",
                        "Far-Right Obstructionists"= "#a6d854",
                        "Progressive Democrats"    = "#ffd92f",
                        "Core Democrats"           = "#e5c494",
                        "Moderate Democrats"       = "#b3b3b3",
                        "Freedom Caucus"           = "#d53e4f",
                        "Group 1"  = "#1f77b4", "Group 2"  = "#ff7f0e",
                        "Group 3"  = "#2ca02c", "Group 4"  = "#d62728",
                        "Group 5"  = "#9467bd", "Group 6"  = "#8c564b",
                        "Group 7"  = "#e377c2", "Group 8"  = "#7f7f7f",
                        "Group 9"  = "#bcbd22", "Group 10" = "#17becf")
      ggplot(cluster_summary, aes(x = "", y = Members, fill = cluster_label)) +
        geom_bar(stat = "identity", width = 1) +
        coord_polar("y") +
        labs(title = "Cluster Proportions by Cluster") +
        scale_fill_manual(values = group_colors) +
        theme_minimal() +
        theme(legend.position = "none")
    }
  }) %>% bindCache(input$clusters, input$use_party_colors)


  output$ReadMore <- renderUI({
    selected <- input$selectedMetric
    switch(selected,
           "wcss" = p("Within-Cluster Sum of Squares (WCSS) measures the variance within clusters."),
           "bcss" = p("Between-Cluster Sum of Squares (BCSS) measures the variance between clusters. "),
           "tss" = p("Total Sum of Squares (TSS) is the total variance, which is partitioned into within-cluster and between-cluster variance."),
           "silhouette" = p("Silhouette Score indicates how well points are clustered."),
           "ch_index" = p("Calinski-Harabasz Index measures the ratio of between-cluster and within-cluster dispersion."),
           "db_index" = p("Davies-Bouldin Index measures how well clusters are separated. Lower values indicate better separation.")
    )
  })
  
  # Cached k-means + metrics for Step 1 — only re-runs when input$clusters changes
  cached_538_metrics <- reactive({
    set.seed(123)
    cluster_data <- five_thirty %>%
      select(dw_nominate_dim1, dw_nominate_dim2) %>%
      na.omit()
    colnames(cluster_data) <- c("nominate_dim1", "nominate_dim2")

    km <- kmeans(cluster_data[, c("nominate_dim1", "nominate_dim2")], centers = input$clusters, nstart = 25)

    wcss <- km$tot.withinss
    bcss <- km$betweenss
    tss <- wcss + bcss

    dist_matrix <- dist(cluster_data[, c("nominate_dim1", "nominate_dim2")])
    sil_scores <- silhouette(km$cluster, dist_matrix)
    sil_avg <- mean(sil_scores[, 3])

    crits <- intCriteria(as.matrix(cluster_data[, c("nominate_dim1", "nominate_dim2")]), km$cluster, c("Calinski_Harabasz", "Davies_Bouldin"))

    list(wcss = wcss, bcss = bcss, tss = tss,
         sil_avg = sil_avg,
         calinski_harabasz = crits$calinski_harabasz,
         davies_bouldin = crits$davies_bouldin)
  })

  output$metricResult <- renderText({
    selected <- input$selectedMetric
    m <- cached_538_metrics()

    switch(selected,
           "wcss" = paste("WCSS: ", round(m$wcss, 2)),
           "bcss" = paste("BCSS: ", round(m$bcss, 2)),
           "tss" = paste("TSS: ", round(m$tss, 2)),
           "silhouette" = paste("Silhouette Score: ", round(m$sil_avg, 2)),
           "ch_index" = paste("Calinski-Harabasz Index: ", round(m$calinski_harabasz, 2)),
           "db_index" = paste("Davies-Bouldin Index: ", round(m$davies_bouldin, 2))
    )
  })
  
  # Render the conclusion text based on metric
  output$Conclusion <- renderText({
    selected <- input$selectedMetric
    
    # Provide interpretation guidance based on the metric
    switch(selected,
           "wcss" = "Lower WCSS values are preferred as they indicate compact clusters.",
           "bcss" = "Higher BCSS values are preferred as they indicate well-separated clusters.",
           "tss" = "Total variance (TSS) is partitioned into within-cluster and between-cluster variance.",
           "silhouette" = "Silhouette scores close to 1 indicate well-clustered points.",
           "ch_index" = "Higher Calinski-Harabasz Index indicates better-defined clusters.",
           "db_index" = "Lower Davies-Bouldin Index values indicate better clustering separation."
    )
  })

  ##########################
  ### BALANCE OF POWER ###

  filteredData <- reactive({
    data <- explo_data()
    req(input$ageRange, input$activityRange, input$state)
    # A slider left at its full range filters nothing, so members with an
    # unknown value only drop out once the slider is used.
    within_range <- function(v, r) {
      full <- r[1] <= min(v, na.rm = TRUE) && r[2] >= max(v, na.rm = TRUE)
      full | (!is.na(v) & v >= r[1] & v <= r[2])
    }
    data[within_range(data$Age, input$ageRange) &
         within_range(data$Activity_Index, input$activityRange) &
         data$Gender %in% input$gender &
         (input$state == "All" | data$State == input$state), ]
  }) |> debounce(400)   # wait until a slider comes to rest

  # Fit the filter controls to the term on screen
  reset_filters <- function() {
    data <- member_frame(data_react())
    age <- range(data$Age, na.rm = TRUE)
    act <- c(floor(10 * min(data$Activity_Index)), ceiling(10 * max(data$Activity_Index))) / 10
    updateSliderInput(session, "ageRange", min = age[1], max = age[2], value = age)
    updateSliderInput(session, "activityRange", min = act[1], max = act[2], value = act, step = 0.1)
    updateCheckboxGroupInput(session, "gender", choices = c("M", "F"), selected = c("M", "F"))
    updateSelectInput(session, "state", choices = c("All", sort(unique(data$State))), selected = "All")
  }
  observeEvent(selected_term(), reset_filters())
  observeEvent(input$resetFilters, reset_filters())

  output$filterSummary <- renderText({
    sprintf("%d of %d members match.", nrow(filteredData()), nrow(explo_data()))
  })

  # Democrats on the left, Republicans on the right, and within each party
  # from liberal to conservative. Members filtered out fade.
  output$parliamentPlot <- renderPlotly({
    data <- explo_data()
    data <- data[order(SEAT_ORDER[data$Party], coalesce(data$NP1, data$DW1)), ]
    n <- nrow(data)
    seats <- parliament_data_local(data[c("Name", "bioguide", "Party", "District")],
                                   parl_rows = if (is_phone() && n > 200) 12 else min(12, 5 + n %/% 100), party_seats = rep(1, n))
    seats$Party <- factor(seats$Party, names(SEAT_ORDER))
    seats$on <- seats$bioguide %in% filteredData()$bioguide
    seats$fill <- ifelse(seats$on, PARTY_COLORS[as.character(seats$Party)], "#e3e3e3")
    seats$tip <- sprintf("<b>%s</b><br>%s, %s", seats$Name, seats$Party, seats$District)
    count <- table(seats$Party[seats$on])
    count <- count[count > 0]
    label <- paste(sprintf("<span style='color:%s'><b>%d</b> %s</span>", PARTY_COLORS[names(count)], count, names(count)),
                   collapse = if (is_phone()) "   " else "     ")
    plot_ly(seats, x = ~x, y = ~y, key = ~bioguide, text = ~tip, hoverinfo = "text",
            type = "scatter", mode = "markers",
            marker = list(size = if (is_phone()) (if (n > 200) 8 else 16) else if (n > 200) 11 else 19, color = seats$fill, line = list(width = 0.5, color = "white"))) %>%
      plotly::layout(
        xaxis = list(visible = FALSE), yaxis = list(visible = FALSE, scaleanchor = "x", range = c(-0.16, 1.03) * max(seats$y)),
        margin = list(l = 0, r = 0, t = 10, b = 10),
        annotations = list(x = 0, y = -0.05 * max(seats$y), text = label, showarrow = FALSE, yanchor = "top",
                           font = list(size = if (is_phone() && length(count) > 2) 13 else 18))) %>%
      clickable(legend = FALSE)
  })

  # The clicked seat opens beside the chamber
  seat <- reactiveVal(NULL)
  observeEvent(input$seat_click, {
    seat(input$seat_click)
    if (is_phone()) open_politician(input$seat_click)   # no room beside the chamber
  })
  observeEvent(selected_term(), seat(NULL))
  observeEvent(input$seat_more, open_politician(seat()))

  output$politicianDetails <- renderUI({
    m <- member_frame(data_react())
    m <- m[m$bioguide %in% seat(), ]
    if (!nrow(m)) return(p("Click on a seat to see who sits there.", style = "color:#666;"))
    tagList(h4(m$Name), politician_photo(m), br(), politician_facts(m),
            actionButton("seat_more", "Full profile", class = "btn-primary"))
  })

  ##### RESULTS #####

  # The recommended clustering for the term, worked out in advance by
  # scripts/precompute_all.R, so Step 5 has something to show from the start.
  do_load_best <- function(key) {
    best <- readRDS(sprintf("data/%s_best_clusters.rds", key))
    m <- member_frame(load_term(key))
    m$Cluster <- best$Cluster[match(m$bioguide, best$bioguide)]
    datasets$members <- m
    last_run$method  <- best_defaults[key, "method"]
    last_run$param   <- best_defaults[key, "k"]
    last_run$cols    <- c("NP1", "NP2")
    last_run$mapping <- best_defaults[key, "mapping"]
    robust_results(NULL)
    clusteringCompleted(TRUE)
    updateSliderInput(session, "kmeans_k", value = best_defaults[key, "k"])
    clusterPlotObject(generateClusterPlot(m, c("NP1", "NP2"), "K-Means", best_defaults[key, "k"]))
  }

  # A new term resets everything worked out for the old one
  observeEvent(selected_term(), {
    datasets$mergedData <- datasets$cleanedData <- datasets$engineeredData <- datasets$transformedData <- NULL
    datasets$variable_contributions <- NULL
    engineered_features(c())
    selected_party(NULL)
    do_load_best(selected_term())
  }, priority = 10)

  observeEvent(input$load_best_results, do_load_best(selected_term()))

  output$selected_period_label  <- renderText(.congress_label(selected_term()))
  output$selected_period_label2 <- renderText(.congress_label(selected_term()))

  # Members in a cluster. Cluster 0 is HDBSCAN's "belongs nowhere".
  clustering_results <- reactive({
    data <- req(datasets$members)
    req("Cluster" %in% names(data))
    data <- data[!is.na(data$Cluster) & data$Cluster != 0, ]
    data$Cluster <- droplevels(data$Cluster)
    data
  })

  is_recommended <- reactive({
    d <- best_defaults[selected_term(), ]
    identical(last_run$method, d$method) && isTRUE(last_run$param == d$k) && identical(last_run$cols, c("NP1", "NP2"))
  })

  output$resultsContent <- renderUI({
    req(clusteringCompleted())
    tagList(
      # Title Section
      fluidRow(
        column(width = 2),
        column(
          width = 8,
          style = "text-align:center; margin-top: 20px;",
          tags$img(src = "Firefly.png", width = "100%", height = "auto", alt = "", style = "border:1px solid #e2e2e2;"),
          h1(uiOutput("dynamicTitle"), style = "margin-top: 20px;"),
          p(paste("PUBLISHED", format(Sys.time(), "%B %d, %Y, at %I:%M %p")), class = "byline")
        ),
        column(width = 2)
      ),
      fluidRow(column(width = 8, offset = 2, uiOutput("resultsIntro"))),

      tags$div(class = "divider"),

      # Party legend
      fluidRow(
        column(
          width = 8, align = "left",
          h4("Color a specific party"),
          fluidRow(class = "party-buttons", lapply(names(PARTY_COLORS), function(party) column(
            width = 3,
            actionButton(paste0("highlight_", party), party,
                         style = paste0("background:", PARTY_COLORS[[party]], "; color:white; width:100%;"))))),
          br(),
          actionButton("reset_colors", "Reset Highlighting", class = "btn btn-default")
        ),
        column(
          width = 4, align = "right",
          selectizeInput("searchPolitician", "Search Politician:",
                         choices = c("Choose a name" = "", sort(isolate(clustering_results())$Name)), selected = ""),
          checkboxInput("color_party", label = HTML("<strong>Color by party</strong>"), value = TRUE)
        )
      ),

      tags$div(class = "divider"),

      # Cluster plots
      fluidRow(
        column(
          width = 10, offset = 1,
          h3("Cluster Visualizations"),
          p("Each circle is one politician. Click a circle to see who it is.", class = "click-hint"),
          uiOutput("clusterPlots"),
          class = "cluster-plot"
        )
      ),

      tags$div(class = "divider"),

      fluidRow(
        column(
          width = 6,
          h3("From Left to Right"),
          p("Every member by voting position, one row per cluster. The black mark is the middle of the cluster. Clusters of one party can overlap here: they also differ on the second dimension, which mostly shows who breaks with their own leadership.", class = "click-hint"),
          plotlyOutput("dwNominatePlot", height = "430px")
        ),
        column(
          width = 6,
          h3("What They Vote For"),
          p("How often each cluster votes yea, by policy area. The outer edge is the cluster that does so most, the center the one that does so least.", class = "click-hint"),
          plotlyOutput("clusterComparisonRadar", height = "430px")
        )
      ),

      tags$div(class = "divider"),

      # Over time
      fluidRow(column(
        width = 10, offset = 1,
        h3("Are the Parties Drifting Apart?"),
        uiOutput("trendText"),
        plotOutput("trendPlot", height = "340px"))),

      tags$div(class = "divider"),

      # Overview of All Clusters
      fluidRow(column(
        width = 10, offset = 1,
        h3("Overview of All Clusters"),
        p("Open a row to see who is in the cluster and who is most active.", tags$span(class = "phone-only", "Swipe the table sideways for more."), style = "color: #666;"))),
      fluidRow(column(width = 12, reactableOutput("clusterComparisonTable"))),
      br(), br()
    )
  })

  output$dynamicTitle <- renderUI({
    n <- nlevels(clustering_results()$Cluster)
    h2(style = "color: #222222; font-weight: bold;",
       HTML(paste0("The ", n, "<span style='font-size: 0.8em; opacity: 0.6;'>-ish</span> Groups of Politicians in the ",
                   input$congress, "th ", chamber_name())))
  })

  output$resultsIntro <- renderUI({
    data <- clustering_results()
    # A cluster belongs to a party if at least nine in ten of its members do
    share <- prop.table(table(data$Cluster, factor(data$Caucus, c("Democrat", "Republican"))), 1)
    dem <- sum(share[, "Democrat"] >= 0.9); rep <- sum(share[, "Republican"] >= 0.9)
    mixed <- nrow(share) - dem - rep
    word <- function(n) if (n < 10) c("no", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine")[n + 1] else n
    split <- sprintf("%s of them Democratic, %s Republican%s", word(dem), word(rep),
                     if (mixed) sprintf(" and %s mixed", word(mixed)) else "")
    how <- if (is_recommended()) {
      d <- best_defaults[selected_term(), ]
      sprintf("Why %s? We tried four to eight, and %s. Draw a random sample of members, run the search again, and on average %.0f%% of each group comes back. The groups come from K-Means on the members' voting positions, the method FiveThirtyEight used.",
              word(d$k), if (d$passed) "this is the largest number that holds up" else "none was fully stable, but this one came closest",
              100 * d$recovery)
    } else {
      sprintf("These are the groups you made in Step 4 with %s on the %s map.", last_run$method, last_run$mapping)
    }
    tagList(
      p(if (nrow(share) == 2 && dem == 1 && rep == 1)
          sprintf("Sorted this way, the members of the %sth %s fall into two groups: the two parties. To see the groups inside them, use K-Means or PAM with a higher number, or map each party on its own.",
                  input$congress, chamber_name())
        else
          sprintf("Two parties, but not two kinds of politician. Sorted by how they vote, the members of the %sth %s fall into %s groups, %s.",
                  input$congress, chamber_name(), word(nrow(share)), split),
        class = "subtitle", style = "text-align:center;"),
      p(how, style = "text-align:center; color:#666;"),
      if (!is_recommended()) p(style = "text-align:center;",
        actionButton("load_best_results", "Back to the recommended groups", icon = icon("bolt")))
    )
  })

  selected_party <- reactiveVal(NULL)
  lapply(names(PARTY_COLORS), function(party)
    observeEvent(input[[paste0("highlight_", party)]], selected_party(party)))
  observeEvent(input$reset_colors, {
    selected_party(NULL)
    updateSelectizeInput(session, "searchPolitician", selected = "")
  })

  # ── Geometry cache for cluster bubble plots ──────────────────────────────────
  # Packing the circles is the slow part and depends only on who is in which
  # cluster, so it is done once per clustering run, not on every highlight.
  clusterGeomCache <- reactive({
    data <- clustering_results()
    lapply(split(data, data$Cluster), function(cd) {
      cd <- cd[order(match(cd$Party, names(PARTY_COLORS)), cd$NP1), ]
      packing <- circleProgressiveLayout(rep(1, nrow(cd)), sizetype = "area")
      list(base = cd, dat_gg = circleLayoutVertices(packing, npoints = 20))
    })
  })

  output$clusterPlots <- renderUI({
    ids <- names(clusterGeomCache())
    div(class = "container-fluid", fluidRow(class = "cluster-grid", lapply(ids, function(id)
      div(class = "col-lg-4 col-md-6",
          girafeOutput(paste0("clusterPlot_", id), width = "100%", height = "320px")))))
  })

  observe({
    cache <- clusterGeomCache()
    # Highlights are read inside the renders, so a click recolors without repacking
    for (id in names(cache)) local({
      cname <- id
      output[[paste0("clusterPlot_", cname)]] <- renderGirafe({
        cached <- req(clusterGeomCache()[[cname]])
        d <- cached$base
        party <- selected_party()
        name <- input$searchPolitician %||% ""
        color <- if (isTRUE(input$color_party %||% TRUE)) PARTY_COLORS[d$Party] else rep("lightgrey", nrow(d))
        hit <- rep(is.null(party) && !nzchar(name), nrow(d))
        if (!is.null(party)) {
          hit <- d$Party == party
          color <- ifelse(hit, PARTY_COLORS[d$Party], "lightgrey")
        }
        # A searched politician beats a highlighted party
        if (nzchar(name)) {
          hit <- d$Name == name
          color[hit] <- PARTY_COLORS[d$Party[hit]]
        }
        g <- cached$dat_gg
        g$fill <- unname(color)[g$id]
        g$alpha <- ifelse(hit, 1, 0.35)[g$id]
        g$tip <- sprintf("%s\n%s, %s", d$Name, d$Party, d$District)[g$id]
        g$who <- d$bioguide[g$id]
        # Double quotes on purpose: ggiraph turns single ones into typographic ’
        g$js <- sprintf('Shiny.setInputValue("member_click","%s",{priority:"event"})', g$who)
        p <- ggplot(g) +
          geom_polygon_interactive(aes(x, y, group = id, fill = fill, alpha = alpha,
                                       tooltip = tip, data_id = who, onclick = js), colour = "black", linewidth = 0.3) +
          scale_fill_identity() + scale_alpha_identity() +
          coord_equal() + theme_void() +
          labs(title = paste("Cluster", cname), subtitle = paste(nrow(d), "members")) +
          theme(plot.title = element_text(size = if (is_phone()) 30 else 17, face = "bold"),
                plot.subtitle = element_text(size = if (is_phone()) 24 else 13, color = "#666666"))
        girafe(ggobj = p, width_svg = 5, height_svg = 5,
               options = list(opts_toolbar(hidden = c("selection", "zoom", "misc")), opts_selection(type = "none"),
                              opts_hover(css = "stroke:#000;stroke-width:2;cursor:pointer;")))
      })
    })
  })

  # Position by cluster
  output$dwNominatePlot <- renderPlotly({
    data <- clustering_results()
    lev <- levels(data$Cluster)
    # Spread members over the height of their row so they can be told apart
    set.seed(1)
    data$Row <- match(data$Cluster, lev) + runif(nrow(data), -0.28, 0.28)
    mid <- data %>% group_by(Cluster) %>% summarise(m = median(NP1, na.rm = TRUE)) %>% mutate(Row = match(Cluster, lev))
    p <- member_plot(data, "NP1", "Row", "Party", PARTY_COLORS, size = 1.5) +
      geom_segment(data = mid, aes(x = m, xend = m, y = Row - 0.36, yend = Row + 0.36), inherit.aes = FALSE,
                   color = "black", linewidth = 1) +
      scale_y_reverse(breaks = seq_along(lev), labels = if (is_phone()) lev else paste("Cluster", lev), minor_breaks = NULL) +
      labs(x = position_label(), y = NULL)
    clickable(p, legend = FALSE)
  })

  # Interactive Radar Chart Comparing Clusters
  output$clusterComparisonRadar <- renderPlotly({
    data <- clustering_results()
    means <- vapply(TOPICS, function(t) tapply(data[[topic_col(t)]], data$Cluster, mean, na.rm = TRUE),
                    numeric(nlevels(data$Cluster)))
    means <- matrix(means, nrow = nlevels(data$Cluster), dimnames = list(levels(data$Cluster), TOPICS))
    use <- head(TOPICS[colSums(!is.finite(means)) == 0], 6)
    if (length(use) < 3) {
      why <- if (input$congress == "107") "Policy areas are only recorded from the 108th Congress on,"
             else "Too few final votes had a policy area in this term,"
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(text = paste0(why, "<br>so the clusters cannot be compared by topic."),
                        x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
                        font = list(size = 14, color = "#666")) %>%
        plotly::layout(xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)))
    }
    fig <- plot_ly(type = "scatterpolar", mode = "lines+markers")
    pal <- hue_pal()(nrow(means))
    for (i in seq_len(nrow(means))) {
      raw <- means[i, use]
      scaled <- vapply(use, function(t) rescale(means[, t], to = c(0, 1))[i], 0)
      fig <- add_trace(fig, r = scaled[c(seq_along(use), 1)], theta = use[c(seq_along(use), 1)],
                       name = paste("Cluster", rownames(means)[i]), fill = "toself", opacity = 0.75,
                       line = list(color = pal[i]), marker = list(color = pal[i]), hoverinfo = "text",
                       text = sprintf("Cluster %s<br>%s: %.0f%% yea", rownames(means)[i], use, 100 * raw)[c(seq_along(use), 1)])
    }
    # Two-word topics on two lines, or the circle has no room left on a phone
    axis_names <- if (is_phone()) gsub(" ", "<br>", use) else use
    fig %>%
      plotly::layout(dragmode = FALSE, margin = if (is_phone()) list(l = 62, r = 62),
                     polar = list(radialaxis = list(range = c(0, 1), showticklabels = FALSE),
                                  angularaxis = list(tickvals = use, ticktext = axis_names)),
                     legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15)) %>%
      config(displayModeBar = FALSE)
  })

  # ── Over time ──
  trend_now <- reactive(TREND[TREND$Chamber == chamber_name(), ])
  gap <- function(d, score, congress) {
    d <- d[d$Score == score & d$Congress == congress, ]
    d$median[d$Party == "Republican"] - d$median[d$Party == "Democrat"]
  }
  output$trendText <- renderUI({
    d <- trend_now()
    np <- c(gap(d, "NP1", 107), gap(d, "NP1", 119))
    dw <- c(gap(d, "DW1", 107), gap(d, "DW1", 119))
    share <- diff(dw) / diff(np)
    # How far each party's middle travelled away from the other's
    travel <- function(p) { v <- d$median[d$Score == "NP1" & d$Party == p]; y <- d$Congress[d$Score == "NP1" & d$Party == p]
                            v[y == 119] - v[y == 107] }
    moved <- c(Republican = travel("Republican"), Democrat = -travel("Democrat"))
    share_word <- function(s) if (s >= 0.85) "nearly all" else if (s >= 0.6) "most" else if (s >= 0.4) "about half" else "the smaller part"
    why <- if (share >= 0.75) "That line rises almost as much, so most of the change comes from who gets elected, not from sitting members changing their minds."
           else if (share >= 0.4) "That line rises too, but less, so new faces explain part of the change and sitting members moving explains the rest."
           else "That line barely rises, so the change comes mostly from sitting members voting differently."
    tagList(
      p(sprintf("Yes. In 2001 the typical Democrat and the typical Republican in the %s stood %.2f points apart on a scale that runs from -1 to +1. By 2025 it was %.2f.",
                chamber_name(), np[1], np[2]),
        sprintf("Republicans account for %s of that: their middle moved %.2f points to the right, while the Democrats' %s.",
                share_word(moved[["Republican"]] / diff(np)), moved[["Republican"]],
                if (abs(moved[["Democrat"]]) < 0.02) "stayed where it was"
                else sprintf("moved %.2f to the left", moved[["Democrat"]])),
        "The solid lines show the middle of each party, worked out anew for every Congress. The dashed lines use one score per career, which cannot move for any single member.", why),
      p("One caution: Congress also chooses which questions come to a recorded vote, and that has changed over the years. Some of the movement may be the agenda rather than the people.",
        style = "color:#666; font-size:13px;"))
  })
  output$trendPlot <- renderPlot({
    d <- trend_now()
    now <- 1789 + 2 * (as.integer(input$congress) - 1)
    ggplot(d, aes(Year, median, color = Party)) +
      geom_ribbon(data = d[d$Score == "NP1", ], aes(ymin = lo, ymax = hi, fill = Party), alpha = 0.13, color = NA) +
      geom_vline(xintercept = now, color = "grey60") +
      annotate("text", x = now, y = Inf, label = paste0(input$congress, "th"), vjust = 1.4,
               hjust = if (is_phone() && now > 2015) 1.15 else -0.15, color = "grey40") +
      geom_line(aes(linetype = Score), linewidth = 1.1) +
      scale_color_manual(values = PARTY_COLORS, name = NULL, aesthetics = c("color", "fill")) +
      scale_linetype_manual(values = c(NP1 = "solid", DW1 = "dashed"), name = NULL,
                            labels = c(NP1 = "This Congress", DW1 = "Whole career")) +
      scale_x_continuous(breaks = seq(2001, 2025, 4), expand = expansion(add = c(0.5, 1.6))) +
      labs(x = NULL, y = "Liberal (-1) to conservative (+1)", caption = "Shaded: the middle 80% of each party.") +
      theme_minimal(base_size = 14) +
      theme(legend.position = "top", legend.key.width = unit(1.4, "cm"), panel.grid.minor = element_blank(),
            legend.box = if (is_phone()) "vertical" else "horizontal", legend.margin = margin(0, 0, 0, 0))
  })

  # Overview table with waffle chart and most active members
  output$clusterComparisonTable <- renderReactable({
    data <- clustering_results()
    cluster_overview <- data %>%
      group_by(Cluster) %>%
      summarise(
        Cluster_Size = n(),
        Typical = Name[which.min((NP1 - median(NP1, na.rm = TRUE))^2 + (NP2 - median(NP2, na.rm = TRUE))^2)],
        Dominant_Party = names(sort(table(Party), decreasing = TRUE))[1],
        Avg_Age = mean(Age, na.rm = TRUE),
        Avg_Experience = mean(Experience, na.rm = TRUE),
        Avg_Attendance = mean(Attendance_Index, na.rm = TRUE),
        Avg_Loyalty = mean(Loyalty_Index, na.rm = TRUE),
        Avg_Winning = mean(Winning_Index, na.rm = TRUE),
        Avg_Activity = mean(Activity_Index, na.rm = TRUE),
        Age_Distribution = list(Age)
      )
    num <- function(name, digits = 2, percent = FALSE)
      colDef(name = name, align = "center", format = colFormat(digits = digits, percent = percent))
    reactable(
      cluster_overview,
      highlight = TRUE, bordered = TRUE, striped = TRUE, fullWidth = TRUE, defaultPageSize = 12,
      columns = list(
        Cluster = colDef(align = "center", minWidth = 70, sticky = "left"),
        Cluster_Size = colDef(name = "Members", align = "center", minWidth = 80),
        Typical = colDef(name = "Typical Member", minWidth = 150),
        Dominant_Party = colDef(name = "Main Party", minWidth = 100, style = function(value)
          list(color = PARTY_COLORS[[value]], fontWeight = "bold")),
        Avg_Age = num("Average Age", 0),
        Avg_Experience = num("Years in Congress", 1),
        Avg_Attendance = num("Attendance", 0, TRUE),
        Avg_Loyalty = num("Votes with Party", 0, TRUE),
        Avg_Winning = num("Winning Score"),
        Avg_Activity = num("Activity"),
        Age_Distribution = colDef(name = "Age Distribution", align = "center",
                                  cell = function(values) sparkline(values, type = "box"))
      ),
      details = function(index) {
        cluster_id <- cluster_overview$Cluster[index]
        cluster_data <- data[data$Cluster == cluster_id, ]

        counts <- table(factor(cluster_data$Party, names(PARTY_COLORS)))
        counts <- counts[counts > 0]
        labels <- sprintf("%s (%.0f%%)", names(counts), 100 * counts / sum(counts))
        output[[paste0("partyWaffle_", cluster_id)]] <- renderPlot(print(
          waffle_gg(parts = setNames(as.integer(counts), labels), rows = 10,
                    colors = setNames(PARTY_COLORS[names(counts)], labels),
                    title = paste("Party Composition in Cluster", cluster_id), legend_pos = "bottom") +
            theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid = element_blank()) +
            if (is_phone()) theme(plot.title = element_text(size = 12))))

        output[[paste0("topActivists_", cluster_id)]] <- renderTable({
          cluster_data %>% arrange(desc(Activity_Index)) %>% head(5) %>%
            transmute(Name, Party, District, `Bills written` = as.integer(BILLS),
                      `Became law` = as.integer(LAWS), Activity = Activity_Index)
        }, striped = TRUE, bordered = TRUE, hover = TRUE)

        div(style = "padding: 16px; display: flex; flex-wrap: wrap;",
            div(style = "flex: 1; min-width: 300px; padding: 10px;",
                h6("Party Composition:"), plotOutput(paste0("partyWaffle_", cluster_id), height = "300px")),
            div(style = "flex: 1; min-width: 300px; padding: 10px;",
                h6("Top 5 by Activity Index:"), tableOutput(paste0("topActivists_", cluster_id))))
      },
      theme = reactableTheme(headerStyle = list(background = "#f7f7f7"), borderColor = "#dfe2e5")
    )
  })
})
