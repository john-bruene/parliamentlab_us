# Home and reference tabs.
#
# Follows the EU version's landing page: a welcome callout, a data-source
# callout, and a pair of rounded panels explaining the guided and expert paths
# through the application.

home_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(
        9,
        callout(
          background = CALLOUT_LAVENDER,
          shiny::p(
            "Welcome to this interactive application, built to explore how ",
            "members of the US Congress group together by the way they vote. ",
            "The two parties disagreeing is not the interesting part, and any ",
            "method will find it. The question here is what kinds of member ",
            "exist ", shiny::tags$em("inside"), " each party, and whether ",
            "those kinds hold together across twenty-five years. ",
            shiny::tags$strong("New to this? "),
            "Every step explains itself, and you can click any point in any ",
            "chart to see which politician it is."
          )
        ),
        callout(
          background = CALLOUT_CREAM,
          shiny::p(
            "The data come from ", shiny::tags$em("Voteview"), " at UCLA, ",
            "which publishes every recorded vote in the House and Senate ",
            "along with member biographies and the standard NOMINATE ",
            "ideology scores. This application covers the 103rd Congress ",
            "onward, and displays the 107th (2001) to the present. ",
            "Portraits are public domain, from the ",
            shiny::tags$em("unitedstates/images"), " project."
          )
        )
      ),
      shiny::column(
        3,
        shiny::div(
          style = "text-align:center; padding-top:8px;",
          shiny::div(
            style = "font-size:52px; line-height:1;", "\U0001F3DB\UFE0F"
          ),
          shiny::p(
            style = "margin-top:10px; color:#6c757d; font-size:14px;",
            "Sister project to ", shiny::tags$em("ParliamentLab EU"), ", which ",
            "covers the European Parliament."
          ),
          shiny::a(
            href = "https://doi.org/10.5281/zenodo.21863149",
            target = "_blank", "See the EU version"
          )
        )
      )
    ),

    shiny::hr(),
    shiny::h3("How to use this app \U0001F4CB",
              style = "text-align:center; margin:20px 0 24px 0;"),

    shiny::fluidRow(
      shiny::column(
        6,
        mode_panel(
          "Guided mode:", background = CALLOUT_GREEN,
          shiny::tags$ul(
            style = "font-size:16px; line-height:1.9;",
            shiny::tags$li("Work left to right through the steps."),
            shiny::tags$li("Leave every setting at its default value."),
            shiny::tags$li(
              shiny::tags$strong("Click any point"), " in any chart to see ",
              "who that politician is."
            ),
            shiny::tags$li("Finish at Results for the summary.")
          )
        )
      ),
      shiny::column(
        6,
        mode_panel(
          "Expert mode:", background = CALLOUT_BLUE,
          shiny::tags$ul(
            style = "font-size:16px; line-height:1.9;",
            shiny::tags$li("Jump between steps in any order."),
            shiny::tags$li(
              "Change the method, the number of groups and which votes ",
              "count, all on the Clustering step."
            ),
            shiny::tags$li("Open the fit diagnostics to see what each choice costs."),
            shiny::tags$li("Compare the two ideology scores against each other.")
          )
        )
      )
    )
  )
}


reference_ui <- function(id) {
  shiny::navlistPanel(
    widths = c(3, 9),

    shiny::tabPanel(
      "Sources",
      shiny::h4("Data"),
      shiny::tags$ul(
        shiny::tags$li(
          shiny::tags$strong("Voteview (UCLA). "),
          "Roll-call records, member data and NOMINATE scores. ",
          shiny::a(href = "https://voteview.com", "voteview.com", target = "_blank")
        ),
        shiny::tags$li(
          shiny::tags$strong("unitedstates/images. "),
          "Member portraits, public domain."
        )
      ),
      shiny::h4("Related work"),
      shiny::tags$ul(
        shiny::tags$li(
          "ParliamentLab EU, the sister project, archived at ",
          shiny::a(href = "https://doi.org/10.5281/zenodo.21863149",
                   "10.5281/zenodo.21863149", target = "_blank"), "."
        ),
        shiny::tags$li(
          "The framing of the central question follows FiveThirtyEight's ",
          "treatment of factions inside the parties."
        )
      )
    ),

    shiny::tabPanel(
      "Glossary",
      shiny::h5("Position this Congress (Nokken-Poole)"),
      shiny::p(
        "Where a member sits on a left-right scale, re-estimated separately ",
        "in every Congress. It can show a sitting member moving over time."
      ),
      shiny::h5("Career position (DW-NOMINATE)"),
      shiny::p(
        "The same idea, but a single number for a member's whole career. It ",
        "never changes, so when a chamber's average shifts, that shift can ",
        "only come from different people being elected."
      ),
      shiny::h5("Groups"),
      shiny::p(
        "Members who vote together most often. Groups are found inside a ",
        "single Congress and are not carried across Congresses: group 3 in ",
        "one Congress has nothing to do with group 3 in another."
      ),
      shiny::h5("Which votes count"),
      shiny::p(
        "Votes where almost everyone agreed tell you nothing about how ",
        "members differ. The Clustering step lets you exclude them. Leave it ",
        "alone unless you want to test whether a pattern depends on them."
      )
    ),

    shiny::tabPanel(
      "Method",
      shiny::h5("Who is included"),
      shiny::p(
        "Non-voting delegates for DC and the territories are excluded from ",
        "every Congress: they cannot vote on final passage, and they appear ",
        "in the source only in some Congresses, which would make the chamber ",
        "change size over time for reasons unrelated to voting. Presidential ",
        "positions, which Voteview records as votes, are excluded too."
      ),
      shiny::h5("How groups are found"),
      shiny::p(
        "Members are compared by how often they vote the same way, and ",
        "grouped by Ward's method. Missing votes are ignored pairwise rather ",
        "than counted as agreement or disagreement."
      ),
      shiny::h5("How many groups"),
      shiny::p(
        "The recommendation comes from the elbow of the dispersion curve. The ",
        "more common silhouette statistic is shown but not used to choose: on ",
        "this kind of data it falls steadily as groups are added, so its best ",
        "score is almost always the smallest number of groups allowed."
      )
    )
  )
}
