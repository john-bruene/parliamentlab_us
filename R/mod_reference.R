# Introduction and reference modules.
#
# The introduction states the question and the caveat before the user reaches
# any chart. The reference tab carries the glossary and sources, following the
# EU version's References and Glossary panels.

introduction_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_columns(
    col_widths = c(7, 5),

    bslib::card(
      bslib::card_header("What this is"),
      bslib::card_body(
        shiny::p(
          "Roll-call voting in the US Congress, from the 103rd to the ",
          "current one. Every recorded vote by every member, from Voteview ",
          "at UCLA."
        ),
        shiny::h5("The question"),
        shiny::p(
          "That the two parties vote differently is not a finding. The first ",
          "NOMINATE dimension already captures it, and clustering a whole ",
          "chamber only reproduces it."
        ),
        shiny::p(
          "The question worth asking is what types of member exist ",
          shiny::em("inside"), " each party, and whether those types sharpen, ",
          "blur or reshuffle across twenty-five years."
        ),
        shiny::h5("Why you are asked to choose"),
        shiny::p(
          "Several decisions here change the answer and have no single ",
          "correct setting: how many groups to look for, whether to cluster ",
          "within parties or remove the party axis first, and which votes to ",
          "count. Rather than fix them silently, the tool exposes them and ",
          "shows what each costs."
        )
      )
    ),

    bslib::card(
      bslib::card_header("The caveat to read first"),
      bslib::card_body(
        shiny::p(
          "Across this period both the number and the kind of recorded votes ",
          "changed a great deal. In the House the count swings roughly ",
          "two-fold between Congresses. In the Senate the share of votes ",
          "where almost nobody dissented fell from about 28% in the 107th ",
          "Congress to under 1% in the 119th."
        ),
        shiny::p(
          shiny::strong("This can manufacture a trend."),
          " If lopsided votes stop being recorded, the remaining record looks ",
          "more contested even if no member changed their behaviour."
        ),
        shiny::p(
          "The vote filter in the header is the guard. Raising it excludes ",
          "lopsided votes; a trend that survives is a trend in behaviour, and ",
          "one that vanishes was a trend in the agenda."
        ),
        shiny::hr(),
        shiny::p(
          class = "small text-muted",
          "Groups are found within a single Congress and are never matched ",
          "across Congresses. A group numbered 3 in one Congress has no ",
          "relationship to a group numbered 3 in another."
        )
      )
    )
  )
}


reference_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::navlistPanel(
    widths = c(3, 9),

    shiny::tabPanel(
      "Sources",
      shiny::h4("Data"),
      shiny::tags$ul(
        shiny::tags$li(
          shiny::strong("Voteview (UCLA). "),
          "Roll-call records, member data and NOMINATE scores. ",
          shiny::a(href = "https://voteview.com", "voteview.com",
                   target = "_blank")
        )
      ),
      shiny::h4("Related work"),
      shiny::tags$ul(
        shiny::tags$li(
          "ParliamentLab EU, the sister project on the European Parliament, ",
          "archived at ",
          shiny::a(href = "https://doi.org/10.5281/zenodo.21863149",
                   "10.5281/zenodo.21863149", target = "_blank"), "."
        )
      ),
      shiny::h4("Reproducing this"),
      shiny::p(
        "The repository holds the build scripts and derived data, not the raw ",
        "downloads. ", shiny::code("scripts/build_us_data.R"),
        " regenerates everything from Voteview."
      )
    ),

    shiny::tabPanel(
      "Glossary",
      shiny::h5("DW-NOMINATE"),
      shiny::p(
        "A member's position on a left-right scale, estimated across their ",
        "whole career as a single number. Because it never changes for a ",
        "member, any movement in a chamber average comes only from members ",
        "being replaced."
      ),
      shiny::h5("Nokken-Poole"),
      shiny::p(
        "The same idea, re-estimated separately in each Congress. It can ",
        "show a sitting member moving, at the cost of being sensitive to ",
        "which votes that Congress happened to record."
      ),
      shiny::h5("Rice cohesion"),
      shiny::p(
        "How unified a party is on a vote: 1 when it votes as a bloc, 0 when ",
        "it splits evenly. Averaged over the votes included by the filter."
      ),
      shiny::h5("Minority share"),
      shiny::p(
        "The fraction of those voting who were on the losing side. Near zero ",
        "means near-unanimous, and such votes separate almost nobody. The ",
        "filter works on this quantity."
      ),
      shiny::h5("Silhouette and elbow"),
      shiny::p(
        "Two ways of judging how many groups to look for. The silhouette ",
        "measures separation but declines steadily as groups increase on ",
        "data of this shape, so its maximum is not informative here. The ",
        "elbow looks for where adding a group stops reducing spread, and is ",
        "what the recommendation uses."
      ),
      shiny::h5("Residualised"),
      shiny::p(
        "Removing the dominant axis of the voting record before clustering. ",
        "In the US that axis is party: it carries about 84% of all variation ",
        "and correlates with party at 0.99."
      )
    ),

    shiny::tabPanel(
      "Method",
      shiny::h5("What is precomputed"),
      shiny::p(
        "Measures are computed at 21 filter settings and both score variants. ",
        "Clustering stores the merge structure rather than fixed labels, so ",
        "any number of groups is available instantly."
      ),
      shiny::h5("Who is included"),
      shiny::p(
        "Non-voting delegates for DC and the territories are excluded from ",
        "every Congress. They cannot vote on final passage, and they appear ",
        "in the source only in Congresses 103, 110, 111 and 116 to 119, ",
        "because their voting rights were granted and repealed with changes ",
        "in House control. Keeping them would make the chamber's membership ",
        "change over time for reasons unrelated to voting."
      ),
      shiny::p(
        "Presidential positions, which Voteview records as vote rows, are ",
        "excluded. Members voting on fewer than a quarter of the included ",
        "votes are left out of clustering, since their record is too sparse ",
        "to place."
      ),
      shiny::h5("Clustering"),
      shiny::p(
        "Members are compared by how often they vote together, and grouped by ",
        "Ward's method. Missing votes are excluded pairwise rather than ",
        "treated as agreement or disagreement."
      )
    )
  )
}
