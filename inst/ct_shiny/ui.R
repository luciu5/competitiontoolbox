## Load libraries
require(competitiontoolbox)

source(file.path(getwd(), "R/modelRegistry.R"))

## Sponsor footer for Shiny interface
logoURL <- "https://CRAN.R-project.org/package=antitrust"
logoSrc <- "logo.png"
logoAlt <- "competitiontoolbox sponsor logo"

equilibrium_panel <- function(suffix) {
  tagList(
    h4("Equilibrium checks"),
    helpText("Each row reports a check of the baseline (pre) or simulated market (post).",
             "Review any fail status. Checks marked not_run or unavailable give no verdict."),
    tableOutput(paste0("equilibrium", suffix)),
    actionButton(paste0("saveComparison", suffix), "Save for comparison")
  )
}

app_theme <- bslib::bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#185a7d",
  secondary = "#5f6f7a",
  success = "#2e7d5b",
  danger = "#a13d3d",
  base_font = "Arial"
)

app_css <- tags$style(HTML("
  body {
    background: #f6f8fa;
  }
  .navbar-brand {
    font-weight: 700;
  }
  .ct-page {
    padding-block: 1rem 1.5rem;
  }
  .ct-title {
    margin: 0 0 1rem;
    font-size: 1.75rem;
    font-weight: 700;
  }
  .ct-section-title {
    margin: 0 0 .75rem;
    font-size: 1.25rem;
    font-weight: 700;
  }
  .ct-sidebar h5 {
    margin-top: 0;
  }
  .ct-sponsor {
    display: flex;
    align-items: center;
    justify-content: center;
    gap: .5rem;
    margin-top: 1rem;
    padding-top: 1rem;
    border-top: 1px solid #d9e1e8;
    color: #5f6f7a;
    font-size: .85rem;
  }
  .ct-sponsor img {
    height: 40px;
  }
  .ct-action-row {
    display: flex;
    justify-content: flex-end;
    margin-top: .75rem;
  }
  .ct-table-card .card-body {
    overflow-x: auto;
  }
  .ct-note,
  .ct-description {
    margin-top: 1rem;
    padding: .75rem 1rem;
    border-left: 4px solid #9ab3c5;
    background: #eef4f8;
    color: #344552;
  }
  .ct-message-warning {
    color: #9a6700;
  }
  .ct-message-error {
    color: #b42318;
  }
  .ct-plot-output {
    min-height: 520px;
  }
  pre.shiny-text-output {
    white-space: pre-wrap;
  }
"))

sponsor_footer <- function() {
  tags$div(
    class = "ct-sponsor",
    tags$span("Supported by"),
    tags$a(
      href = logoURL,
      target = "_blank",
      tags$img(src = logoSrc, alt = logoAlt)
    )
  )
}

run_button <- function(inputId, label = "Simulate") {
  actionButton(
    inputId = inputId,
    label = label,
    icon = icon("play"),
    class = "btn-primary"
  )
}

note_box <- function(...) {
  tags$div(class = "ct-note", ...)
}

description_box <- function(outputId) {
  tags$div(
    class = "ct-description",
    h5(tags$b("Description:")),
    textOutput(outputId)
  )
}

simulation_layout <- function(title, sidebar, input_output, simulate_id, result_tabs) {
  tags$div(
    class = "ct-page",
    h1(class = "ct-title", title),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        class = "ct-sidebar",
        width = 330,
        sidebar,
        sponsor_footer()
      ),
      bslib::card(
        class = "ct-table-card",
        bslib::card_header("Enter Inputs"),
        input_output,
        tags$div(class = "ct-action-row", run_button(simulate_id))
      ),
      result_tabs
    )
  )
}

horizontal_results_tabs <- function() {
  bslib::navset_card_tab(
    id = "inTabset",
    bslib::nav_panel(
      "Summary",
      value = "respanel",
      tableOutput("results"),
      note_box(
        tags$b("Note: "),
        "With observed prices, industry and merging-party changes use the post-merger basket. ",
        "A negative Consumer Harm number denotes benefit, while a negative Producer Benefit number denotes harm. ",
        "Numbers in parentheses denote harm and benefit as a percentage of post-merger revenues."
      )
    ),
    bslib::nav_panel(
      "Details",
      value = "detpanel",
      tableOutput("results_shareOut"),
      tableOutput("results_detailed")
    ),
    bslib::nav_panel(
      "Elasticities",
      value = "elastpanel",
      radioButtons("pre_elast", "", choices = c("Pre-Merger", "Post-Merger"), inline = TRUE),
      tableOutput("results_mktelast"),
      tableOutput("results_elast"),
      conditionalPanel(
        "input.supply != 'Cournot'",
        checkboxInput("diversions", "Report diversion ratios", value = FALSE),
        note_box(
          tags$b("Note: "),
          "Diagonal elements are own-price elasticities. Off-diagonal elements are cross-price elasticities of row with respect to column."
        )
      ),
      conditionalPanel(
        "input.supply == 'Cournot'",
        note_box(tags$b("Note: "), "Above are own-price elasticities.")
      )
    ),
    bslib::nav_panel(
      "Diagnostics",
      value = "diagpanel",
      h4("Calibration differences (%)"),
      tableOutput("results_diag_elast"),
      tableOutput("results_diagnostics"),
      htmlOutput("overIDText"),
      equilibrium_panel(""),
      h4("Parameters"),
      verbatimTextOutput("parameters"),
      helpText("See the", tags$a(href = "https://oligopod.github.io/antitrust/articles/Workflow.html", target = "_blank", rel = "noopener noreferrer", "antitrust"), "package vignette for more details about the parameters displayed here.")
    ),
    bslib::nav_panel("R Code", value = "codepanel", verbatimTextOutput("results_code")),
    bslib::nav_panel(
      "Messages",
      value = "msgpanel",
      h4("Warnings"),
      span(class = "ct-message-warning", textOutput("warnings")),
      h4("Errors"),
      span(class = "ct-message-error", textOutput("errors"))
    ),
    title = "Results"
  )
}

vertical_results_tabs <- function() {
  bslib::navset_card_tab(
    id = "inTabsetVertical",
    bslib::nav_panel(
      "Summary",
      value = "respanelVertical",
      tableOutput("resultsVertical"),
      note_box(
        tags$b("Note: "),
        "The grid provides shares without market size. Welfare figures use normalized shares and do not represent market-wide dollar totals. ",
        "A negative Consumer Harm number denotes benefit, while a negative Producer Benefit number denotes harm."
      )
    ),
    bslib::nav_panel(
      "Details",
      value = "detpanelVertical",
      tableOutput("results_shareOutVertical"),
      tableOutput("results_detailedVertical")
    ),
    bslib::nav_panel(
      "Elasticities",
      value = "elastpanelVertical",
      radioButtons("pre_elastVertical", "", choices = c("Pre-Merger", "Post-Merger"), inline = TRUE),
      tableOutput("results_mktelastVertical"),
      tableOutput("results_elastVertical"),
      conditionalPanel(
        "input.supplyVertical != 'Cournot'",
        checkboxInput("diversionsVertical", "Report diversion ratios", value = FALSE),
        note_box(
          tags$b("Note: "),
          "Diagonal elements are own-price elasticities. Off-diagonal elements are cross-price elasticities of row with respect to column."
        )
      ),
      conditionalPanel(
        "input.supplyVertical == 'Cournot'",
        note_box(tags$b("Note: "), "Above are own-price elasticities.")
      )
    ),
    bslib::nav_panel(
      "Diagnostics",
      value = "diagpanelVertical",
      h4("Calibration differences (%)"),
      tableOutput("results_diag_elastVertical"),
      tableOutput("results_diagnosticsVertical"),
      htmlOutput("overIDTextVertical"),
      equilibrium_panel("Vertical"),
      h4("Parameters"),
      verbatimTextOutput("parametersVertical"),
      helpText("See the", tags$a(href = "https://oligopod.github.io/vertical/articles/linked-supply-chain-merger.html", target = "_blank", rel = "noopener noreferrer", "vertical"), "package vignette for more details about the parameters displayed here.")
    ),
    bslib::nav_panel("R Code", value = "codepanelVertical", verbatimTextOutput("results_codeVertical")),
    bslib::nav_panel(
      "Messages",
      value = "msgpanelVertical",
      h4("Warnings"),
      span(class = "ct-message-warning", textOutput("warningsVertical")),
      h4("Errors"),
      span(class = "ct-message-error", textOutput("errorsVertical"))
    ),
    title = "Results"
  )
}

trade_results_tabs <- function(type) {
  is_tariff <- identical(type, "Tariffs")
  suffix <- if (is_tariff) "Tariffs" else "Quota"
  id <- if (is_tariff) "inTabsetTariffs" else "inTabsetQuota"
  res <- if (is_tariff) "respanelTariffs" else "respanelQuota"
  det <- if (is_tariff) "detpanelTariffs" else "detpanelQuota"
  elast_panel <- if (is_tariff) "elastpanelTariffs" else "elastpanelQuota"
  diag <- if (is_tariff) "diagpanelTariffs" else "diagpanelQuota"
  code <- if (is_tariff) "codepanelTariffs" else "codepanelQuota"
  msg <- if (is_tariff) "msgpanelTariffs" else "msgpanelQuota"
  current_label <- if (is_tariff) "Current Tariff" else "Current Quota"
  new_label <- if (is_tariff) "New Tariff" else "New Quota"
  supply_input <- if (is_tariff) "input.supplyTariffs" else "input.supplyQuota"

  bslib::navset_card_tab(
    id = id,
    bslib::nav_panel(
      "Summary",
      value = res,
      tableOutput(paste0("results", suffix)),
      note_box(
        tags$b("Note: "),
        "With observed prices, the industry change compares the cost of the post-policy basket at new and old prices. ",
        "Group averages use post-policy shares. Negative harm indicates a benefit."
      )
    ),
    bslib::nav_panel(
      "Details",
      value = det,
      tableOutput(paste0("results_shareOut", suffix)),
      tableOutput(paste0("results_detailed", suffix)),
      helpText(if (is_tariff) {
        "Tariffs are shown as percentages of consumer price. An input of 0.25 appears as 25."
      } else {
        "Quotas are shown as percentages of current output. Inf means no limit."
      })
    ),
    bslib::nav_panel(
      "Elasticities",
      value = elast_panel,
      radioButtons(paste0("pre_elast", suffix), "", choices = c(current_label, new_label), inline = TRUE),
      tableOutput(paste0("results_mktelast", suffix)),
      tableOutput(paste0("results_elast", suffix)),
      conditionalPanel(
        paste0(supply_input, " !== 'Cournot'"),
        checkboxInput(paste0("diversions", suffix), "Report diversion ratios", value = FALSE),
        note_box(
          tags$b("Note: "),
          "Diagonal elements are own-price elasticities. Off-diagonal elements are cross-price elasticities of row with respect to column."
        )
      ),
      conditionalPanel(
        paste0(supply_input, " == 'Cournot'"),
        note_box(tags$b("Note: "), "Above are own-price elasticities.")
      )
    ),
    bslib::nav_panel(
      "Diagnostics",
      value = diag,
      h4("Inputted vs. Fitted Values"),
      tableOutput(paste0("results_diag_elast", suffix)),
      tableOutput(paste0("results_diagnostics", suffix)),
      htmlOutput(paste0("overIDText", suffix)),
      equilibrium_panel(suffix),
      h4("Parameters"),
      verbatimTextOutput(paste0("parameters", suffix)),
      helpText("See the", tags$a(href = "https://oligopod.github.io/trade/articles/Reference.html", target = "_blank", rel = "noopener noreferrer", "trade"), "package vignette for more details about the parameters displayed here.")
    ),
    bslib::nav_panel("R Code", value = code, verbatimTextOutput(paste0("results_code", suffix))),
    bslib::nav_panel(
      "Messages",
      value = msg,
      h4("Warnings"),
      verbatimTextOutput(paste0("warnings", suffix)),
      h4("Errors"),
      verbatimTextOutput(paste0("errors", suffix))
    ),
    title = "Results"
  )
}

horizontal_merger_page <- function() {
  simulation_layout(
    "Simulate a Horizontal Merger",
    tagList(
      htmlOutput("urlText"),
      hr(),
      h5(tags$b("Directions:")),
      helpText(tags$ul(
        tags$li("Copy and paste or manually enter market data into the Inputs table."),
        tags$li("Click Simulate to simulate a merger between 'Firm1' and 'Firm2'."),
        tags$li("See the", tags$a(href = "https://oligopod.github.io/antitrust/articles/Workflow.html", target = "_blank", rel = "noopener noreferrer", "antitrust"), "package vignette for more details about the models used.")
      )),
      hr(),
      radioButtons("calcElast", "Calibrate model parameters using:", choices = c("market elasticity and 1 or more margins", "2 or more margins")),
      conditionalPanel(
        condition = "input.calcElast.includes('elasticity') == true",
        numericInput("enterElast", "Enter Market Elasticity:", value = -1, min = -Inf, max = 0, step = .1)
      ),
      hr(),
      conditionalPanel(
        condition = "input.supply === 'Bertrand' && (input.calcElast.includes('elasticity') ? input.demand1 === 'logit' : input.demand2 === 'logit (unknown elasticity)')",
        checkboxInput("combineProducts", "Combine the merging firms’ offerings into one product", FALSE)
      ),
      radioButtons("supply", "Competitive Interaction:", choices = c("Bertrand", "2nd Score Auction", "Cournot")),
      conditionalPanel(
        condition = "input.supply == 'Bertrand' & input.calcElast.includes('elasticity') == true",
        selectInput("demand1", "Demand Specification:", choices = model_demand_choices("Horizontal", "Bertrand", TRUE))
      ),
      conditionalPanel(
        condition = "input.supply == 'Bertrand' & input.calcElast.includes('elasticity') == false",
        selectInput("demand2", "Demand Specification:", choices = model_demand_choices("Horizontal", "Bertrand", FALSE))
      ),
      conditionalPanel(
        condition = "input.supply == '2nd Score Auction' & input.calcElast.includes('elasticity') == true",
        selectInput("demand3", "Demand Specification:", choices = model_demand_choices("Horizontal", "2nd Score Auction", TRUE)),
        helpText(tags$b("Note:"), "2nd Score Auction only requires a single price.")
      ),
      conditionalPanel(
        condition = "input.supply == '2nd Score Auction' & input.calcElast.includes('elasticity') == false",
        selectInput("demand4", "Demand Specification:", choices = model_demand_choices("Horizontal", "2nd Score Auction", FALSE)),
        helpText(tags$b("Note:"), "2nd Score Auction does not require prices.")
      ),
      conditionalPanel(
        condition = "input.supply == 'Cournot' & input.calcElast.includes('elasticity') == true",
        selectInput("demand5", "Demand Specification:", choices = model_demand_choices("Horizontal", "Cournot", TRUE)),
        helpText(tags$b("Note:"), "Linear and loglinear Cournot use only the first non-missing inputted price and product name.")
      ),
      conditionalPanel(
        condition = "input.supply == 'Cournot' & input.calcElast.includes('elasticity') == false",
        selectInput("demand6", "Demand Specification:", choices = model_demand_choices("Horizontal", "Cournot", FALSE)),
        helpText(tags$b("Note:"), "Linear and loglinear Cournot use only the first non-missing inputted price and product name.")
      ),
      conditionalPanel(
        condition = "input.supply == 'Bertrand' & input.demand1.includes('aids') == true & input.calcElast.includes('elasticity') == true",
        helpText(tags$b("Note:"), "'aids' does not require pricing information.")
      ),
      conditionalPanel(
        condition = "input.supply == 'Bertrand' & input.demand2.includes('aids') == true & input.calcElast.includes('elasticity') == false",
        helpText(tags$b("Note:"), "'aids' does not require pricing information.")
      )
    ),
    rHandsontableOutput("hot"),
    "simulate",
    horizontal_results_tabs()
  )
}

vertical_merger_page <- function() {
  simulation_layout(
    "Simulate a Merger in a Supply Chain",
    tagList(
      htmlOutput("urlTextVertical"),
      hr(),
      h5(tags$b("Directions:")),
      helpText(tags$ul(
        tags$li("Copy and paste or manually enter market data into the Inputs table."),
        tags$li(htmlOutput("directionsVertical")),
        tags$li("See the", tags$a(href = "https://oligopod.github.io/vertical/articles/linked-supply-chain-merger.html", target = "_blank", rel = "noopener noreferrer", "vertical"), "package vignette for more details about the models used.")
      )),
      hr(),
      sliderInput("addRowsVertical", "Add rows to Inputs table:", value = 10, min = 5, max = 50, step = 5),
      selectInput("mergerTypeVertical", "Merger Type:", choices = c("Upstream", "Downstream", "Vertical")),
      radioButtons("supplyVertical", "Competitive Interaction:", choices = c("Bertrand", "2nd Score Auction")),
      conditionalPanel(
        condition = "input.supplyVertical == 'Bertrand'",
        selectInput("demandVertical1", "Downstream Demand Specification:", choices = model_demand_choices("Vertical", "Bertrand", TRUE)),
        helpText(tags$b("Note:"), "Share of outside good implied by the sum of inside product shares. Price of outside good fixed at 0.")
      ),
      conditionalPanel(
        condition = "input.supplyVertical == '2nd Score Auction'",
        selectInput("demandVertical2", "Downstream Demand Specification:", choices = model_demand_choices("Vertical", "2nd Score Auction", TRUE)),
        helpText(tags$b("Note:"), "Share of outside good implied by the sum of inside product shares. Price of outside good fixed at 0.")
      )
    ),
    rHandsontableOutput("hotVertical"),
    "simulateVertical",
    vertical_results_tabs()
  )
}

tariffs_page <- function() {
  simulation_layout(
    "Simulate a Tariff",
    tagList(
      htmlOutput("urlTextTariffs"),
      hr(),
      h5(tags$b("Directions:")),
      helpText(tags$ul(
        tags$li("Copy and paste or manually enter market data into the Inputs table."),
        tags$li("Enter tariffs as fractions of consumer price, then click Simulate."),
        tags$li("Convert statutory duties once with trade::tariff_rate(t) or t / (1 + t). Enter 0.20 for a 25% statutory duty."),
        tags$li("The default example raises the consumer-price tariff fraction from 0.05 to 0.25 on products produced by 'Firm1' and 'Firm2'."),
        tags$li("An asterisk marks a positive tariff in either period. The foreign and domestic groups reflect tariff exposure, which may differ from actual origin.")
      )),
      hr(),
      sliderInput("addRowsTariffs", "Add rows to Inputs table:", value = 10, min = 5, max = 50, step = 5),
      radioButtons("calcElastTariffs", "Calibrate model parameters using:", choices = c("market elasticity AND 1 or more margins", "2 or more margins")),
      conditionalPanel(
        condition = "input.calcElastTariffs.includes('elasticity') == true ",
        numericInput("enterElastTariffs", "Enter Market Elasticity:", value = -1, min = -Inf, max = 0, step = .1)
      ),
      hr(),
      radioButtons("supplyTariffs", "Competitive Interaction:", choices = c("Bertrand", "Monopolistic Competition", "Cournot")),
      conditionalPanel(
        condition = "input.supplyTariffs == 'Bertrand' & input.calcElastTariffs.includes('elasticity') == true",
        selectInput("demandTariffs1", "Demand Specification:", choices = model_demand_choices("Tariffs", "Bertrand", TRUE))
      ),
      conditionalPanel(
        condition = "input.supplyTariffs == 'Bertrand' & input.calcElastTariffs.includes('elasticity') == false",
        selectInput("demandTariffs2", "Demand Specification:", choices = model_demand_choices("Tariffs", "Bertrand", FALSE))
      ),
      conditionalPanel(
        condition = "input.supplyTariffs == 'Cournot' & input.calcElastTariffs.includes('elasticity') == true",
        selectInput("demandTariffs3", "Demand Specification:", choices = model_demand_choices("Tariffs", "Cournot", TRUE)),
        helpText(tags$b("Note:"), "Linear and loglinear Cournot use only the first non-missing inputted price and product name.")
      ),
      conditionalPanel(
        condition = "input.supplyTariffs == 'Cournot' & input.calcElastTariffs.includes('elasticity') == false",
        selectInput("demandTariffs4", "Demand Specification:", choices = model_demand_choices("Tariffs", "Cournot", FALSE)),
        helpText(tags$b("Note:"), "Linear and loglinear Cournot use only the first non-missing inputted price and product name.")
      ),
      conditionalPanel(
        condition = "input.supplyTariffs == 'Monopolistic Competition' & input.calcElastTariffs.includes('elasticity') == true",
        selectInput("demandTariffs5", "Demand Specification:", choices = model_demand_choices("Tariffs", "Monopolistic Competition", TRUE))
      ),
      conditionalPanel(
        condition = "input.supplyTariffs == 'Monopolistic Competition' & input.calcElastTariffs.includes('elasticity') == false",
        selectInput("demandTariffs6", "Demand Specification:", choices = model_demand_choices("Tariffs", "Monopolistic Competition", FALSE))
      ),
      conditionalPanel(
        condition = "input.supplyTariffs == 'Bertrand' && input.calcElastTariffs.includes('elasticity') == true && input.demandTariffs1 == 'aids'",
        helpText(tags$b("Note:"), "aids does not require pricing information.")
      ),
      conditionalPanel(
        condition = "input.supplyTariffs == 'Bertrand' && input.calcElastTariffs.includes('elasticity') == false && input.demandTariffs2 == 'aids (unknown elasticity)'",
        helpText(tags$b("Note:"), "aids does not require pricing information.")
      )
    ),
    rHandsontableOutput("hotTariffs"),
    "simulateTariffs",
    trade_results_tabs("Tariffs")
  )
}

quotas_page <- function() {
  simulation_layout(
    "Simulate a Quota",
    tagList(
      htmlOutput("urlTextQuota"),
      hr(),
      h5(tags$b("Directions:")),
      helpText(tags$ul(
        tags$li("Copy and paste or manually enter market data into the Inputs table."),
        tags$li("Click Simulate to simulate a quota."),
        tags$li("Enter quotas as fractions of current output. Blank cells or Inf mean unlimited output. The example caps Firm1 and Firm2 at 0.75 of current output, starting from no limit."),
        tags$li("An asterisk marks a finite quota in either period, even if it never binds. The foreign and domestic groups reflect quota exposure, which may differ from actual origin.")
      )),
      hr(),
      sliderInput("addRowsQuota", "Add rows to Inputs table:", value = 10, min = 5, max = 50, step = 5),
      radioButtons("calcElastQuota", "Calibrate model parameters using:", choices = c("market elasticity and 1 or more margins", "2 or more margins"), selected = "market elasticity and 1 or more margins"),
      conditionalPanel(
        condition = "input.calcElastQuota.includes('elasticity') == true ",
        numericInput("enterElastQuota", "Enter Market Elasticity:", value = -1, min = -Inf, max = 0, step = .1)
      ),
      hr(),
      radioButtons("supplyQuota", "Competitive Interaction:", choices = c("Bertrand")),
      conditionalPanel(
        condition = "input.supplyQuota == 'Bertrand' & input.calcElastQuota.includes('elasticity') == true",
        selectInput("demandQuota1", "Demand Specification:", choices = model_demand_choices("Quotas", "Bertrand", TRUE))
      ),
      conditionalPanel(
        condition = "input.supplyQuota == 'Bertrand' & input.calcElastQuota.includes('elasticity') == false",
        selectInput("demandQuota2", "Demand Specification:", choices = model_demand_choices("Quotas", "Bertrand", FALSE))
      )
    ),
    rHandsontableOutput("hotQuota"),
    "simulateQuota",
    trade_results_tabs("Quotas")
  )
}

introduction_page <- function() {
  tags$div(
    class = "ct-page",
    bslib::card(
      h1(class = "ct-title", HTML("Welcome to the <em>competitiontoolbox</em> Shiny App")),
      h3("Overview"),
      p(
        "Use competitiontoolbox to run ioverse models in your browser. Simulate horizontal mergers with",
        tags$a(href = "https://github.com/oligopod/antitrust", target = "_blank", rel = "noopener noreferrer", "antitrust"),
        ", vertical mergers with",
        tags$a(href = "https://github.com/oligopod/vertical", target = "_blank", rel = "noopener noreferrer", "vertical"),
        "and tariffs or quotas with",
        tags$a(href = "https://github.com/oligopod/trade", target = "_blank", rel = "noopener noreferrer", "trade"), "."
      ),
      tags$ul(
        tags$li("Simulate mergers, tariffs, and quotas under various specifications and market conditions."),
        tags$li("For a horizontal Logit Bertrand merger, optionally combine the merging firms’ offerings into one product."),
        tags$li("Use Save for comparison below the equilibrium checks. Open Compare to review saved runs in this session or choose Download CSV."),
        tags$li("Browse stored merger results or select Tariffs under Numerical Simulations for tariff distributions."),
        tags$li("Visualize estimated effects on prices, surplus, market structure, and related outcomes.")
      ),
      p("Use R directly for analyses with coordination, financial or antitrustBayes. These packages are outside the app."),
      p("Users may input simulation parameters in the sidebars and edit market conditions in the input tables, including prices, margins, and shares."),
      p(
        "To better understand the types of predictions that these models make, users may also view the distribution of outcomes from numerical simulations. See",
        tags$a(href = "https://doi.org/10.13140/RG.2.2.30872.85760/1", "Taragin and Loudermilk (2019)", target = "_blank"),
        "and",
        tags$a(href = "https://doi.org/10.1111/1756-2171.12385", "Sheu and Taragin (2021)", target = "_blank"),
        "for more details."
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        h3("Get Started"),
        p("Use Mergers > Horizontal to simulate a horizontal merger."),
        p("Use Mergers > Vertical to simulate a merger in a supply chain."),
        p("Use Trade > Tariffs to simulate a tariff."),
        p("Use Trade > Quotas to simulate a quota.")
      ),
      bslib::card(
        h3("Output Tabs"),
        tags$ul(
          tags$li(tags$em("Summary"), ": summary statistics including HHI, surplus, and price changes."),
          tags$li(tags$em("Details"), ": product-level prices, shares, and cost reductions."),
          tags$li(tags$em("Elasticities"), ": elasticity and diversion matrices."),
          tags$li(tags$em("Diagnostics"), ": calibration differences, equilibrium checks and model parameters."),
          tags$li(tags$em("R Code"), ": copy the last successful run. Click Simulate again after edits."),
          tags$li(tags$em("Messages"), ": warnings and errors from the simulation.")
        )
      )
    ),
    sponsor_footer()
  )
}

documentation_page <- function(package, output_id) {
  tags$div(
    class = "ct-page",
    bslib::card(
      h1(class = "ct-title", paste(package, "Documentation")),
      p("Read the installed documentation or open the current online guide."),
      shiny::uiOutput(output_id)
    )
  )
}

numerical_sidebar <- function(..., output = NULL) {
  tagList(
    h5(tags$b("Overview:")),
    helpText(tags$ul(...)),
    output,
    sponsor_footer()
  )
}

horizontal_numerical_page <- function() {
  tags$div(
    class = "ct-page",
    h1(class = "ct-title", "Horizontal Simulations"),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Summary",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 330,
            numerical_sidebar(
              tags$li(htmlOutput("sumNumMergerATR")),
              tags$li(helpText("See ", tags$a(href = "https://doi.org/10.13140/RG.2.2.30872.85760/1", target = "_blank", rel = "noopener noreferrer", "Taragin and Loudermilk (2019)"), "for further details.")),
              output = tagList(
                selectInput("outcomeSumATR", "Outcome to Report:", choices = c("Consumer Harm ($)", "Producer Benefit ($)", "Net Harm ($)", "Industry Price Change (%)", "Merging Party Price Change (%)")),
                sliderInput("shareOutSumATR", "Restrict Market by Outside Share (%):", value = 30, min = 20, max = 70, step = 10)
              )
            )
          ),
          plotOutput("plotSumATR", height = "560px"),
          description_box("capSumATR")
        )
      ),
      bslib::nav_panel(
        "Indices",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 330,
            numerical_sidebar(
              tags$li(htmlOutput("indicNumMergerATR")),
              tags$li(helpText("See ", tags$a(href = "https://doi.org/10.13140/RG.2.2.30872.85760/1", target = "_blank", rel = "noopener noreferrer", "Taragin and Loudermilk (2019)"), "for further details.")),
              output = tagList(
                radioButtons("pooledIndATR", "Plot Display:", choices = c("Pooled", "By Demand Model"), selected = "Pooled"),
                selectInput("indexIndATR", "Index:", choices = c("Firm Count", "HHI", "Delta HHI", "UPP", "CMCR", "Harm2nd")),
                sliderInput("shareOutIndATR", "Restrict Market by Outside Share (%):", value = 30, min = 20, max = 70, step = 10)
              )
            )
          ),
          plotOutput("plotIndATR", height = "560px"),
          description_box("capIndATR")
        )
      )
    )
  )
}

vertical_numerical_page <- function() {
  vertical_panel <- function(title, outputId, captionId, input = NULL) {
    bslib::nav_panel(
      title,
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          width = 330,
          numerical_sidebar(
            tags$li(helpText("See ", tags$a(href = "https://doi.org/10.1111/1756-2171.12385", target = "_blank", rel = "noopener noreferrer", "Sheu and Taragin (2021)"), "for further details.")),
            output = input
          )
        ),
        imageOutput(outputId, width = "100%", height = "560px"),
        description_box(captionId)
      )
    )
  }

  tags$div(
    class = "ct-page",
    h1(class = "ct-title", "Vertical Simulations"),
    bslib::navset_card_tab(
      vertical_panel("Summary", "figSummary", "capSummary"),
      vertical_panel("Upstream", "figUpstream", "capUpstream", radioButtons("upstreamPlot", "Plot Display:", choices = c("By Bargaining Parameter", "By Number of Firms"), selected = "By Bargaining Parameter")),
      vertical_panel("Downstream", "figDownstream", "capDownstream", radioButtons("downstreamPlot", "Plot Display:", choices = c("By Bargaining Parameter", "By Number of Firms"), selected = "By Bargaining Parameter")),
      vertical_panel("Vertical", "figVertical", "capVertical", radioButtons("verticalPlot", "Plot Display:", choices = c("By Bargaining Parameter", "By Number of Firms"), selected = "By Bargaining Parameter"))
    )
  )
}

tariff_numerical_page <- function() {
  tags$div(
    class = "ct-page",
    h1(class = "ct-title", "Tariff Simulations"),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Summary",
        bslib::layout_sidebar(
          sidebar = bslib::sidebar(
            width = 330,
            numerical_sidebar(
              tags$li(htmlOutput("sumNumMergerTariffs")),
              output = tagList(
                selectInput("outcomeSumTariffs", "Outcome to Report:", choices = c("Domestic Firm Benefit", "Domestic Firm Price Change", "Foreign Firm Harm", "Foreign Firm Price Change", "Industry Price Change", "Consumer Harm", "Net Domestic Harm", "Net Total Harm")),
                sliderInput("tariffThreshSum", "Post-tariff rate (%)", value = 20, min = 10, max = 30, step = 10)
              )
            )
          ),
          plotOutput("plotSumTariffs", height = "560px"),
          description_box("capSumTariffs")
        )
      )
    )
  )
}

other_resources_page <- function() {
  tags$div(
    class = "ct-page",
    bslib::card(
      h1(class = "ct-title", "Additional Research"),
      p(
        "Luke Froeb and Steven Tschantz (Vanderbilt University) have developed a ",
        tags$a(href = "https://daag.shinyapps.io/b1x2", "vertical merger simulator app", target = "_blank"),
        " that allows users to compare simulated vertical merger effects across different bargaining models, including Nash-in-Nash two-part pricing and various models of derived demand."
      ),
      p(
        "This vertical simulator accompanies ",
        tags$a(href = "https://doi.org/10.1007/s11151-025-10009-1", "Boshoff et al. (2025)", target = "_blank", .noWS = "outside"),
        ", which provides theoretical frameworks for the included models."
      )
    ),
    sponsor_footer()
  )
}

bslib::page_navbar(
  title = "competitiontoolbox",
  id = "menu",
  selected = "Introduction",
  theme = app_theme,
  window_title = "competitiontoolbox",
  header = app_css,
  bslib::nav_panel("Introduction", introduction_page()),
  bslib::nav_menu(
    "Mergers",
    bslib::nav_panel("Horizontal", horizontal_merger_page()),
    bslib::nav_panel("Vertical", vertical_merger_page()),
    bslib::nav_panel("Documentation",
      documentation_page("antitrust", "referenceATR"),
      documentation_page("vertical", "referenceVertical"))
  ),
  bslib::nav_menu(
    "Trade",
    bslib::nav_panel("Tariffs", tariffs_page()),
    bslib::nav_panel("Quotas", quotas_page()),
    bslib::nav_panel("Documentation", documentation_page("trade", "referenceTrade"))
  ),
  bslib::nav_menu(
    "Numerical Simulations",
    bslib::nav_panel("Horizontal Mergers", horizontal_numerical_page()),
    bslib::nav_panel("Vertical Mergers", vertical_numerical_page()),
    bslib::nav_panel("Tariffs", tariff_numerical_page())
  ),
  bslib::nav_panel("Compare",
    h2("Compare saved simulations"),
    helpText("Save runs below their equilibrium checks. Saved results last until you clear them or end this session."),
    helpText("Final prices use each run's own sales mix. Welfare changes use each run's initial market. Check units before comparing markets."),
    radioButtons("comparisonReference", "Report",
      c("Final predictions" = "final", "Changes from initial market" = "initial"),
      inline = TRUE),
    checkboxInput("comparisonProducts", "Show products"),
    actionButton("clearComparison", "Clear saved runs"),
    downloadButton("exportComparison", "Download CSV"),
    tableOutput("comparisonTable")
  ),
  bslib::nav_panel("Other Resources", other_resources_page())
)
