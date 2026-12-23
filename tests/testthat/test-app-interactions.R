test_that("A: copied R code reproduces edited UI economics in a clean R process", {
  # The former evaluation environment inherited application objects. A snippet
  # could therefore pass while depending on Shiny state or stale default data.
  ct_load_core(include_templates = TRUE)
  directory <- tempfile("ct-standalone-"); dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  ct_app_env$input <- list(calcElast = "market elasticity", enterElast = -1,
    calcElastTariffs = "market elasticity", enterElastTariffs = -1,
    calcElastQuota = "market elasticity", enterElastQuota = -1)
  ct_app_env$supply <- function() "Bertrand"
  ct_app_env$demand <- function() "logit"
  for (page in c("Horizontal", "Vertical", "Tariffs", "Quotas")) {
    data <- ct_default_inputs(page)
    data$Name[1L] <- "Product 'one'"
    if (page == "Horizontal") data[[grep("Cost Changes", names(data))]][1L] <- -.04
    if (page == "Vertical") {
      data <- ct_app_env$mergersInputs(10L, "Vertical", "Downstream")
      data$Name[1L] <- "Product 'one'"
    }
    if (page == "Tariffs") data[[grep("^New", names(data))]][1:2] <- .15
    if (page == "Quotas") data[[grep("^New", names(data))]][1:2] <- .8
    field <- switch(page, Horizontal = "values", Vertical = "valuesVertical",
                    Tariffs = "valuesTariffs", Quotas = "valuesQuota")
    ct_app_env[[field]] <- list(inputData = data)
    row <- ct_app_env$model_registry()
    row <- row[row$page == page & row$supply == "Bertrand" & row$demand_label == "logit", , drop = FALSE]
    expected <- suppressWarnings(ct_run_row(row, data))
    code <- if (page %in% c("Horizontal", "Vertical")) ct_app_env$mergersTemplateCode(page) else ct_app_env$tradeTemplateCode(page)
    object <- if (page == "Vertical") "simres_vert" else "simres"
    package <- row$upstream_package
    script <- file.path(directory, paste0(page, ".R"))
    result <- file.path(directory, paste0(page, ".rds"))
    writeLines(c(code, paste0("saveRDS(list(prices=", package, "::calcPrices(", object,
      ",preMerger=FALSE),shares=", package, "::calcShares(", object,
      ",preMerger=FALSE)),", encodeString(result, quote = '"'), ")")), script)
    log <- file.path(directory, paste0(page, ".log"))
    status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script)), stdout = log, stderr = log)
    expect_equal(status, 0L, info = paste(page, paste(readLines(log), collapse = "\n")))
    if (status != 0L) next
    actual <- readRDS(result)
    price <- getExportedValue(package, "calcPrices")
    shares <- getExportedValue(package, "calcShares")
    expect_equal(ct_unname_recursive(actual$prices), ct_unname_recursive(price(expected, preMerger = FALSE)), tolerance = 1e-7, info = page)
    expect_equal(ct_unname_recursive(actual$shares), ct_unname_recursive(shares(expected, preMerger = FALSE)), tolerance = 1e-7, info = page)
  }
})

test_that("A: actual Shiny session routes pages and recovers from invalid edited inputs", {
  # Static route tests miss reactive wiring, event buttons, page state and error
  # rendering. This exercises the actual server without claiming browser coverage.
  ct_require_stack()
  app_dir <- dirname(ct_app_file("server.R"))
  shiny::testServer(shiny::shinyAppDir(normalizePath(app_dir)), {
    session$setInputs(menu = "Horizontal", supply = "Bertrand", supplyTariffs = "Bertrand",
      supplyQuota = "Bertrand", supplyVertical = "Bertrand", demand1 = "logit",
      demandTariffs1 = "logit", demandQuota1 = "logit", demandVertical1 = "logit",
      calcElast = "market elasticity AND 1 or more margins", enterElast = -1,
      calcElastTariffs = "market elasticity AND 1 or more margins", enterElastTariffs = -1,
      calcElastQuota = "market elasticity AND 1 or more margins", enterElastQuota = -1,
      addRowsTariffs = 10L, addRowsQuota = 10L, addRowsVertical = 10L,
      mergerTypeVertical = "Upstream", simulate = 0L, simulateVertical = 0L,
      simulateTariffs = 0L, simulateQuota = 0L, inTabset = "respanel",
      inTabsetVertical = "respanelVertical", inTabsetTariffs = "respanelTariffs", inTabsetQuota = "respanelQuota")
    session$setInputs(simulate = 1L)
    expect_null(values$msg$error)
    expect_true(all(is.finite(antitrust::calcPrices(values$sim, preMerger = FALSE))))
    baseline <- antitrust::calcPrices(values$sim, preMerger = FALSE)
    session$setInputs(inTabset = "codepanel")
    saved <- output$results_code
    expect_match(saved, "antitrust::calibrate_model", fixed = TRUE)
    expect_silent(parse(text = saved))
    valid <- values$inputData
    invalid <- valid; invalid[[grep("^Prices", names(invalid))]][1L] <- -1
    values$inputData <- invalid
    session$flushReact()
    expect_identical(output$results_code, saved)
    session$setInputs(simulate = 2L)
    expect_null(values$code)
    expect_null(values$checks)
    expect_null(values$sim)
    expect_true(length(values$msg$error) > 0L)
    session$setInputs(inTabset = "msgpanel")
    expect_match(output$errors, "price", ignore.case = TRUE)
    values$inputData <- valid
    session$setInputs(simulate = 3L)
    expect_null(values$msg$error)
    expect_equal(antitrust::calcPrices(values$sim, preMerger = FALSE), baseline)
    session$setInputs(menu = "Tariffs", simulateTariffs = 1L)
    expect_null(valuesTariffs$msg$error)
    expect_true(all(is.finite(trade::calcPrices(valuesTariffs$sim, preMerger = FALSE))))
    session$setInputs(menu = "Quotas", simulateQuota = 1L)
    expect_null(valuesQuota$msg$error)
    expect_true(all(is.finite(trade::calcPrices(valuesQuota$sim, preMerger = FALSE))))
    session$setInputs(menu = "Vertical", simulateVertical = 1L)
    expect_null(valuesVertical$msg$error)
    expect_true(all(is.finite(unlist(vertical::calcPrices(valuesVertical$sim, preMerger = FALSE)))))
    expect_equal(antitrust::calcPrices(values$sim, preMerger = FALSE), baseline)
    # No-vignette development installs should present an explicit message;
    # complete builds should link the current Workflow rather than old Reference.
    expect_match(output$referenceATR$html, "Workflow|iframe")
    expect_match(output$referenceVertical$html, "linked-supply-chain-merger|iframe")
    expect_match(output$referenceTrade$html, "Reference|iframe")
    expect_match(output$equilibriumVertical, "stationarity")
    session$setInputs(saveComparison = 1L, saveComparisonVertical = 1L,
                      saveComparisonTariffs = 1L, saveComparisonQuota = 1L)
    expect_length(saved_runs(), 4L)
    tbl <- comparison_data_table()
    expect_equal(length(unique(tbl$object)), 4L)
    expect_true(all(is.na(tbl$delta[tbl$outcome == "price"])))
    session$setInputs(comparisonProducts = TRUE, comparisonReference = "initial")
    expect_true(all(comparison_data_table()$entity_type == "product"))
    session$setInputs(clearComparison = 1L)
    expect_length(saved_runs(), 0L)
    session$setInputs(mergerTypeVertical = "Downstream")
    session$setInputs(simulateVertical = 2L)
    expect_null(valuesVertical$msg$error)
    simulated <- model_result_inputs(valuesVertical$sim)
    expect_equal(simulated$ownerPostUp, c("U1", "U2", "U1", "U2"))
    expect_equal(simulated$ownerPostDown, rep("D1", 4))
    expect_equal(simulated$ownerPostUp, valuesVertical$inputData$ownerPostUp[1:4])
    valuesVertical$inputData$Name[1] <- "Edited"
    session$setInputs(menu = "Horizontal")
    session$setInputs(menu = "Vertical", addRowsVertical = 15L)
    expect_equal(nrow(valuesVertical$inputData), 15L)
    expect_identical(valuesVertical$inputData$Name[1], "Edited")
    session$setInputs(outcomeSumTariffs = "Industry Price Change", tariffThreshSum = 20L)
    expect_true(nzchar(output$plotSumTariffs$src))
    expect_match(output$capSumTariffs, "percentages of the pre-tariff baseline")
    expect_match(output$sumNumMergerTariffs$html, "simulations with a recorded outcome")
    session$setInputs(outcomeSumTariffs = "Consumer Harm")
    expect_true(nzchar(output$plotSumTariffs$src))
    expect_match(output$capSumTariffs, "simulation monetary units")
    # Both limits on the horizontal sliders must have stored observations.
    for (threshold in c(20L, 70L)) {
      session$setInputs(outcomeSumATR = "Industry Price Change (%)",
                        shareOutSumATR = threshold, shareOutIndATR = threshold,
                        indexIndATR = "HHI", pooledIndATR = "By Demand Model")
      expect_true(nzchar(output$plotIndATR$src))
      expect_true(nzchar(output$plotSumATR$src))
      expect_match(output$indicNumMergerATR$html, "[1-9]")
    }
  })
})

test_that("all 34 displayed R scripts replay the simulated market in clean R", {
  skip_if_not(ct_extended_tier(), "set COMPETITIONTOOLBOX_TEST_TIER=EXTENDED or NIGHTLY")
  ct_require_stack()
  app_dir <- dirname(ct_app_file("server.R"))
  directory <- tempfile("ct-replay-")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)

  shiny::testServer(shiny::shinyAppDir(normalizePath(app_dir)), {
    session$setInputs(menu = "Horizontal", supply = "Bertrand", supplyTariffs = "Bertrand",
      supplyQuota = "Bertrand", supplyVertical = "Bertrand", demand1 = "logit",
      demandTariffs1 = "logit", demandQuota1 = "logit", demandVertical1 = "logit",
      calcElast = "market elasticity and 1 or more margins", enterElast = -1,
      calcElastTariffs = "market elasticity AND 1 or more margins", enterElastTariffs = -1,
      calcElastQuota = "market elasticity and 1 or more margins", enterElastQuota = -1,
      addRowsTariffs = 10L, addRowsQuota = 10L, addRowsVertical = 10L,
      mergerTypeVertical = "Upstream", simulate = 0L, simulateVertical = 0L,
      simulateTariffs = 0L, simulateQuota = 0L, inTabset = "respanel",
      inTabsetVertical = "respanelVertical", inTabsetTariffs = "respanelTariffs",
      inTabsetQuota = "respanelQuota")
    registry <- model_registry()
    for (i in seq_len(nrow(registry))) {
      row <- registry[i, ]
      page <- row$page
      suffix <- switch(page, Horizontal = "", Quotas = "Quota", page)
      state <- switch(page, Horizontal = values, Vertical = valuesVertical,
                      Tariffs = valuesTariffs, Quotas = valuesQuota)
      index <- switch(page,
        Horizontal = match(row$supply, c("Bertrand", "2nd Score Auction", "Cournot")),
        Vertical = match(row$supply, c("Bertrand", "2nd Score Auction")),
        Tariffs = match(row$supply, c("Bertrand", "Cournot", "Monopolistic Competition")),
        Quotas = 1L)
      if (page != "Vertical") index <- 2 * index - 1 + (row$calibration == "unknown")
      controls <- list(menu = page)
      controls[[paste0("supply", suffix)]] <- row$supply
      controls[[paste0("demand", suffix, index)]] <- row$demand_label
      if (page != "Vertical") {
        controls[[paste0("calcElast", suffix)]] <- if (row$calibration == "known") {
          "market elasticity and 1 or more margins"
        } else "2 or more margins"
      }
      controls[[paste0("simulate", suffix)]] <- i
      ct_with_seed(260911L, function() do.call(session$setInputs, controls))
      expect_null(state$msg$error, info = paste("row", i))
      if (is.null(state$sim)) next
      set_tab <- function(panel) {
        args <- setNames(list(paste0(panel, suffix)), paste0("inTabset", suffix))
        do.call(session$setInputs, args)
      }
      set_tab("respanel")
      expect_match(output[[paste0("results", suffix)]], "Price Change", info = paste("row", i))
      set_tab("detpanel")
      expect_match(output[[paste0("results_detailed", suffix)]], "Prod1", info = paste("row", i))
      set_tab("diagpanel")
      expect_match(output[[paste0("equilibrium", suffix)]], "status")
      expect_match(output[[paste0("results_diagnostics", suffix)]], "Change")
      set_tab("codepanel")
      program <- output[[paste0("results_code", suffix)]]
      expect_silent(parse(text = program))
      expect_match(program, "::calibrate_model", fixed = TRUE)
      expect_match(program, "::counterfactual(", fixed = TRUE)
      expect_match(program, "::checkEquilibrium(", fixed = TRUE)
      package <- row$upstream_package
      expected <- list(checks = equilibrium_checks(state$sim))
      for (method in c("calcPrices", "calcShares", "calcMargins", "calcQuantities")) {
        expected[[method]] <- getExportedValue(package, method)(state$sim, preMerger = FALSE)
      }
      saveRDS(expected, file.path(directory, paste0(i, ".rds")))
      writeLines(c("set.seed(260911L)", program,
        if (page == "Vertical") "simres <- simres_vert",
        sprintf("expected <- readRDS('%d.rds')", i),
        "stopifnot(isTRUE(all.equal(checks, expected$checks, tolerance = 1e-7)))",
        "for (method in setdiff(names(expected), 'checks')) {",
        sprintf("  actual <- getExportedValue('%s', method)(simres, preMerger = FALSE)", package),
        "  stopifnot(isTRUE(all.equal(actual, expected[[method]], tolerance = 1e-7)))",
        "}"), file.path(directory, paste0(i, ".R")))
    }
  })

  driver <- file.path(directory, "replay.R")
  writeLines(c(paste0("setwd(", encodeString(directory, quote = '"'), ")"),
    "for (i in 1:34) {",
    "  message('Replaying row ', i)",
    "  sys.source(paste0(i, '.R'), envir = new.env(parent = globalenv()))",
    "}"), driver)
  log <- file.path(directory, "replay.log")
  status <- system2(file.path(R.home("bin"), "Rscript"),
                    c("--vanilla", shQuote(driver)), stdout = log, stderr = log)
  expect_equal(status, 0L, info = paste(tail(readLines(log), 25L), collapse = "\n"))
})
