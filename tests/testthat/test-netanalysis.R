# -----------------------------------------------------------------------------
# EGAnetLab
# A jamovi module for Exploratory Graph Analysis and evidence-based
# methodological decision support on dimensional structure.
#
# Copyright (C) 2026 Arquímedes De León Chacón Chacón
#
# This file is part of EGAnetLab.
#
# EGAnetLab is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License,
# or (at your option) any later version.
#
# EGAnetLab is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
# See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with EGAnetLab.
# If not, see https://www.gnu.org/licenses/.

# -----------------------------------------------------------------------------
# Psychological network analysis (netanalysis): GGM network, centrality,
# bridge centrality, accuracy and stability in blocks, and the Network
# Comparison Test.
# ES: Análisis de redes psicológicas (netanalysis): red GGM, centralidad,
# centralidad puente, precisión y estabilidad en bloques, y el Network
# Comparison Test.
# -----------------------------------------------------------------------------

netItems <- paste0("item", 1:12)

runNet <- function(data, ...) {
    do.call(EGAnetLab::netanalysis,
            c(list(data = data, vars = netItems, showNetworkPlot = FALSE), list(...)))
}

netEstimator <- function() EGAnetLab:::.el_net_estimator("pearson", "pairwise", 0.5)

test_that("netanalysis shows only the introduction without variables", {

    results <- EGAnetLab:::netanalysisResults$new(
        options = EGAnetLab:::netanalysisOptions$new())
    expect_true(results$intro$visible)
    for (name in c("summary", "netStats", "networkPlot", "cenTable", "bnCS", "nctGlobal",
                   "report", "keySummary")) {
        results[[name]]$.update()
        expect_false(results[[name]]$visible, info = name)
    }
})

test_that("netanalysis rejects too few variables with its own message", {

    data <- edgeStructureData()
    expect_error(EGAnetLab::netanalysis(data = data, vars = c("item1", "item2")),
                 EGAnetLab:::.el_net_text(textSelf(), "common", "too_few_items"), fixed = TRUE)
})

test_that("the network matches EGAnet's GLASSO-EBIC network", {

    data <- edgeStructureData()
    net <- netEstimator()(data)
    ref <- as.matrix(EGAnet::network.estimation(data, model = "glasso", corr = "pearson",
                                                verbose = FALSE))
    expect_equal(unname(net), unname(ref), tolerance = 1e-8)
    expect_equal(diag(net), setNames(rep(0, 12), netItems))
})

test_that("centrality matches networktools on the network", {

    data <- edgeStructureData()
    res <- runNet(data, corr = "pearson", cenStandardize = FALSE)

    table <- res$cenTable$asDF
    expect_equal(nrow(table), 12)
    net <- netEstimator()(data)
    expect_equal(table$strength, unname(colSums(abs(net))), tolerance = 1e-8)
    expect_equal(table$ei, unname(colSums(net)), tolerance = 1e-8)
    ei2 <- networktools::expectedInf(net, step = "both")$step2
    expect_equal(table$ei2, unname(ei2[netItems]), tolerance = 1e-8)
})

test_that("declared node groups give networktools' bridge centrality", {

    data <- edgeStructureData()
    groups <- list(list(label = "A", vars = netItems[1:4]),
                   list(label = "B", vars = netItems[5:12]))
    res <- runNet(data, corr = "pearson", cenStandardize = FALSE,
                  communities = "declared", nodeGroups = groups)

    table <- res$cenTable$asDF
    net <- netEstimator()(data)
    br <- networktools::bridge(net, communities = rep(c("A", "B"), c(4, 8)))
    expect_equal(table$bstrength, unname(br[["Bridge Strength"]]), tolerance = 1e-8)
    expect_equal(table$bei, unname(br[["Bridge Expected Influence (1-step)"]]),
                 tolerance = 1e-8)
})

test_that("without stability the most central variables are named with a caution", {

    res <- runNet(edgeStructureData())
    expect_false(grepl("The order is stable", res$cenInterpretation$content, fixed = TRUE))
})

test_that("one block of resampling reproduces bootnet exactly", {

    data <- edgeStructureData()
    est <- netEstimator()
    r <- EGAnetLab:::.el_net_bootnet(data, est, iter = 60, case_iter = 60, seed = 11)

    net <- EGAnetLab:::.el_with_seed(11, bootnet::estimateNetwork(
        data, default = "none", fun = est, labels = netItems, verbose = FALSE))
    bc <- EGAnetLab:::.el_with_seed(11, suppressMessages(bootnet::bootnet(
        net, nBoots = 60, type = "case", statistics = c("strength", "expectedInfluence"),
        nCores = 1, verbose = FALSE)))
    cs <- bootnet::corStability(bc, cor = 0.7, statistics = c("strength", "expectedInfluence"),
                                verbose = FALSE)
    expect_equal(unname(r$cs[["strength"]]), unname(cs[["strength"]]))
    expect_equal(unname(r$cs[["expectedInfluence"]]), unname(cs[["expectedInfluence"]]))
})

test_that("resampling calls the checkpoint once per block", {

    data <- edgeStructureData()
    calls <- 0
    EGAnetLab:::.el_net_bootnet(data, netEstimator(), iter = 150, case_iter = 150, seed = 1,
                                checkpoint = function() calls <<- calls + 1)
    expect_equal(calls, 4)
})

test_that("a restart request from the checkpoint stops resampling and NCT", {

    data <- edgeStructureData()
    restart <- function() stop(jmvcore::createError("restarting", "restart"))
    expect_error(EGAnetLab:::.el_net_bootnet(data, netEstimator(), iter = 50, case_iter = 50,
                                             seed = 1, checkpoint = restart), "restarting")
    expect_error(EGAnetLab:::.el_net_nct(data[1:150, ], data[151:300, ], iter = 50,
                                         estimator = netEstimator(), seed = 1,
                                         checkpoint = restart), "restarting")
})

test_that("one block of permutations reproduces NCT exactly", {

    data <- edgeStructureData()
    est <- netEstimator()
    mine <- EGAnetLab:::.el_net_nct(data[1:150, ], data[151:300, ], iter = 60,
                                    estimator = est, seed = 5)$value
    ref <- EGAnetLab:::.el_with_seed(5, suppressMessages(NetworkComparisonTest::NCT(
        data[1:150, ], data[151:300, ], it = 60, progressbar = FALSE, verbose = FALSE,
        estimator = est)))
    expect_equal(mine$M_p, ref$nwinv.pval)
    expect_equal(mine$S_p, ref$glstrinv.pval)
})

test_that("stability fills CS, edge intervals and bridge rows, reproducibly", {

    data <- edgeStructureData()
    groups <- list(list(label = "A", vars = netItems[1:4]),
                   list(label = "B", vars = netItems[5:12]))
    run <- function() runNet(data, runStability = TRUE, bnIter = 100, bnCaseIter = 100,
                             communities = "declared", nodeGroups = groups, diffTest = TRUE)
    seed_before <- if (exists(".Random.seed", envir = globalenv()))
        get(".Random.seed", envir = globalenv()) else NULL
    res1 <- run()
    seed_after <- if (exists(".Random.seed", envir = globalenv()))
        get(".Random.seed", envir = globalenv()) else NULL
    expect_identical(seed_after, seed_before)

    cs <- res1$bnCS$asDF
    expect_equal(nrow(cs), 5)
    expect_true(is.numeric(cs$cs))
    expect_true(all(cs$cs >= 0 & cs$cs <= 0.75, na.rm = TRUE))
    expect_gt(nrow(res1$bnEdges$asDF), 0)
    expect_gt(nrow(res1$bnDiff$asDF), 0)

    res2 <- run()
    expect_equal(res2$bnCS$asDF, cs)
})

test_that("NCT compares the networks of two groups", {

    data <- edgeStructureData()
    data$sex <- factor(rep(c("F", "M"), length.out = nrow(data)))
    res <- runNet(data, runCentrality = FALSE, runNCT = TRUE, group = "sex", nctIter = 100,
                  nctEdges = TRUE, nctCentrality = TRUE)

    global <- res$nctGlobal$asDF
    expect_equal(nrow(global), 2)
    expect_true(is.numeric(global$p))
    expect_true(all(global$p > 0 & global$p <= 1))
    # Edge rows only for edges that differ; with none, a note says so
    # instead of a row of empty cells (NaN).
    edges <- res$nctEdgeTable
    if (edges$rowCount == 0) {
        expect_match(edges$notes$none$note, "No edge differs", fixed = TRUE)
    } else {
        expect_false(anyNA(edges$asDF$p))
    }
    expect_match(res$nctInterpretation$content, "Size of the difference: S =", fixed = TRUE)
    expect_match(res$nctInterpretation$content, "No difference in global strength was detected|Global strength differs")
    expect_gt(nrow(res$nctCentralityTable$asDF), 0)
    expect_match(res$nctInterpretation$content, "F", fixed = TRUE)
})

test_that("every plot of the analysis renders", {

    data <- edgeStructureData()
    data$sex <- factor(rep(c("F", "M"), length.out = nrow(data)))
    opts <- EGAnetLab:::netanalysisOptions$new(
        vars = netItems, runStability = TRUE, bnIter = 100, bnCaseIter = 100,
        showCenPlot = TRUE, showEdgeCIPlot = TRUE, showCasePlot = TRUE,
        runNCT = TRUE, group = "sex", nctIter = 100, showNctPlot = TRUE)
    a <- EGAnetLab:::netanalysisClass$new(options = opts, data = data)
    a$init()
    a$run()
    r <- a$results
    pr <- a$.__enclos_env__$private
    theme <- ggplot2::theme_bw()
    grDevices::png(tempfile(fileext = ".png"))
    on.exit(grDevices::dev.off())
    expect_true(isTRUE(pr$.plotNetwork(r$networkPlot, theme, list())))
    expect_true(isTRUE(pr$.plotCentrality(r$cenPlot, theme, list())))
    expect_true(isTRUE(pr$.plotEdgeCI(r$bnEdgePlot, theme, list())))
    expect_true(isTRUE(pr$.plotCaseDrop(r$bnCasePlot, theme, list())))
    for (k in r$nctPlots$itemKeys)
        expect_true(isTRUE(pr$.plotGroupNetwork(r$nctPlots$get(key = k), theme, list())))
})

test_that("the report and interpretations are in Spanish when jamovi is", {

    res <- inSpanish(runNet(edgeStructureData()))
    expect_match(res$report$content, "Se estimó una red", fixed = TRUE)
    expect_match(res$interpretation$content, "aristas posibles", fixed = TRUE)
})

test_that("every network text has a Spanish translation", {

    keys <- EGAnetLab:::.el_net_text_keys()
    for (section in names(keys)) {
        for (key in keys[[section]]) {
            en <- EGAnetLab:::.el_net_text(textSelf(), section, key)
            es <- inSpanish(EGAnetLab:::.el_net_text(textSelf(), section, key))
            expect_false(identical(en, es) && grepl("[a-z]{4} [a-z]{4}", en),
                         info = paste(section, key))
        }
    }
})

test_that("the report names EGAnetLab, never EGAnet alone, and no R functions", {

    res <- runNet(edgeStructureData())
    text <- paste(res$report$content, res$interpretation$content,
                  res$cenInterpretation$content)
    expect_false(grepl("EGAnet[^L]", text))
    expect_false(grepl("[a-zA-Z]\\(\\)", text))
})

test_that("the bundled CES-D symptoms run with declared symptom groups", {

    data <- bundledData("eganetlab_cesd.csv")
    skip_if(is.null(data))
    expect_equal(dim(data), c(515L, 11L))
    groups <- list(list(label = "Depressed affect", vars = c("depr", "lonely", "sad")),
                   list(label = "Positive affect", vars = c("happy", "enjoy")),
                   list(label = "Somatic", vars = c("effort", "sleep", "appet", "getgo")),
                   list(label = "Interpersonal", vars = c("unfr", "dislike")))
    res <- do.call(EGAnetLab::netanalysis,
                   list(data = data, vars = names(data), communities = "declared",
                        nodeGroups = groups, showNetworkPlot = FALSE))
    table <- res$cenTable$asDF
    expect_equal(nrow(table), 11)
    expect_true(all(is.finite(table$bstrength)))
    # The positively worded items give negative edges.
    # ES: Los ítems redactados en positivo dan aristas negativas.
    expect_true(any(table$ei < table$strength))
})

test_that("fixed texts follow Reading guides and About your choices", {

    data <- edgeStructureData()
    data$sex <- factor(rep(c("F", "M"), length.out = nrow(data)))
    run <- function(guides, choices)
        runNet(data, runStability = TRUE, bnIter = 100, bnCaseIter = 100,
               runNCT = TRUE, group = "sex", nctIter = 100,
               showGuides = guides, showChoicesGuide = choices)
    html <- function(res) {
        parts <- c(res$summaryGuide$content, res$interpretation$content,
                   res$cenGuide$content, res$cenInterpretation$content,
                   res$bnStatus$content, res$bnInterpretation$content,
                   res$nctStatus$content, res$nctInterpretation$content)
        paste(unlist(parts), collapse = " ")
    }
    first <- function(x) substr(x, 1, 40)
    fixed <- c(first(EGAnetLab:::.el_net_text(textSelf(), "cen", "intro")[1]),
               first(EGAnetLab:::.el_net_text(textSelf(), "bn", "intro")[1]),
               first(EGAnetLab:::.el_text(textSelf(), "nct", "intro")[1]),
               first(EGAnetLab:::.el_net_text(textSelf(), "net", "interp_causal")),
               first(EGAnetLab:::.el_net_text(textSelf(), "bn", "interp_next")))
    estimator <- "Each network is estimated"

    on <- html(run(TRUE, TRUE))
    for (f in fixed) expect_true(grepl(f, on, fixed = TRUE), info = f)
    expect_true(grepl(estimator, on, fixed = TRUE))

    off <- html(run(FALSE, FALSE))
    for (f in fixed) expect_false(grepl(f, off, fixed = TRUE), info = f)
    expect_false(grepl(estimator, off, fixed = TRUE))
})

test_that("the help source lists every section with its reading guide", {

    help <- EGAnetLab:::.el_net_help(textSelf())
    expect_named(help, c("network", "centrality", "stability", "nct"))
    for (s in help) {
        expect_true(nzchar(s$title))
        expect_gt(length(s$items), 0)
    }
})

test_that("the NCT record is runnable code built from the settings the test used", {

    data <- edgeStructureData()
    data$sex <- rep(c("F", "M"), length.out = nrow(data))
    data$sex[1:3] <- "f"
    data$sex <- factor(data$sex)
    res <- runNet(data, runCentrality = FALSE, runNCT = TRUE, group = "sex", nctIter = 100,
                  nctEdges = TRUE, showReport = TRUE)

    record <- res$record$content
    # Pearson, as the NCT text says, not the correlation of the main network.
    expect_match(record, "est_nct <- function(x, ...) EGAnet::network.estimation(x, corr = \"pearson\", na.data = \"pairwise\"", fixed = TRUE)
    expect_match(record, "estimator = est_nct)", fixed = TRUE)
    # NCT() runs without correction; the record says the correction is
    # applied once to the pooled p values.
    # ES: NCT() se ejecuta sin corrección; el registro dice que la corrección
    # se aplica una vez a los valores p reunidos.
    expect_match(record, "p.adjust.methods = \"none\"", fixed = TRUE)
    expect_match(record, "stats::p.adjust(p, method = \"holm\")", fixed = TRUE)
    expect_match(record, "complete cases only", fixed = TRUE)
    expect_match(record, "set.seed(", fixed = TRUE)
    expect_match(record, "# Groups left out (fewer than 10 cases): f (n = 3)", fixed = TRUE)
    expect_false(grepl("EGAnetLab ?", record, fixed = TRUE))
    # The code parses as R.
    expect_silent(parse(text = record))

    # Rows add up: kept groups, the group left out, the total.
    sizes <- res$groupSizes$asDF
    expect_equal(sizes$n[nrow(sizes)], nrow(data))
    expect_equal(sum(sizes$n[-nrow(sizes)]), nrow(data))
    # The exclusion reaches the warnings of the key summary.
    expect_match(res$keySummary$content, "Cases left out of the group comparison: 3", fixed = TRUE)
})

test_that("edge weight labels skip edges below the threshold", {

    net <- matrix(c(0, 0.30, 0.05, 0.30, 0, 0.20, 0.05, 0.20, 0), 3,
                  dimnames = list(c("a", "b", "c"), c("a", "b", "c")))
    plot <- ggplot2::ggplot(data.frame(label = c("a", "b", "c"), x = 1:3, y = 1:3))
    labelled <- EGAnetLab:::.el_add_edge_labels(plot, net, min = 0.10)
    layer <- labelled$layers[[length(labelled$layers)]]
    expect_equal(sort(layer$data$text), c("0.20", "0.30"))
})

test_that("the report mentions the NCT only when a comparison ran", {

    data <- edgeStructureData()
    # Ticked, but no grouping variable: nothing is compared.
    # ES: Marcada, pero sin variable de agrupación: no se compara nada.
    res <- runNet(data, runCentrality = FALSE, runNCT = TRUE, showReport = TRUE)
    expect_false(grepl("Network Comparison Test", res$report$content, fixed = TRUE))
    expect_false(grepl("NCT", res$record$content, fixed = TRUE))
})

test_that("the report gives the NCT's own estimator, complete cases, group sizes and correction", {

    data <- edgeStructureData()
    data$sex <- factor(rep(c("F", "M"), length.out = nrow(data)))
    res <- runNet(data, runCentrality = FALSE, runNCT = TRUE, group = "sex", nctIter = 100,
                  nctEdges = TRUE, showReport = TRUE)
    report <- res$report$content
    n <- table(data$sex)
    expect_match(report, "on Pearson correlations, using only the cases with complete data", fixed = TRUE)
    expect_match(report, sprintf("F (n = %d) and M (n = %d)", n[["F"]], n[["M"]]), fixed = TRUE)
    expect_match(report, "single edges were tested with the Holm correction", fixed = TRUE)

    res <- runNet(data, runCentrality = FALSE, runNCT = TRUE, group = "sex", nctIter = 100,
                  showReport = TRUE)
    expect_false(grepl("correction for multiple tests", res$report$content, fixed = TRUE))
})

test_that("a failed NCT shows its own error unless it is a variable with no variation", {

    data <- edgeStructureData()
    data$sex <- factor(rep(c("F", "M"), length.out = nrow(data)))
    local_mocked_bindings(.el_net_nct = function(...)
        list(value = NULL, error = "a made-up failure", warnings = character(0)),
        .package = "EGAnetLab")
    res <- runNet(data, runCentrality = FALSE, runNCT = TRUE, group = "sex", nctIter = 100,
                  showReport = TRUE)
    text <- res$nctInterpretation$content
    expect_match(text, "a made-up failure", fixed = TRUE)
    expect_false(grepl("no variation", text, fixed = TRUE))
    # No comparison ran: neither the report nor the record mention the NCT.
    # ES: No se ejecutó ninguna comparación: ni el informe ni el registro
    # mencionan el NCT.
    expect_false(grepl("Network Comparison Test", res$report$content, fixed = TRUE))
    expect_false(grepl("NCT", res$record$content, fixed = TRUE))
})

test_that("a failed NCT leaves no 'No edge differs' note under the edge table", {

    data <- edgeStructureData()
    data$sex <- factor(rep(c("F", "M"), length.out = nrow(data)))
    local_mocked_bindings(.el_net_nct = function(...)
        list(value = NULL, error = "a made-up failure", warnings = character(0)),
        .package = "EGAnetLab")
    res <- runNet(data, runCentrality = FALSE, runNCT = TRUE, group = "sex", nctIter = 100,
                  nctEdges = TRUE, nctCentrality = TRUE)
    # Nothing was tested, so an empty table is not a null result.
    # ES: No se probó nada, así que la tabla vacía no es un resultado nulo.
    expect_null(res$nctEdgeTable$notes$none)
    expect_match(res$nctInterpretation$content, "a made-up failure", fixed = TRUE)
})

test_that("with no p-value correction, the NCT texts do not mention one", {

    data <- edgeStructureData()
    data$sex <- factor(rep(c("F", "M"), length.out = nrow(data)))
    res <- runNet(data, runCentrality = FALSE, runNCT = TRUE, group = "sex", nctIter = 100,
                  nctEdges = TRUE, nctCentrality = TRUE, nctAdjust = "none")
    text <- res$nctInterpretation$content
    expect_match(text, "without correction for multiple tests", fixed = TRUE)
    expect_false(grepl("after the correction", text, fixed = TRUE))
    edges <- res$nctEdgeTable
    if (edges$rowCount == 0)
        expect_match(edges$notes$none$note, "without correction for multiple tests", fixed = TRUE)

    # With a correction, the texts say so.
    # ES: Con corrección, los textos lo dicen.
    res <- runNet(data, runCentrality = FALSE, runNCT = TRUE, group = "sex", nctIter = 100,
                  nctEdges = TRUE, nctCentrality = TRUE, nctAdjust = "holm")
    text <- res$nctInterpretation$content
    expect_match(text, "after the correction for multiple tests", fixed = TRUE)
    expect_false(grepl("without correction for multiple tests", text, fixed = TRUE))
})

test_that("the empty edge table note covers only the comparisons that ran", {

    text <- function(k) switch(k,
        no_edges_note = "Corrected.",
        no_edges_note_nocorr = "Uncorrected.",
        no_edges_partial = "Only: %s.")
    expect_null(EGAnetLab:::.el_nct_edges_note(text, "holm", character(0), 3))
    expect_equal(EGAnetLab:::.el_nct_edges_note(text, "holm", c("A vs. B", "A vs. C", "B vs. C"), 3),
                 "Corrected.")
    expect_equal(EGAnetLab:::.el_nct_edges_note(text, "none", "A vs. B", 1), "Uncorrected.")
    expect_equal(EGAnetLab:::.el_nct_edges_note(text, "BH", c("A vs. B", "B vs. C"), 3),
                 "Corrected. Only: A vs. B; B vs. C.")
})

test_that("variables in a node group but not in Variables are named", {

    data <- edgeStructureData()
    data$extra <- data$item1
    groups <- list(list(label = "A", vars = c("item1", "item2", "extra")),
                   list(label = "B", vars = c("item3", "item4")))
    res <- runNet(data, communities = "declared", nodeGroups = groups)
    expect_match(noticeText(res), "not in Variables, so they are not used: extra", fixed = TRUE)

    res <- runNet(data, communities = "declared",
                  nodeGroups = list(list(label = "A", vars = c("extra"))))
    text <- noticeText(res)
    expect_match(text, "not used: extra", fixed = TRUE)
    expect_false(grepl("no variable was placed in a group", text, fixed = TRUE))
})

test_that("the binary-variables notice mentions tetrachoric correlations only for the automatic choice", {

    data <- edgeStructureData()
    data$item1 <- as.numeric(data$item1 > stats::median(data$item1))
    auto <- noticeText(runNet(data, runCentrality = FALSE))
    expect_match(auto, "tetrachoric", fixed = TRUE)
    pearson <- noticeText(runNet(data, runCentrality = FALSE, corr = "pearson"))
    expect_match(pearson, "Variables with only two values (item1)", fixed = TRUE)
    expect_false(grepl("tetrachoric", pearson, fixed = TRUE))
})
