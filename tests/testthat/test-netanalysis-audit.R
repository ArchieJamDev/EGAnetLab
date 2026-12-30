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
# Pre-submission checks for the Psychological Network Analysis: one test per
# point of jamovi's earlier audits of the suite that can be automated, plus
# graceful behavior on pathological data.
# ES: Comprobaciones previas al envío del Análisis de redes psicológicas: una
# prueba por cada punto de las auditorías anteriores de jamovi a la suite que
# se puede automatizar, más un comportamiento controlado ante datos
# patológicos.
# -----------------------------------------------------------------------------

repoFile <- function(...) testthat::test_path("..", "..", ...)
hasRepo <- function() file.exists(repoFile("DESCRIPTION"))
netItems12 <- paste0("item", 1:12)

runNet12 <- function(data, ...)
    do.call(EGAnetLab::netanalysis,
            c(list(data = data, vars = netItems12, showNetworkPlot = FALSE), list(...)))

# A run either finishes or stops with one of the analysis' own messages.
# ES: Una ejecución termina o se detiene con uno de los mensajes propios.
expectNetGraceful <- function(expr) {
    res <- tryCatch(expr, error = function(e) e)
    if (inherits(res, "error")) {
        keys <- EGAnetLab:::.el_net_text_keys()
        texts <- unlist(lapply(names(keys), function(section)
            lapply(keys[[section]], function(key)
                EGAnetLab:::.el_net_text(textSelf(), section, key))), use.names = FALSE)
        prefixes <- unique(vapply(strsplit(texts, "%", fixed = TRUE),
                                  function(x) substr(x[1], 1, 40), character(1)))
        prefixes <- prefixes[nchar(prefixes) >= 20]
        known <- any(vapply(prefixes, function(p) grepl(p, conditionMessage(res), fixed = TRUE),
                            logical(1)))
        expect_true(known, info = paste("Raw error:", conditionMessage(res)))
        return(invisible(NULL))
    }
    expect_true(TRUE)
    invisible(res)
}

test_that("the version is the same in DESCRIPTION, 0000.yaml and every analysis", {

    skip_if_not(hasRepo())
    version <- unname(read.dcf(repoFile("DESCRIPTION"), fields = "Version")[1, 1])
    module <- yaml::read_yaml(repoFile("jamovi", "0000.yaml"))
    expect_equal(as.character(module$version), version)
    expect_equal(EGAnetLab:::.el_module_version, version)
    for (a in c("ega", "dynega", "netanalysis")) {
        y <- yaml::read_yaml(repoFile("jamovi", paste0(a, ".a.yaml")))
        expect_equal(as.character(y$version), version, info = a)
    }
    # The citation in the README and CITATION.cff give the same version.
    # ES: La cita del README y CITATION.cff dan la misma versión.
    readme <- readLines(repoFile("README.md"), encoding = "UTF-8")
    start <- grep("*EGAnetLab: A jamovi module", readme, fixed = TRUE)
    expect_length(start, 1)
    cite <- paste(readme[start + 0:1], collapse = " ")
    expect_match(cite, sprintf("(Version %s)", version), fixed = TRUE)
    cff <- yaml::read_yaml(repoFile("CITATION.cff"))
    expect_equal(as.character(cff$version), version)
})

test_that("networktools and the other packages used are in Imports", {

    skip_if_not(hasRepo())
    imports <- read.dcf(repoFile("DESCRIPTION"), fields = "Imports")[1, 1]
    for (p in c("networktools", "bootnet", "NetworkComparisonTest", "EGAnet"))
        expect_match(imports, p, fixed = TRUE)
})

test_that("the analysis code uses no jmvcore internals and hides no failed section", {

    skip_if_not(hasRepo())
    code <- paste(readLines(repoFile("R", "netanalysis.b.R"), warn = FALSE), collapse = "\n")
    expect_false(grepl("$.setPath", code, fixed = TRUE))
    expect_false(grepl("$.__enclos_env__", code, fixed = TRUE))
    # Only table columns are hidden; whole results follow their yaml.
    # ES: Solo se ocultan columnas; los resultados siguen su yaml.
    hidden <- regmatches(code, gregexpr("[^\n]*setVisible\\(FALSE\\)[^\n]*", code))[[1]]
    expect_true(all(grepl("getColumn", hidden)), info = paste(hidden, collapse = "\n"))
    # Checkpoint inside the resampling loops, handed to both helpers.
    # ES: Checkpoint dentro de los bucles, pasado a los dos helpers.
    expect_equal(lengths(regmatches(code, gregexpr("checkpoint = function() private$.checkpoint()",
                                                   code, fixed = TRUE))), 2L)
})

test_that("there is no palette or language option and no plain visible with &&", {

    skip_if_not(hasRepo())
    a <- yaml::read_yaml(repoFile("jamovi", "netanalysis.a.yaml"))
    names <- vapply(a$options, `[[`, "", "name")
    expect_false(any(grepl("palette|reportLang|language", names, ignore.case = TRUE)))
    r <- readLines(repoFile("jamovi", "netanalysis.r.yaml"), warn = FALSE)
    vis <- grep("visible:", r, value = TRUE)
    # Every visible expression that mentions variables uses length().
    # ES: Toda expresión visible que menciona variables usa length().
    vars_vis <- grep("\\b(vars|group|pairedVars)\\b", vis, value = TRUE)
    expect_true(all(grepl("length\\(", vars_vis)), info = paste(vars_vis, collapse = "\n"))
})

test_that("every table or plot that uses a method cites it", {

    skip_if_not(hasRepo())
    refs <- names(yaml::read_yaml(repoFile("jamovi", "00refs.yaml"))$refs)
    r <- yaml::read_yaml(repoFile("jamovi", "netanalysis.r.yaml"))
    used <- unique(unlist(lapply(r$items, `[[`, "refs")))
    expect_true(all(used %in% refs), info = paste(setdiff(used, refs), collapse = ", "))
    for (name in c("netStats", "cenTable", "bnCS", "nctGlobal"))
        expect_gt(length(Filter(function(i) i$name == name, r$items)[[1]]$refs), 0)
})

test_that("statistics are numeric columns", {

    skip_if_not(hasRepo())
    r <- yaml::read_yaml(repoFile("jamovi", "netanalysis.r.yaml"))
    numeric_cols <- c("weight", "strength", "ei", "ei2", "bstrength", "bei", "cs", "low",
                      "high", "p", "value1", "value2", "stat", "n", "edges", "density")
    for (item in r$items) {
        for (col in item$columns) {
            if (col$name %in% numeric_cols)
                expect_true(col$type %in% c("number", "integer"),
                            info = paste(item$name, col$name))
        }
    }
})

test_that("report texts name EGAnetLab, never EGAnet alone, and no R functions", {

    keys <- EGAnetLab:::.el_net_text_keys()
    for (section in names(keys)) {
        for (key in keys[[section]]) {
            text <- paste(EGAnetLab:::.el_net_text(textSelf(), section, key), collapse = " ")
            expect_false(grepl("EGAnet(?!Lab)", text, perl = TRUE), info = paste(section, key))
            expect_false(grepl("[A-Za-z]\\(\\)", text), info = paste(section, key))
            expect_false(grepl("JASP", text, fixed = TRUE), info = paste(section, key))
        }
    }
})

test_that("pathological data end gracefully", {

    expectNetGraceful(runNet12(edgeConstantItemData()))
    expectNetGraceful(runNet12(edgeEmptyItemData()))
    expectNetGraceful(runNet12(edgeSingleRowData()))
    expectNetGraceful(runNet12(edgeNoCompleteRowData()))
    expectNetGraceful(runNet12(edgeNoCompleteRowData(), naData = "listwise"))
    expectNetGraceful(runNet12(edgeMissingData()))
    expectNetGraceful(runNet12(edgeLikertData()))
    data <- edgeSpecialNameData()
    expectNetGraceful(do.call(EGAnetLab::netanalysis,
                              list(data = data, vars = names(data), showNetworkPlot = FALSE)))
})

test_that("binary variables and few cases per variable are flagged", {

    res <- runNet12(edgeBinaryData())
    expect_match(noticeText(res), "two values", fixed = TRUE)
    res <- runNet12(edgeStructureData(n = 60))
    expect_gt(nchar(noticeText(res)), 0)
})

test_that("one declared group gives no bridge centrality, with a notice", {

    groups <- list(list(label = "Only", vars = netItems12))
    res <- runNet12(edgeStructureData(), communities = "declared", nodeGroups = groups)
    expect_match(noticeText(res), "only one was found", fixed = TRUE)
})

test_that("an NCT grouping variable with one level explains why there is no test", {

    data <- edgeStructureData()
    data$g <- factor("a")
    res <- runNet12(data, runNCT = TRUE, group = "g", nctIter = 100)
    expect_equal(res$nctGlobal$rowCount, 0)
    expect_gt(nchar(noticeText(res)), 0)
})

test_that("one block of permutations reproduces NCT's edge and centrality p-values", {

    data <- edgeStructureData()
    est <- EGAnetLab:::.el_net_estimator("pearson", "pairwise", 0.5)
    mine <- EGAnetLab:::.el_net_nct(data[1:150, 1:6], data[151:300, 1:6], iter = 60,
                                    estimator = est, edges = TRUE, centrality = TRUE,
                                    adjust = "none", seed = 3)$value
    pairs <- utils::combn(6, 2, simplify = FALSE)
    ref <- EGAnetLab:::.el_with_seed(3, suppressMessages(NetworkComparisonTest::NCT(
        data[1:150, 1:6], data[151:300, 1:6], it = 60, progressbar = FALSE, verbose = FALSE,
        estimator = est, test.edges = TRUE, edges = pairs, test.centrality = TRUE,
        p.adjust.methods = "none")))
    expect_equal(sort(mine$edges$p), sort(as.numeric(ref$einv.pvals[["p-value"]])))
    expect_equal(sort(mine$centrality$p), sort(as.numeric(ref$diffcen.pval)))
})

test_that("init works with the header only, as jamovi calls it", {

    data <- edgeStructureData()
    data$sex <- factor(rep(c("F", "M"), length.out = nrow(data)))
    opts <- EGAnetLab:::netanalysisOptions$new(vars = netItems12, runStability = TRUE,
                                               runNCT = TRUE, group = "sex",
                                               communities = "detect")
    a <- EGAnetLab:::netanalysisClass$new(options = opts, data = data[0, ])
    expect_no_error(a$init())
    expect_equal(a$results$cenTable$rowCount, 12)
    expect_equal(a$results$bnCS$rowCount, 5)
})

test_that("without a grouping variable the NCT tables stay hidden", {

    opts <- EGAnetLab:::netanalysisOptions$new(vars = c("a", "b", "c"), runNCT = TRUE,
                                               nctEdges = TRUE, nctCentrality = TRUE)
    results <- EGAnetLab:::netanalysisResults$new(options = opts)
    for (name in c("groupSizes", "nctGlobal", "nctEdgeTable", "nctCentralityTable",
                   "nctInterpretation")) {
        results[[name]]$.update()
        expect_false(results[[name]]$visible, info = name)
    }
    results$nctStatus$.update()
    expect_true(results$nctStatus$visible)
})

test_that("a failed NCT comparison is explained without R's own messages", {

    data <- edgeLikertData(categories = 3)
    data$g <- factor(c(rep("a", 140), rep("b", 140), rep("c", 20)))
    res <- runNet12(data, runCentrality = FALSE, runNCT = TRUE, group = "g", nctIter = 100,
                    nctEdges = TRUE)
    text <- paste(res$nctInterpretation$content, noticeText(res))
    expect_false(grepl("missing value where", text, fixed = TRUE))
    expect_false(grepl("standard deviation is zero", text, fixed = TRUE))
    # The structure row has no group values, and no cell shows NaN.
    # ES: La fila de estructura no tiene valores por grupo y ninguna celda muestra NaN.
    global <- res$nctGlobal$asDF
    expect_false(any(vapply(global, function(col) any(is.nan(suppressWarnings(as.numeric(col)))),
                            logical(1))))
})
