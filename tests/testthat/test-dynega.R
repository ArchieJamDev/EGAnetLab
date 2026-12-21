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
# Dynamic EGA analysis (phase 7).
# ES: Análisis de EGA dinámico (fase 7).
# -----------------------------------------------------------------------------

dynData <- function(persons = 30) {
    utils::data("sim.dynEGA", package = "EGAnet", envir = environment())
    d <- sim.dynEGA[sim.dynEGA$ID %in% c(seq_len(persons / 2), 50 + seq_len(persons / 2)), ]
    d$Time <- stats::ave(seq_len(nrow(d)), d$ID, FUN = seq_along)
    d$Group <- factor(d$Group)
    d$ID <- paste0("P", d$ID)
    rownames(d) <- NULL
    d
}

items <- paste0("V", 1:24)

test_that("dynega waits for the items and the person ID", {

    res <- EGAnetLab::dynega(data = dynData(), vars = paste0("V", 1:24))
    expect_match(res$status$content, "long format", fixed = TRUE)
    expect_equal(res$summary$rowCount, 0)
})

test_that("dynega matches EGAnet::dynEGA at the population level", {

    d <- dynData()
    res <- EGAnetLab::dynega(showGuides = TRUE, data = d, vars = paste0("V", 1:24), id = "ID", time = "Time")

    fit <- EGAnet::dynEGA(d[c(items, "ID")], id = "ID", level = "population", model = "glasso",
                          algorithm = "walktrap", uni.method = "louvain", ncores = 1,
                          seed = 2026, verbose = FALSE)
    wc <- fit$dynEGA$population$wc
    membership <- res$membership$asDF
    expect_equal(nrow(membership), 24)
    expect_equal(as.numeric(membership$population), unname(as.numeric(wc)))
    expect_match(res$interpretation$content, "derivative analyzed", fixed = TRUE)
    expect_match(res$interpretation$content, "Next step", fixed = TRUE)
})

test_that("rows are ordered by the time variable within each person", {

    d <- dynData()
    shuffled <- d[sample(nrow(d)), ]
    a <- EGAnetLab::dynega(data = d, vars = paste0("V", 1:24), id = "ID", time = "Time")$membership$asDF
    b <- EGAnetLab::dynega(data = shuffled, vars = paste0("V", 1:24), id = "ID", time = "Time")$membership$asDF
    expect_equal(a, b)
})

test_that("groups and individuals are summarized", {

    d <- dynData()
    res <- EGAnetLab::dynega(data = d, vars = paste0("V", 1:24), id = "ID", time = "Time", group = "Group",
                             levelIndividual = TRUE, showIndTable = TRUE)

    expect_equal(nrow(res$groupTable$asDF), 2)
    expect_equal(sum(res$groupTable$asDF$persons), 30)
    expect_true(all(c("g_1", "g_2") %in% names(res$membership$asDF)))
    freq <- res$indFreq$asDF
    expect_equal(sum(freq$count), 30)
    expect_equal(nrow(res$indTable$asDF), 30)
    ari <- res$indTable$asDF$ari
    expect_true(all(ari >= -1 & ari <= 1))
    expect_match(res$indInterpretation$content, "ARI", fixed = TRUE)

    # Each person is also compared with the structure of their own group.
    # ES: Cada persona también se compara con la estructura de su propio grupo.
    ind <- res$indTable$asDF
    expect_true(all(c("group", "ariGroup") %in% names(ind)))
    expect_true(all(ind$ariGroup >= -1 & ind$ariGroup <= 1, na.rm = TRUE))
    agree <- res$indAgree$asDF
    expect_equal(nrow(agree), 2)
    expect_true(all(agree$identical >= 0 & agree$identical <= 1))
    expect_true(is.numeric(agree$median))
    expect_match(res$indInterpretation$content, "own group", fixed = TRUE)
})

test_that("persons with too few time points are left out with a note", {

    d <- dynData()
    d <- d[!(d$ID == "P1" & d$Time > 4), ]
    res <- EGAnetLab::dynega(data = d, vars = paste0("V", 1:24), id = "ID", time = "Time")

    expect_match(noticeText(res), "P1", fixed = TRUE)
    expect_equal(res$dataSummary$asDF$persons, 29)
    expect_true(is.numeric(res$dataSummary$asDF$ptMedian))
})

test_that("the adjusted Rand index matches its definition", {

    expect_equal(EGAnetLab:::.el_ari(c(1, 1, 2, 2), c(2, 2, 1, 1)), 1)
    expect_equal(EGAnetLab:::.el_ari(c(1, 1, 1, 2, 2, 3, 3, 3), c(1, 1, 2, 2, 2, 3, 3, 1)),
                 0.2380952, tolerance = 1e-6)
    expect_equal(EGAnetLab:::.el_ari(c(1, 1, 1, 1), c(1, 1, 2, 2)), 0)
})

test_that("dynega is reported in Spanish", {

    res <- inSpanish(EGAnetLab::dynega(showGuides = TRUE, data = dynData(), vars = paste0("V", 1:24), id = "ID",
                                       time = "Time"))
    expect_false(res$intro$visible)
    expect_match(res$interpretation$content, "Siguiente paso", fixed = TRUE)
    expect_false(grepl("EGAnet(?!Lab)", res$interpretation$content, perl = TRUE))
})

test_that("the introduction is shown only while the analysis is empty", {

    empty <- inSpanish(EGAnetLab::dynega(data = dynData(), vars = paste0("V", 1:24)))
    expect_true(empty$intro$visible)
    expect_match(empty$intro$content, "longitudinales intensivos", fixed = TRUE)
    for (name in c("summary", "dataSummary", "membership", "networkPlot", "indFreq"))
        expect_false(empty[[name]]$visible, info = name)
})

test_that("memberships are matched to the items even without names", {

    fit <- list(dynEGA = list(population = list(wc = c(1, 1, 2), n.dim = 2, network = diag(3))))
    out <- EGAnetLab:::.el_dyn_summary(fit, c("a", "b", "c"), c(P1 = 10))
    expect_equal(unname(out$population$wc), c(1, 1, 2))
    expect_equal(names(out$population$wc), c("a", "b", "c"))
    expect_true(is.na(EGAnetLab:::.el_ari(c(NA, NA), c(NA, NA))))
})

test_that("items read as text factors are converted to numbers", {

    f <- factor(c("3", "1", "2", NA), levels = c("1", "2", "3"))
    expect_equal(EGAnetLab:::.el_dyn_numeric(f), c(3, 1, 2, NA))
    g <- factor(c("high", "low"), levels = c("low", "high"))
    expect_equal(EGAnetLab:::.el_dyn_numeric(g), c(2, 1))
    expect_equal(EGAnetLab:::.el_dyn_numeric(c(1L, 2L)), c(1, 2))
})

test_that("a person whose network cannot be estimated does not stop the others", {

    d <- dynData()
    d[d$ID == "P1", paste0("V", 1:24)] <- 1
    res <- EGAnetLab::dynega(data = d, vars = paste0("V", 1:24), id = "ID", time = "Time",
                             levelIndividual = TRUE, showIndTable = TRUE)

    expect_equal(nrow(res$membership$asDF), 24)
    ind <- res$indTable$asDF
    expect_true(sum(!is.na(ind$dims)) >= 29)
})

test_that("schedule variables entered as items are flagged", {

    d <- dynData()
    d$Beep <- (d$Time - 1) %% 4 + 1
    d$Day <- (d$Time - 1) %/% 4 + 1
    res <- EGAnetLab::dynega(data = d, vars = c("V1", "V2", "V3", "V4", "V5", "V6", "V7", "V8", "Beep", "Day"), id = "ID", time = "Time")
    expect_match(noticeText(res), "Beep, Day", fixed = TRUE)
    expect_false(grepl("V1", noticeText(res), fixed = TRUE))
})

test_that("the population network plot takes the plot options", {

    d <- dynData()
    opts <- EGAnetLab:::dynegaOptions$new(vars = paste0("V", 1:24), id = "ID", time = "Time",
                                          layout = "circle", nodeShape = "square", plotTitle = "T")
    mod <- EGAnetLab:::dynegaClass$new(options = opts, data = d)
    mod$init()
    mod$run()
    state <- mod$results$networkPlot$state
    plot <- EGAnetLab:::.el_ega_plot(state$network, state$wc, list(nodeShape = "square", plotTitle = "T"))
    shapes <- unlist(lapply(plot$layers, function(l) l$aes_params$shape))
    expect_true(15 %in% shapes)
    expect_false(19 %in% shapes)
    expect_equal(plot$labels$title, "T")
})

test_that("isolated items are labelled in the network legend", {

    net <- matrix(0, 4, 4, dimnames = list(paste0("A", 1:4), paste0("A", 1:4)))
    net[1, 2] <- net[2, 1] <- 0.4
    net[2, 3] <- net[3, 2] <- 0.3
    wc <- c(A1 = 1, A2 = 1, A3 = 2, A4 = NA)
    labels_of <- function(label) {
        p <- EGAnetLab:::.el_ega_plot(net, wc, list(), isolated_label = label)
        scale <- Filter(function(s) "colour" %in% s$aesthetics, p$scales$scales)[[1]]
        as.character(scale$labels)
    }
    expect_true("Aislado" %in% labels_of("Aislado"))
    expect_true("Isolated" %in% labels_of("Isolated"))
    expect_false(anyNA(labels_of("Aislado")))
})

test_that("a grouping variable with a single group is explained with a notice", {

    d <- dynData()
    d$One <- factor("A")
    res <- EGAnetLab::dynega(data = d, vars = paste0("V", 1:24), id = "ID", time = "Time",
                             group = "One", levelGroup = TRUE)
    expect_true(res$groupTable$visible)
    expect_match(noticeText(res), "only one group", fixed = TRUE)
})

test_that("dimension counts in Dynamic EGA are numbers", {

    res <- EGAnetLab::dynega(data = dynData(), vars = paste0("V", 1:24), id = "ID", time = "Time",
                             group = "Group", levelIndividual = TRUE, showIndTable = TRUE)
    expect_true(is.numeric(res$groupTable$asDF$dims))
    expect_true(is.numeric(res$indFreq$asDF$dims))
    expect_true(is.numeric(res$indTable$asDF$dims))
})

test_that("Structure of each group is hidden by its schema without a grouping variable", {

    res <- EGAnetLab::dynega(data = dynData(), vars = paste0("V", 1:24), id = "ID", time = "Time",
                             levelGroup = TRUE)
    expect_false(res$groupTable$visible)
    expect_false(grepl("only one group", noticeText(res), fixed = TRUE))
})

test_that("Reading guides hides the fixed Next step sentence", {

    d <- dynData()
    nxt <- substr(EGAnetLab:::.el_text(textSelf(), "dyn", "interp_next"), 1, 40)
    on <- EGAnetLab::dynega(data = d, vars = paste0("V", 1:24), id = "ID", time = "Time", showGuides = TRUE)
    off <- EGAnetLab::dynega(data = d, vars = paste0("V", 1:24), id = "ID", time = "Time",
                             showGuides = FALSE)
    expect_true(grepl(nxt, on$interpretation$content, fixed = TRUE))
    expect_false(grepl(nxt, off$interpretation$content, fixed = TRUE))
})
