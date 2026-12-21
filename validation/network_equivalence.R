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

# -----------------------------------------------------------------------------
# Numerical equivalence of the Psychological Network Analysis:
# EGAnetLab::netanalysis() vs. direct calls to EGAnet, networktools, bootnet
# and NetworkComparisonTest with the same options and seeds.
# ES: Equivalencia numérica del Análisis de redes psicológicas:
# EGAnetLab::netanalysis() frente a llamadas directas a EGAnet, networktools,
# bootnet y NetworkComparisonTest con las mismas opciones y semillas.
#
# EGAnetLab runs bootnet and the NCT in blocks of 100 samples (seed + block
# - 1) so jamovi can stop between blocks. With 100 samples there is one
# block, so the numbers must be identical to a single direct call.
# ES: EGAnetLab ejecuta bootnet y el NCT en bloques de 100 muestras
# (semilla + bloque - 1) para que jamovi pueda detenerse entre bloques. Con
# 100 muestras hay un solo bloque, así que los números deben ser idénticos
# a una sola llamada directa.
#
# Run from the repository root: Rscript validation/network_equivalence.R
# -----------------------------------------------------------------------------

suppressMessages({
    library(EGAnet); library(bootnet); library(networktools); library(NetworkComparisonTest)
})

B <- 100
SEED <- 2026
quiet <- function(expr) suppressWarnings(suppressMessages(expr))
with_seed <- function(seed, expr) { set.seed(seed); expr }

bfi <- utils::read.csv(file.path("data", "eganetlab_bfi.csv"))
items <- c(paste0("A", 1:5), paste0("N", 1:5))
x <- bfi[, items]
communities <- rep(c("Agreeableness", "Neuroticism"), each = 5)

est <- function(x, ...) {
    n <- as.matrix(EGAnet::network.estimation(x, corr = "auto", na.data = "pairwise",
                                              model = "glasso", gamma = 0.5, verbose = FALSE))
    diag(n) <- 0
    dimnames(n) <- list(colnames(x), colnames(x))
    n
}

# EGAnetLab --------------------------------------------------------------------
lab <- quiet(do.call(EGAnetLab::netanalysis, list(
    data = bfi, vars = items, cenStandardize = FALSE,
    communities = "declared",
    nodeGroups = list(list(label = "Agreeableness", vars = items[1:5]),
                      list(label = "Neuroticism", vars = items[6:10])),
    runStability = TRUE, bnIter = B, bnCaseIter = B, bnSeed = SEED,
    runNCT = TRUE, group = "gender", nctIter = B, nctCorr = "same", groupSeed = SEED,
    showNetworkPlot = FALSE)))

cen <- lab$cenTable$asDF
cs <- lab$bnCS$asDF
nct <- lab$nctGlobal$asDF

# Direct calls -----------------------------------------------------------------
net <- est(x)
ei <- networktools::expectedInf(net, step = "both")
br <- networktools::bridge(net, communities = communities)

fit <- with_seed(SEED, bootnet::estimateNetwork(x, default = "none", fun = est,
                                                labels = items, verbose = FALSE))
stats <- c("strength", "expectedInfluence", "bridgeStrength", "bridgeExpectedInfluence")
case <- with_seed(SEED, quiet(bootnet::bootnet(fit, nBoots = B, type = "case",
                                               statistics = stats, communities = communities,
                                               nCores = 1, verbose = FALSE)))
cs_direct <- bootnet::corStability(case, cor = 0.7, statistics = stats, verbose = FALSE)

# The NCT uses complete cases, with the groups in their order of appearance.
# ES: El NCT usa casos completos, con los grupos en su orden de aparición.
g <- as.character(bfi$gender)
lev <- unique(g[!is.na(g)])
d1 <- x[!is.na(g) & g == lev[1], ]
d2 <- x[!is.na(g) & g == lev[2], ]
d1 <- d1[stats::complete.cases(d1), ]
d2 <- d2[stats::complete.cases(d2), ]
nct_direct <- with_seed(SEED, quiet(NetworkComparisonTest::NCT(
    d1, d2, it = B, progressbar = FALSE, verbose = FALSE, estimator = est)))

cs_value <- function(row) cs$cs[row]
rows <- list(
    c("Edges", lab$netStats$asDF$edges[1], sum(net[upper.tri(net)] != 0)),
    c("Strength, A1", cen$strength[cen$item == "A1"], sum(abs(net[, "A1"]))),
    c("Expected influence, N1", cen$ei[cen$item == "N1"], sum(net[, "N1"])),
    c("Two-step expected influence, A2", cen$ei2[cen$item == "A2"], ei$step2[["A2"]]),
    c("Bridge strength, A5", cen$bstrength[cen$item == "A5"], br[["Bridge Strength"]][["A5"]]),
    c("Bridge expected influence, N4", cen$bei[cen$item == "N4"],
      br[["Bridge Expected Influence (1-step)"]][["N4"]]),
    c("CS, strength", cs_value(1), cs_direct[["strength"]]),
    c("CS, expected influence", cs_value(2), cs_direct[["expectedInfluence"]]),
    c("CS, bridge strength", cs_value(4), cs_direct[["bridgeStrength"]]),
    c("CS, bridge expected influence", cs_value(5), cs_direct[["bridgeExpectedInfluence"]]),
    c("NCT, global strength p", nct$p[2], nct_direct$glstrinv.pval),
    c("NCT, network structure p", nct$p[1], nct_direct$nwinv.pval))

num <- function(v) suppressWarnings(as.numeric(v))
results <- data.frame(
    quantity = vapply(rows, `[`, "", 1),
    EGAnetLab = round(num(vapply(rows, `[`, "", 2)), 6),
    direct = round(num(vapply(rows, `[`, "", 3)), 6))
results$agree <- !is.na(results$EGAnetLab) & !is.na(results$direct) &
    abs(results$EGAnetLab - results$direct) <= 1e-6

print(results, row.names = FALSE)
cat("\n", R.version.string, "\n", sep = "")
for (p in c("EGAnet", "bootnet", "networktools", "NetworkComparisonTest"))
    cat(p, as.character(utils::packageVersion(p)), "\n")
utils::write.csv(results, file.path("validation", "network_equivalence_results.csv"),
                 row.names = FALSE)

if (!all(results$agree))
    stop("EGAnetLab and the direct calls disagree in at least one quantity.")
