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
# Helpers of the Network Analysis (psychological networks of variables).
# ES: Funciones auxiliares del Análisis de redes (redes psicológicas de
# variables).
#
# Long resampling runs (bootstrap, permutations) go in blocks of
# .el_net_block() replicates, each block seeded with seed + block - 1, and
# jamovi's checkpoint is called between blocks, so a change in the options
# panel stops the run within one block. With a single block (iterations up
# to the block size) the result is identical to a direct bootnet or NCT call
# with the same seed (validation/procedure_equivalence.R).
# ES: Los remuestreos largos (bootstrap, permutaciones) se hacen en bloques
# de .el_net_block() réplicas, cada bloque con la semilla seed + bloque - 1,
# y se llama al checkpoint de jamovi entre bloques, así que un cambio en el
# panel de opciones detiene la ejecución en un bloque como mucho. Con un solo
# bloque (iteraciones hasta el tamaño del bloque) el resultado es idéntico a
# una llamada directa a bootnet o NCT con la misma semilla.
# -----------------------------------------------------------------------------

.el_net_block <- function() 100L

# Sizes of the blocks for iter replicates.
# ES: Tamaños de los bloques para iter réplicas.
.el_net_blocks <- function(iter, block = .el_net_block()) {
    iter <- as.integer(iter)
    n <- ceiling(iter / block)
    sizes <- rep(block, n)
    sizes[n] <- iter - block * (n - 1)
    sizes
}

# -----------------------------------------------------------------------------
# .el_net_gamma()
#
# Input: value - the gamma option ("g50", "g25", "g0").
# Output: the EBIC hyperparameter as a number.
# ES: Entrada: value - la opción gamma. Salida: el hiperparámetro del EBIC.
# -----------------------------------------------------------------------------
.el_net_gamma <- function(value) {
    switch(as.character(value), g0 = 0, g25 = 0.25, g50 = 0.5, 0.5)
}

# -----------------------------------------------------------------------------
# .el_net_estimator()
#
# Input: corr, na_data, gamma - estimation options.
# Output: a function(x, ...) returning the GLASSO-EBIC network of x as a
#   symmetric matrix with the variable names as dimnames. It is the
#   estimator of the main network, of every bootstrap sample and of the NCT.
# ES: Salida: una función(x, ...) que devuelve la red GLASSO-EBIC de x como
#   matriz simétrica con los nombres de las variables. Es el estimador de la
#   red principal, de cada muestra bootstrap y del NCT.
# -----------------------------------------------------------------------------
.el_net_estimator <- function(corr = "auto", na_data = "pairwise", gamma = 0.5) {
    force(corr); force(na_data); force(gamma)
    function(x, ...) {
        x <- as.data.frame(x)
        net <- EGAnet::network.estimation(
            data = x, corr = corr, na.data = na_data, model = "glasso",
            gamma = gamma, verbose = FALSE)
        net <- as.matrix(net)
        diag(net) <- 0
        dimnames(net) <- list(colnames(x), colnames(x))
        net
    }
}

# -----------------------------------------------------------------------------
# .el_net_groups()
#
# Input: items - variable names; mode - "none", "declared" or "detect";
#   declared - the nodeGroups option (list of label + vars); network - the
#   estimated network (for "detect").
# Output: NULL for "none"; otherwise a list with groups (named character
#   vector, one label per item), unassigned (items left out of the declared
#   groups), repeated (items declared in more than one group), unknown
#   (variables declared in a group but not among items, so not used) and n
#   (number of distinct groups). Unassigned items form their own group, labeled with
#   other_label, so bridge centrality is defined for every item. Detection
#   uses Walktrap on the estimated network, as EGA does; isolated items form
#   the group isolated_label.
# ES: Salida: NULL para "none"; si no, una lista con groups (un rótulo por
#   ítem), unassigned, repeated, unknown (variables declaradas en un grupo
#   pero ausentes de items, que no se usan) y n. Los ítems sin grupo forman su propio
#   grupo, para que la centralidad puente esté definida para todos. La
#   detección usa Walktrap sobre la red estimada, como EGA; los ítems
#   aislados forman el grupo isolated_label.
# -----------------------------------------------------------------------------
.el_net_groups <- function(items, mode, declared = list(), network = NULL,
                           other_label = "Not assigned", isolated_label = "Isolated",
                           group_label = "Group %s") {

    if (identical(mode, "none"))
        return(NULL)

    groups <- stats::setNames(rep(NA_character_, length(items)), items)
    repeated <- character(0)
    unknown <- character(0)
    if (identical(mode, "declared")) {
        listed <- unique(as.character(unlist(lapply(declared, function(g) g$vars))))
        unknown <- setdiff(listed, items)
        for (g in declared) {
            label <- trimws(as.character(g$label))
            vars <- intersect(as.character(unlist(g$vars)), items)
            if (length(vars) == 0)
                next
            if (!nzchar(label))
                label <- sprintf(group_label, length(unique(stats::na.omit(groups))) + 1)
            repeated <- c(repeated, vars[!is.na(groups[vars])])
            groups[vars][is.na(groups[vars])] <- label
        }
        unassigned <- items[is.na(groups)]
        groups[is.na(groups)] <- other_label
    } else {
        wc <- NULL
        if (!is.null(network) && sum(network[upper.tri(network)] != 0) > 0)
            wc <- tryCatch(EGAnet::community.detection(network, algorithm = "walktrap"),
                           error = function(e) NULL)
        if (!is.null(wc)) {
            wc <- as.numeric(wc)
            groups[] <- ifelse(is.na(wc), isolated_label, sprintf(group_label, wc))
        } else {
            groups[] <- isolated_label
        }
        unassigned <- character(0)
    }

    list(groups = groups, unassigned = unassigned, repeated = unique(repeated),
         unknown = unknown, n = length(unique(groups)))
}

# -----------------------------------------------------------------------------
# .el_net_centrality()
#
# Input: network - symmetric weight matrix with dimnames; groups - named
#   group labels (or NULL); standardize - z values across items.
# Output: data frame item, strength, ei, ei2, bstrength, bei (the bridge
#   columns NA without two or more groups) with attribute "raw" holding the
#   unstandardized values. Strength and expected influence (1 step) come
#   from qgraph::centrality(), as in bootnet; expected influence of two steps
#   and bridge strength and expected influence from networktools (Robinaugh
#   et al., 2016; Jones et al., 2021).
# ES: Salida: data frame item, strength, ei, ei2, bstrength, bei (las
#   columnas puente NA sin dos o más grupos) con el atributo "raw" con los
#   valores sin estandarizar. Fuerza e influencia esperada (1 paso) vienen de
#   qgraph::centrality(), como en bootnet; la influencia esperada de dos
#   pasos y la fuerza e influencia esperada puente, de networktools.
# -----------------------------------------------------------------------------
.el_net_centrality <- function(network, groups = NULL, standardize = TRUE) {

    network <- as.matrix(network)
    diag(network) <- 0
    base <- attr(.el_centrality(network, closbetw = FALSE, standardize = FALSE), "raw")
    ei2 <- networktools::expectedInf(network, step = "both")$step2

    raw <- data.frame(item = base$item, strength = base$strength, ei = base$ei,
                      ei2 = as.numeric(ei2[base$item]),
                      bstrength = NA_real_, bei = NA_real_, stringsAsFactors = FALSE)
    if (!is.null(groups) && length(unique(groups)) >= 2) {
        br <- networktools::bridge(network, communities = unname(groups[base$item]),
                                   useCommunities = "all", normalize = FALSE)
        raw$bstrength <- as.numeric(br[["Bridge Strength"]][base$item])
        raw$bei <- as.numeric(br[["Bridge Expected Influence (1-step)"]][base$item])
    }

    out <- raw
    if (standardize) {
        z <- function(x) {
            s <- stats::sd(x, na.rm = TRUE)
            if (all(is.na(x)) || is.na(s) || s == 0) return(rep(NA_real_, length(x)))
            (x - mean(x, na.rm = TRUE)) / s
        }
        for (col in c("strength", "ei", "ei2", "bstrength", "bei"))
            out[[col]] <- z(raw[[col]])
    }
    attr(out, "raw") <- raw
    out
}

# bootnet's correlation for the stability analysis: 0 when one of the two
# vectors does not vary.
# ES: Correlación de bootnet para el análisis de estabilidad: 0 cuando uno
# de los dos vectores no varía.
.el_net_cor0 <- function(x, y) {
    if (all(is.na(x)) || all(is.na(y)))
        return(NA_real_)
    if (isTRUE(stats::sd(x, na.rm = TRUE) == 0) || isTRUE(stats::sd(y, na.rm = TRUE) == 0))
        return(0)
    stats::cor(x, y, use = "pairwise.complete.obs")
}

# Joins the boot tables of several bootnet blocks into the first block's
# object, renumbering the samples, so summary() and corStability() see one
# run. The bootstrap networks are dropped: the report never reads them.
# ES: Une las tablas de varios bloques de bootnet en el objeto del primer
# bloque, renumerando las muestras, para que summary() y corStability() vean
# una sola ejecución. Las redes bootstrap se descartan.
.el_net_join_boots <- function(blocks) {
    out <- blocks[[1]]
    offset <- 0L
    tables <- list()
    for (b in blocks) {
        tab <- b$bootTable
        ids <- as.integer(sub("^boot ", "", tab$name))
        tab$name <- paste("boot", ids + offset)
        tables[[length(tables) + 1]] <- tab
        offset <- offset + length(b$boots)
    }
    out$bootTable <- do.call(rbind, tables)
    out$nBoots <- offset
    out$boots <- NULL
    out
}

# -----------------------------------------------------------------------------
# .el_net_bootnet()
#
# Input: data - variable data; estimator - .el_net_estimator(); iter,
#   case_iter - bootstrap samples; seed; groups - group labels (bridge
#   measures when two or more); diff - also the difference tests; checkpoint
#   - function called between blocks.
# Output: list with edges (a, b, weight, low, high, nonzero), cases
#   (measure, drop, mean, low, high), cs (named CS coefficients), diff (NULL
#   or data frame item, measure, higher, lower), edge_diff (NULL or list
#   pairs, differ), iter, case_iter, seed.
#   Edges and the difference tests come from resampling cases with
#   replacement; CS from dropping cases (Epskamp et al., 2018). The CS of
#   the two-step expected influence follows corStability()'s rule on the
#   networks of the same case-dropping samples.
# ES: Salida: lista con edges, cases, cs, diff, edge_diff, iter, case_iter y
#   seed. Las aristas y las pruebas de diferencia vienen del remuestreo de
#   casos con reposición; el CS, de la eliminación de casos. El CS de la
#   influencia esperada de dos pasos sigue la regla de corStability() sobre
#   las redes de las mismas muestras.
# -----------------------------------------------------------------------------
.el_net_bootnet <- function(data, estimator, iter, case_iter, seed, groups = NULL,
                            diff = FALSE, checkpoint = function() NULL) {

    data <- as.data.frame(data)
    labels <- colnames(data)
    has_groups <- !is.null(groups) && length(unique(groups)) >= 2
    communities <- if (has_groups) unname(groups[labels]) else NULL

    net <- .el_with_seed(seed, bootnet::estimateNetwork(
        data, default = "none", fun = estimator, labels = labels, verbose = FALSE))
    graph <- as.matrix(net$graph)
    dimnames(graph) <- list(labels, labels)

    # Resampling cases with replacement, in blocks.
    # ES: Remuestreo de casos con reposición, en bloques.
    np_stats <- c("edge", if (diff) c("strength", "expectedInfluence"))
    np_blocks <- list()
    sizes <- .el_net_blocks(iter)
    for (k in seq_along(sizes)) {
        checkpoint()
        np_blocks[[k]] <- .el_with_seed(seed + k - 1L, suppressMessages(bootnet::bootnet(
            net, nBoots = sizes[k], type = "nonparametric",
            statistics = np_stats, nCores = 1, verbose = FALSE)))
    }
    b_np <- .el_net_join_boots(np_blocks)
    rm(np_blocks)

    # Dropping cases, in blocks. The two-step expected influence is
    # correlated here with the original, sample by sample.
    # ES: Eliminación de casos, en bloques. La influencia esperada de dos
    # pasos se correlaciona aquí con la original, muestra por muestra.
    measures <- c("strength", "expectedInfluence",
                  if (has_groups) c("bridgeStrength", "bridgeExpectedInfluence"))
    ei2_orig <- networktools::expectedInf(graph, step = "both")$step2[labels]
    case_blocks <- list()
    ei2_rows <- list()
    sizes <- .el_net_blocks(case_iter)
    for (k in seq_along(sizes)) {
        checkpoint()
        args <- list(net, nBoots = sizes[k], type = "case", statistics = measures,
                     nCores = 1, verbose = FALSE)
        if (has_groups)
            args$communities <- communities
        b <- .el_with_seed(seed + k - 1L, suppressMessages(do.call(bootnet::bootnet, args)))
        ei2_rows[[k]] <- data.frame(
            drop = vapply(b$boots, function(s) 1 - s$nPerson / nrow(data), numeric(1)),
            stability = vapply(b$boots, function(s) {
                g <- as.matrix(s$graph)
                diag(g) <- 0
                .el_net_cor0(as.numeric(networktools::expectedInf(g, step = "both")$step2), as.numeric(ei2_orig))
            }, numeric(1)))
        case_blocks[[k]] <- b
    }
    b_case <- .el_net_join_boots(case_blocks)
    rm(case_blocks)

    # Edges: the non-zero edges of the estimated network, with percentile
    # intervals and the share of samples in which the edge was not zero.
    # ES: Aristas: las distintas de cero de la red estimada, con intervalos
    # percentiles y la proporción de muestras en que la arista no fue cero.
    boot_tab <- b_np$bootTable
    edge_tab <- boot_tab[boot_tab$type == "edge", , drop = FALSE]
    idx <- which(upper.tri(graph) & graph != 0, arr.ind = TRUE)
    edges <- data.frame(a = labels[idx[, 1]], b = labels[idx[, 2]],
                        weight = graph[idx], stringsAsFactors = FALSE)
    if (nrow(edges) > 0) {
        stats <- t(vapply(seq_len(nrow(edges)), function(i) {
            v <- edge_tab$value[(edge_tab$node1 == edges$a[i] & edge_tab$node2 == edges$b[i]) |
                                (edge_tab$node1 == edges$b[i] & edge_tab$node2 == edges$a[i])]
            if (length(v) == 0) return(c(NA_real_, NA_real_, NA_real_))
            c(stats::quantile(v, c(0.025, 0.975), names = FALSE, na.rm = TRUE),
              mean(v != 0, na.rm = TRUE))
        }, numeric(3)))
        edges$low <- stats[, 1]
        edges$high <- stats[, 2]
        edges$nonzero <- stats[, 3]
        edges <- edges[order(-abs(edges$weight)), , drop = FALSE]
        rownames(edges) <- NULL
    } else {
        edges$low <- edges$high <- edges$nonzero <- numeric(0)
    }

    # Case dropping summary and CS coefficients.
    # ES: Resumen de la eliminación de casos y coeficientes CS.
    case_sum <- as.data.frame(summary(b_case, statistics = measures))
    cases <- data.frame(
        measure = as.character(case_sum$type),
        drop = 1 - case_sum$nPerson / nrow(data),
        mean = case_sum$mean, low = case_sum$q2.5, high = case_sum$q97.5,
        stringsAsFactors = FALSE)
    cs <- bootnet::corStability(b_case, cor = 0.7, statistics = measures, verbose = FALSE)
    cs <- as.list(cs[measures])

    ei2 <- do.call(rbind, ei2_rows)
    ei2_sum <- do.call(rbind, lapply(split(ei2, ei2$drop), function(d) data.frame(
        measure = "expectedInfluence2", drop = d$drop[1],
        mean = mean(d$stability, na.rm = TRUE),
        low = stats::quantile(d$stability, 0.025, names = FALSE, na.rm = TRUE),
        high = stats::quantile(d$stability, 0.975, names = FALSE, na.rm = TRUE),
        P = mean(d$stability > 0.7, na.rm = TRUE))))
    ok <- ei2_sum$drop[!is.na(ei2_sum$P) & ei2_sum$P > 0.95]
    cs_ei2 <- if (length(ok) == 0) 0 else max(ok)
    cs <- c(cs[1:2], list(expectedInfluence2 = cs_ei2), cs[-(1:2)])
    cases <- rbind(cases, ei2_sum[, c("measure", "drop", "mean", "low", "high")])
    order_measures <- names(cs)
    cases <- cases[order(match(cases$measure, order_measures), cases$drop), , drop = FALSE]
    rownames(cases) <- NULL

    # Difference tests: for each pair, whether the 95% bootstrap interval of
    # the difference excludes zero, with the quantiles bootnet's
    # differenceTest() uses (type 6).
    # ES: Pruebas de diferencia: para cada par, si el intervalo bootstrap del
    # 95% de la diferencia excluye el cero (bootnet::differenceTest()).
    diff_tab <- NULL
    edge_diff <- NULL
    if (diff) {
        rows <- list()
        for (m in c("strength", "expectedInfluence")) {
            tab <- boot_tab[boot_tab$type == m, , drop = FALSE]
            wide <- tapply(tab$value, list(tab$name, tab$node1), function(v) v[1])
            wide <- wide[, labels, drop = FALSE]
            higher <- lower <- stats::setNames(integer(length(labels)), labels)
            for (i in seq_along(labels)) for (j in seq_along(labels)) {
                if (i >= j) next
                q <- stats::quantile(wide[, i] - wide[, j], c(0.025, 0.975), names = FALSE, na.rm = TRUE, type = 6)
                if (q[1] > 0) { higher[i] <- higher[i] + 1L; lower[j] <- lower[j] + 1L }
                if (q[2] < 0) { higher[j] <- higher[j] + 1L; lower[i] <- lower[i] + 1L }
            }
            rows[[m]] <- data.frame(item = labels, measure = m, higher = unname(higher),
                                    lower = unname(lower), stringsAsFactors = FALSE)
        }
        diff_tab <- do.call(rbind, rows)
        rownames(diff_tab) <- NULL

        if (nrow(edges) >= 2) {
            edge_tab$key <- paste(edge_tab$node1, edge_tab$node2, sep = "\r")
            wide <- tapply(edge_tab$value, list(edge_tab$name, edge_tab$key), function(v) v[1])
            keys <- ifelse(paste(edges$a, edges$b, sep = "\r") %in% colnames(wide),
                           paste(edges$a, edges$b, sep = "\r"), paste(edges$b, edges$a, sep = "\r"))
            keys <- keys[keys %in% colnames(wide)]
            differ <- 0L
            pairs <- 0L
            for (i in seq_along(keys)) for (j in seq_along(keys)) {
                if (i >= j) next
                pairs <- pairs + 1L
                q <- stats::quantile(wide[, keys[i]] - wide[, keys[j]], c(0.025, 0.975),
                                     names = FALSE, na.rm = TRUE, type = 6)
                if (q[1] > 0 || q[2] < 0) differ <- differ + 1L
            }
            edge_diff <- list(pairs = pairs, differ = differ)
        }
    }

    list(edges = edges, cases = cases, cs = cs, diff = diff_tab, edge_diff = edge_diff,
         iter = as.integer(iter), case_iter = as.integer(case_iter), seed = as.integer(seed))
}

# -----------------------------------------------------------------------------
# .el_net_nct()
#
# Input: d1, d2 - complete-case data frames of the two networks (same
#   columns); paired; iter - permutations; estimator - the network
#   estimator; edges, centrality - test every edge and node strength /
#   expected influence; adjust - p-value correction; seed; checkpoint.
# Output: .el_capture()-style list whose value has the same fields as
#   .el_nct(): strength (global strength of each network), S, S_p, M, M_p,
#   nw1, nw2, edges, centrality. The permutations run in blocks (seed +
#   block - 1) and the p values pool every block, with NCT's own formula
#   (count of permuted statistics at least as large as the observed + 1) /
#   (permutations + 1) and the correction applied once, over every edge or
#   every node and measure (van Borkulo et al., 2023).
# ES: Salida: lista como la de .el_capture() con los mismos campos que
#   .el_nct(). Las permutaciones van en bloques (semilla + bloque - 1) y los
#   valores p reúnen todos los bloques con la fórmula del propio NCT y la
#   corrección aplicada una vez, sobre todas las aristas o todos los nodos y
#   medidas.
# -----------------------------------------------------------------------------
.el_net_nct <- function(d1, d2, paired = FALSE, iter = 1000, estimator, edges = FALSE,
                        centrality = FALSE, adjust = "holm", seed = 2026,
                        checkpoint = function() NULL) {

    data1 <- as.data.frame(d1)
    data2 <- as.data.frame(d2)
    p <- ncol(data1)
    pairs <- utils::combn(p, 2, simplify = FALSE)
    measures <- c("strength", "expectedInfluence")

    perm <- list(S = numeric(0), M = numeric(0), E = NULL, C = NULL)
    first <- NULL
    warnings <- character(0)
    sizes <- .el_net_blocks(iter)
    for (k in seq_along(sizes)) {
        checkpoint()
        fit <- .el_capture(suppressMessages(.el_with_seed(seed + k - 1L,
            NetworkComparisonTest::NCT(
                data1, data2, it = as.integer(sizes[k]), paired = paired,
                test.edges = edges, edges = pairs,
                test.centrality = centrality, centrality = measures,
                p.adjust.methods = "none", progressbar = FALSE, verbose = FALSE,
                estimator = estimator))))
        warnings <- c(warnings, fit$warnings)
        if (is.null(fit$value)) {
            fit$warnings <- unique(warnings)
            return(fit)
        }
        r <- fit$value
        if (is.null(first)) first <- r
        perm$S <- c(perm$S, as.numeric(r$glstrinv.perm))
        perm$M <- c(perm$M, as.numeric(r$nwinv.perm))
        if (edges) perm$E <- rbind(perm$E, as.matrix(r$einv.perm))
        if (centrality) perm$C <- rbind(perm$C, as.matrix(r$diffcen.perm))
    }

    n_perm <- length(perm$M)
    pval <- function(perm_values, real) (sum(perm_values >= real) + 1) / (n_perm + 1)
    items <- colnames(data1)
    nw1 <- as.matrix(first$nw1)
    nw2 <- as.matrix(first$nw2)
    dimnames(nw1) <- dimnames(nw2) <- list(items, items)
    out <- list(
        strength = as.numeric(first$glstrinv.sep),
        S = as.numeric(first$glstrinv.real), S_p = pval(perm$S, as.numeric(first$glstrinv.real)),
        M = as.numeric(first$nwinv.real), M_p = pval(perm$M, as.numeric(first$nwinv.real)),
        nw1 = nw1, nw2 = nw2, edges = NULL, centrality = NULL, iter = n_perm)

    if (edges) {
        real <- abs(nw1 - nw2)
        a <- vapply(pairs, function(x) items[x[1]], "")
        b <- vapply(pairs, function(x) items[x[2]], "")
        real_e <- vapply(pairs, function(x) real[x[1], x[2]], numeric(1))
        p_raw <- vapply(seq_along(pairs), function(j) pval(perm$E[, j], real_e[j]), numeric(1))
        out$edges <- data.frame(a = a, b = b, p = stats::p.adjust(p_raw, method = adjust),
                                w1 = nw1[cbind(a, b)], w2 = nw2[cbind(a, b)],
                                stringsAsFactors = FALSE)
    }
    if (centrality) {
        real <- as.matrix(first$diffcen.real)
        real_v <- as.numeric(real)
        p_raw <- vapply(seq_along(real_v), function(j)
            (sum(abs(perm$C[, j]) >= abs(real_v[j])) + 1) / (n_perm + 1), numeric(1))
        p_adj <- stats::p.adjust(p_raw, method = adjust)
        out$centrality <- data.frame(
            item = rep(rownames(real), times = ncol(real)),
            measure = rep(colnames(real), each = nrow(real)),
            diff = real_v, p = p_adj, stringsAsFactors = FALSE)
    }

    list(value = out, error = NULL, warnings = unique(warnings))
}

# -----------------------------------------------------------------------------
# .el_net_common_layout()
#
# Input: networks - list of weight matrices over the same variables; layout
#   - the layout option.
# Output: node coordinates (matrix, one row per variable) computed on the
#   mean absolute network, so every group's network is drawn in the same
#   place and the plots can be compared edge by edge.
# ES: Salida: coordenadas de los nodos calculadas sobre la red media en
#   valor absoluto, para que la red de cada grupo se dibuje en el mismo lugar
#   y los gráficos se comparen arista por arista.
# -----------------------------------------------------------------------------
.el_net_common_layout <- function(networks, layout = "qgraph") {
    mean_net <- Reduce(`+`, lapply(networks, function(n) abs(as.matrix(n)))) / length(networks)
    coords <- .el_plot_layout(mean_net, layout)
    if (is.matrix(coords))
        return(coords)
    .el_with_seed(2026, tryCatch(sna::gplot.layout.fruchtermanreingold(mean_net, NULL),
                                 error = function(e) sna::gplot.layout.circle(mean_net, NULL)))
}

# -----------------------------------------------------------------------------
# .el_pkg_version()
#
# Input: pkg - a package name.
# Output: its version as text. jamovi loads the module's packages from the
#   module's own library, which utils::packageVersion() does not search, so
#   the version is read from the loaded namespace (loading it if needed).
# ES: Salida: su versión como texto. jamovi carga los paquetes del módulo
#   desde la biblioteca propia del módulo, que utils::packageVersion() no
#   busca, así que la versión se lee del espacio de nombres cargado
#   (cargándolo si hace falta).
# -----------------------------------------------------------------------------
.el_pkg_version <- function(pkg) {
    if (!isNamespaceLoaded(pkg))
        suppressWarnings(suppressMessages(requireNamespace(pkg, quietly = TRUE)))
    v <- tryCatch(getNamespaceVersion(pkg), error = function(e) NULL)
    if (is.null(v))
        v <- tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) NULL)
    # jamovi may load the module's own code under another name, so its
    # version falls back to the constant below instead of "?".
    # ES: jamovi puede cargar el código del módulo con otro nombre, así que
    # su versión recurre a la constante de abajo en lugar de "?".
    if (is.null(v) && identical(pkg, "EGAnetLab"))
        v <- .el_module_version
    if (is.null(v))
        v <- "?"
    unname(as.character(v))
}

# Version of EGAnetLab; a test keeps it equal to DESCRIPTION.
# ES: Versión de EGAnetLab; una prueba la mantiene igual a DESCRIPTION.
.el_module_version <- "1.1.0"
