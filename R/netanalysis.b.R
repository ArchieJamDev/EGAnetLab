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
# Network Analysis (psychological networks of variables).
# ES: Análisis de redes (redes psicológicas de variables).
#
# Estimates a Gaussian graphical model with the graphical lasso and EBIC
# (EGAnet::network.estimation, model = "glasso"), its centrality (strength,
# expected influence of one and two steps, bridge centrality), its accuracy
# and stability with bootnet (in blocks, with jamovi's checkpoint between
# blocks) and the Network Comparison Test between groups (in blocks of
# permutations).
# ES: Estima un modelo gráfico gaussiano con el lazo gráfico y el EBIC, su
# centralidad (fuerza, influencia esperada de uno y dos pasos, centralidad
# puente), su precisión y estabilidad con bootnet (en bloques, con el
# checkpoint de jamovi entre bloques) y el Network Comparison Test entre
# grupos (en bloques de permutaciones).
#
# Error policy (CODE_STYLE.md §19.1):
#   Category A - fewer than three variables, no data, empty or constant
#     variables, the network failing to estimate -> jmvcore::reject().
#   Category B - centrality, stability or the NCT failing -> the section
#     stays in place with a notice naming the reason; the rest is intact.
# ES: Política de errores:
#   Categoría A - menos de tres variables, sin datos, variables vacías o
#     constantes, red que no se puede estimar -> jmvcore::reject().
#   Categoría B - centralidad, estabilidad o NCT que fallan -> la sección
#     queda en su lugar con un aviso que dice por qué; el resto queda intacto.
#
# The order of the variables by centrality is never singled out ("most
# central") without the CS coefficient of Accuracy and stability, and the
# report never uses causal language for cross-sectional edges.
# ES: El orden de las variables por centralidad nunca se destaca ("las más
# centrales") sin el coeficiente CS, y el informe nunca usa lenguaje causal
# para aristas transversales.
# -----------------------------------------------------------------------------

netanalysisClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "netanalysisClass",
    inherit = netanalysisBase,
    private = list(

        # Lines of the key findings summary of this run.
        # ES: Líneas del resumen de hallazgos de esta ejecución.
        .key = NULL,
        .addKey = function(type, text) {
            if (!is.null(private$.key) && length(text) > 0)
                private$.key[[type]] <- c(private$.key[[type]], text)
        },

        # CS coefficients of this run (NULL without Accuracy and stability),
        # read by the centrality interpretation and the report.
        # ES: Coeficientes CS de esta ejecución, leídos por la interpretación
        # de la centralidad y el informe.
        .cs = NULL,

        # Reproducibility lines of the Network Comparison Test of this run,
        # built from the same settings the test used (NULL without it).
        # ES: Líneas de reproducibilidad del NCT de esta ejecución, hechas
        # con los mismos ajustes que usó la prueba (NULL sin ella).
        .nctRecord = NULL,

        # Comparisons of the Network Comparison Test that ran in this run,
        # with the correlation the test used; the report paragraph describes
        # only these (empty list when none ran).
        # ES: Comparaciones del NCT que se ejecutaron en esta ejecución, con
        # la correlación que usó la prueba; el párrafo del informe describe
        # solo estas (lista vacía si no se ejecutó ninguna).
        .nctDone = list(),
        .nctCorr = NULL,

        # ---------------------------------------------------------------------
        # Rows whose labels are known before anything is computed.
        # ES: Filas cuyas etiquetas se conocen antes de calcular nada.
        # ---------------------------------------------------------------------
        .init = function() {

            if (length(self$options$vars) == 0)
                return()

            txt <- function(section, key) .el_net_text(self, section, key)
            labels <- c(txt("net", "row_vars"), txt("net", "row_cases"), txt("net", "row_corr"),
                        txt("net", "row_estimator"), txt("net", "row_groups"))
            for (i in seq_along(labels))
                self$results$summary$addRow(rowKey = i, values = list(element = labels[i]))

            if (isTRUE(self$options$runStability)) {
                measures <- private$.measureLabels()
                if (identical(self$options$communities, "none"))
                    measures <- measures[1:3]
                for (i in seq_along(measures))
                    self$results$bnCS$addRow(rowKey = i, values = list(measure = measures[[i]]))
            }
        },

        .measureLabels = function() {
            txt <- function(key) .el_net_text(self, "bn", key)
            list(strength = txt("m_strength"), expectedInfluence = txt("m_ei"),
                 expectedInfluence2 = txt("m_ei2"), bridgeStrength = txt("m_bstrength"),
                 bridgeExpectedInfluence = txt("m_bei"))
        },

        .run = function() {

            txt <- function(section, key) .el_net_text(self, section, key)
            o <- self$options

            for (col in c("low", "high"))
                self$results$bnEdges$getColumn(col)$setSuperTitle(.("95% bootstrap interval"))

            # Nothing selected yet: the introduction only.
            # ES: Aún no hay nada seleccionado: solo la introducción.
            self$results$intro$setVisible(length(o$vars) == 0)
            if (length(o$vars) == 0) {
                self$results$intro$setContent(.el_html_block(NULL, txt("net", "intro")))
                return()
            }
            private$.key <- list(findings = character(0), uncertain = character(0), warnings = character(0))
            private$.cs <- NULL
            private$.nctRecord <- NULL
            private$.nctDone <- list()
            private$.nctCorr <- NULL

            prep <- private$.prepare(txt)
            gamma <- .el_net_gamma(o$gamma)
            estimator <- .el_net_estimator(o$corr, o$naData, gamma)
            fit <- .el_capture(estimator(prep$data))
            if (is.null(fit$value))
                jmvcore::reject(sprintf(txt("common", "estimation_failed"), fit$error))
            network <- fit$value
            items <- colnames(network)

            groups <- private$.groups(items, network, txt)
            notes <- c(private$.dataNotes(prep, txt), groups$notes)

            if (isTRUE(o$showChoicesGuide))
                private$.fillChoicesGuide(txt)
            private$.fillSummary(prep, gamma, groups, txt)
            stats <- private$.fillStats(prep, network)
            if (isTRUE(o$showGuides))
                self$results$summaryGuide$setContent(.el_html_block(NULL, .el_html_list(.el_net_help(self)$network$items), raw = TRUE))
            if (isTRUE(o$showEdgeTable))
                private$.fillEdgeTable(network, groups$groups, txt)
            private$.interpretNetwork(network, stats, txt)
            private$.setNetworkPlot(network, groups$groups, txt)

            warnings <- fit$warnings
            cen <- NULL
            if (isTRUE(o$runCentrality))
                cen <- private$.runCentrality(network, groups$groups, txt)
            if (isTRUE(o$runStability))
                warnings <- c(warnings, private$.runStability(prep, network, estimator, groups$groups, txt))
            if (isTRUE(o$runCentrality) && !is.null(cen))
                private$.interpretCentrality(cen, groups$groups, txt)
            if (isTRUE(o$runNCT))
                warnings <- c(warnings, private$.runNCT(prep, gamma, txt))

            if (isTRUE(o$showReport))
                private$.fillReport(prep, gamma, stats, groups, txt)

            private$.reportNotices(c(notes, private$.plainWarnings(unique(warnings), txt)), txt)
        },

        # ---------------------------------------------------------------------
        # Validation (Category A). Returns prep (see .el_prepare_items()).
        # ES: Validación (Categoría A). Devuelve prep.
        # ---------------------------------------------------------------------
        .prepare = function(txt) {
            prep <- .el_prepare_items(self$data, self$options$vars,
                                      na_data = self$options$naData, min_items = 3)
            if (!isTRUE(prep$ok)) {
                message <- txt("common", prep$reason)
                if (prep$reason %in% c("empty_item", "constant_item"))
                    message <- sprintf(message, paste(prep$constant, collapse = ", "))
                jmvcore::reject(message)
            }
            prep
        },

        # ---------------------------------------------------------------------
        # Node groups for bridge centrality, with the notes they need.
        # ES: Grupos de nodos para la centralidad puente, con sus notas.
        # ---------------------------------------------------------------------
        .groups = function(items, network, txt) {
            o <- self$options
            g <- .el_net_groups(items, o$communities, o$nodeGroups, network,
                                other_label = txt("net", "not_assigned"),
                                isolated_label = txt("net", "isolated"),
                                group_label = txt("net", "group_n"))
            notes <- character(0)
            if (is.null(g))
                return(list(groups = NULL, n = 0L, notes = notes))
            if (identical(o$communities, "declared")) {
                # Variables dragged into a group but not into Variables are
                # not analyzed; the notice names them.
                # ES: Las variables arrastradas a un grupo pero no a Variables
                # no se analizan; el aviso las nombra.
                if (length(g$unknown) > 0)
                    notes <- c(notes, sprintf(txt("net", "group_unknown"), paste(g$unknown, collapse = ", ")))
                if (length(g$unassigned) == length(items)) {
                    notes <- c(notes, txt("net", if (length(g$unknown) > 0) "group_none_vars" else "group_none"))
                    return(list(groups = NULL, n = 0L, notes = notes))
                }
                if (length(g$unassigned) > 0)
                    notes <- c(notes, sprintf(txt("net", "group_unassigned"), paste(g$unassigned, collapse = ", ")))
                if (length(g$repeated) > 0)
                    notes <- c(notes, sprintf(txt("net", "group_repeated"), paste(g$repeated, collapse = ", ")))
            }
            if (g$n < 2)
                notes <- c(notes, txt("net", "group_one"))
            list(groups = g$groups, n = g$n, notes = notes)
        },

        # ---------------------------------------------------------------------
        # Notes on the data: binary variables and few cases per variable.
        # ES: Notas sobre los datos: variables binarias y pocos casos por
        # variable.
        # ---------------------------------------------------------------------
        .dataNotes = function(prep, txt) {
            notes <- character(0)
            categories <- vapply(prep$data, function(x) length(unique(x[!is.na(x)])), numeric(1))
            binary <- names(categories)[categories == 2]
            if (length(binary) > 0) {
                # The tetrachoric sentence applies only to the automatic
                # correlation.
                # ES: La frase de las tetracóricas solo vale para la
                # correlación automática.
                key <- if (identical(self$options$corr, "auto")) "binary" else "binary_other"
                notes <- c(notes, sprintf(txt("net", key), paste(binary, collapse = ", ")))
                private$.addKey("warnings", txt("key", "binary"))
            }
            p <- ncol(prep$data)
            n <- nrow(prep$data)
            if (n < 10 * p) {
                notes <- c(notes, sprintf(txt("net", "ratio"), as.integer(n), as.integer(p),
                                          as.integer(p * (p - 1) / 2)))
                private$.addKey("uncertain", txt("key", "ratio"))
            }
            notes
        },

        # ---------------------------------------------------------------------
        # About your choices: one paragraph per estimation decision.
        # ES: Acerca de sus elecciones: un párrafo por decisión de estimación.
        # ---------------------------------------------------------------------
        .fillChoicesGuide = function(txt) {
            o <- self$options
            base <- .el_estimation_choice_labels(self)
            labels <- list(
                corr = base$corr[c("auto", "pearson", "spearman")],
                naData = base$naData,
                gamma = list(g50 = "0.50", g25 = "0.25", g0 = "0"),
                communities = list(none = .("None"), declared = .("Declared node groups"),
                                   detect = .("Detected (Walktrap)")))
            bodies <- list(
                gamma_g50 = txt("choices", "gamma_g50"), gamma_g25 = txt("choices", "gamma_g25"),
                gamma_g0 = txt("choices", "gamma_g0"),
                communities_none = txt("choices", "communities_none"),
                communities_declared = txt("choices", "communities_declared"),
                communities_detect = txt("choices", "communities_detect"))
            extra <- character(0)
            if (isTRUE(o$runStability))
                extra <- sprintf(txt("choices", "stability"), as.integer(o$bnIter),
                                 as.integer(o$bnCaseIter), as.integer(o$bnSeed), .el_net_block())
            # The headings of gamma and communities are read from this
            # file's texts; .el_choices_guide() looks them up in texts.R, so
            # the guide is built with headings passed in the labels.
            # ES: Los encabezados de gamma y grupos se leen de los textos de
            # este archivo.
            html <- .el_choices_guide(self, o, labels[c("corr", "naData")], bodies = list())
            p_style <- "margin: 0.15em 0 0.65em 0; line-height: 1.40;"
            for (opt in c("gamma", "communities")) {
                value <- as.character(o[[opt]])
                heading <- paste0(txt("choices", paste0("h_", opt)), ": ", labels[[opt]][[value]], ".")
                html <- paste0(html, "\n<p style=\"", p_style, "\"><strong>", .el_html_escape(heading),
                               "</strong> ", .el_html_escape(bodies[[paste0(opt, "_", value)]]), "</p>")
            }
            for (paragraph in extra)
                html <- paste0(html, "\n<p style=\"", p_style, "\">", .el_html_escape(paragraph), "</p>")
            self$results$choicesGuide$setContent(html)
        },

        # ---------------------------------------------------------------------
        # Data and estimation table.
        # ES: Tabla de datos y estimación.
        # ---------------------------------------------------------------------
        .fillSummary = function(prep, gamma, groups, txt) {
            o <- self$options
            corr <- .el_estimation_choice_labels(self)$corr[[o$corr]]
            groups_value <- if (is.null(groups$groups)) txt("net", "groups_none")
                else jmvcore::format(txt("net", if (identical(o$communities, "detect")) "groups_detected" else "groups_declared"),
                                     n = as.character(groups$n))
            values <- c(
                as.character(ncol(prep$data)),
                jmvcore::format(txt("net", "cases_value"), used = as.character(nrow(prep$data)),
                                method = .el_choice_label(self, o$naData),
                                complete = as.character(prep$n_complete)),
                corr,
                jmvcore::format(txt("net", "estimator_value"), gamma = formatC(gamma, format = "f", digits = 2)),
                groups_value)
            table <- self$results$summary
            for (i in seq_along(values))
                table$setRow(rowNo = i, values = list(value = values[i]))
        },

        # ---------------------------------------------------------------------
        # Network table in numbers. Returns the statistics.
        # ES: Tabla de la red en números. Devuelve las estadísticas.
        # ---------------------------------------------------------------------
        .fillStats = function(prep, network) {
            upper <- network[upper.tri(network)]
            p <- ncol(network)
            stats <- list(nodes = p, n = nrow(prep$data), edges = sum(upper != 0),
                          possible = p * (p - 1) / 2)
            stats$density <- stats$edges / stats$possible
            stats$strength <- sum(abs(upper))
            stats$meanWeight <- if (stats$edges > 0) mean(abs(upper[upper != 0])) else NA_real_
            self$results$netStats$setRow(rowNo = 1, values = .el_blank_na(list(
                nodes = as.integer(stats$nodes), n = as.integer(stats$n),
                edges = as.integer(stats$edges), possible = as.integer(stats$possible),
                density = stats$density, strength = stats$strength,
                meanWeight = .el_clean_num(stats$meanWeight))))
            if (stats$edges == 0)
                self$results$netStats$setNote("empty", .el_net_text(self, "net", "edges_none"))
            stats
        },

        # ---------------------------------------------------------------------
        # Table of edges, strongest first.
        # ES: Tabla de aristas, de la más fuerte a la más débil.
        # ---------------------------------------------------------------------
        .fillEdgeTable = function(network, groups, txt) {
            table <- self$results$edgeTable
            wc <- if (is.null(groups)) stats::setNames(rep(NA_character_, ncol(network)), colnames(network)) else groups
            edges <- .el_edge_list(network, wc)
            if (nrow(edges) == 0) {
                .el_add_row(table, 1, list(item1 = txt("net", "edges_none"), item2 = "", weight = NA, relation = ""))
                return()
            }
            for (i in seq_len(nrow(edges)))
                .el_add_row(table, i, list(
                    item1 = edges$a[i], item2 = edges$b[i], weight = edges$w[i],
                    relation = if (is.na(edges$same[i])) "" else if (edges$same[i])
                        sprintf(txt("net", "within"), edges$da[i]) else
                        sprintf(txt("net", "between"), edges$da[i], edges$db[i])))
            table$setNote("weights", txt("net", "edges_note"))
        },

        # ---------------------------------------------------------------------
        # Interpretation of the estimated network.
        # ES: Interpretación de la red estimada.
        # ---------------------------------------------------------------------
        .interpretNetwork = function(network, stats, txt) {
            paragraphs <- character(0)
            if (stats$edges == 0) {
                paragraphs <- c(paragraphs, txt("net", "interp_empty"))
                private$.addKey("warnings", txt("key", "network_empty"))
            } else {
                paragraphs <- c(paragraphs, sprintf(txt("net", "interp_edges"), as.integer(stats$edges),
                    as.integer(stats$possible), .el_fmt_num(stats$density, 2), .el_fmt_num(stats$strength, 2)))
                edges <- .el_edge_list(network, stats::setNames(rep(NA_character_, ncol(network)), colnames(network)))
                top <- utils::head(edges, 3)
                paragraphs <- c(paragraphs, sprintf(txt("net", "interp_strongest"),
                    paste(sprintf("%s – %s (%s)", top$a, top$b, .el_fmt_num_vec(top$w, 2)), collapse = "; ")))
                neg <- sum(edges$w < 0)
                if (neg > 0)
                    paragraphs <- c(paragraphs, sprintf(txt("net", "interp_negative"), as.integer(neg)))
                private$.addKey("findings", sprintf(txt("key", "network"), as.integer(stats$edges),
                    as.integer(stats$possible), .el_fmt_num(stats$density, 2)))
            }
            # Fixed sentences (the same for every result) follow Reading guides.
            # ES: Las oraciones fijas (iguales para todo resultado) siguen a
            # Reading guides.
            if (isTRUE(self$options$showGuides)) {
                paragraphs <- c(paragraphs, txt("net", "interp_causal"))
                if (!isTRUE(self$options$runStability))
                    paragraphs <- c(paragraphs, txt("net", "interp_next"))
            }
            self$results$interpretation$setContent(.el_html_block(NULL, paragraphs))
        },

        # ---------------------------------------------------------------------
        # Network plot state: the network and the group of each node. Without
        # groups the nodes share one color and the legend is hidden.
        # ES: Estado del gráfico de red: la red y el grupo de cada nodo. Sin
        # grupos los nodos comparten un color y la leyenda se oculta.
        # ---------------------------------------------------------------------
        .setNetworkPlot = function(network, groups, txt) {
            if (!isTRUE(self$options$showNetworkPlot))
                return()
            wc <- if (is.null(groups)) stats::setNames(rep(txt("net", "row_vars"), ncol(network)), colnames(network))
                  else groups
            self$results$networkPlot$setState(list(network = network, wc = wc, legend = !is.null(groups)))
        },

        # ---------------------------------------------------------------------
        # Centrality table and plot. Returns the centrality (or NULL).
        # ES: Tabla y gráfico de centralidad. Devuelve la centralidad (o NULL).
        # ---------------------------------------------------------------------
        .runCentrality = function(network, groups, txt) {
            heading <- .("Centrality")
            guides <- isTRUE(self$options$showGuides)
            help <- .el_net_help(self)$centrality
            intro <- if (guides) help$text else character(0)
            if (sum(network[upper.tri(network)] != 0) == 0) {
                self$results$cenGuide$setContent(.el_html_block(heading, intro))
                .el_notice(self, "cenTable", txt("cen", "empty"), error = FALSE, before = TRUE)
                self$results$cenInterpretation$setContent(.el_html_block(NULL, txt("cen", "empty")))
                return(NULL)
            }
            z <- isTRUE(self$options$cenStandardize)
            fit <- .el_capture(.el_net_centrality(network, groups = groups, standardize = z))
            if (is.null(fit$value)) {
                .el_notice(self, "cenTable", sprintf(txt("cen", "failed"), fit$error), before = TRUE)
                return(NULL)
            }
            cen <- fit$value
            guide <- c(help$items, txt("cen", if (z) "guide_z" else "guide_raw"))
            self$results$cenGuide$setContent(paste0(
                .el_html_block(heading, intro),
                if (guides) .el_html_block(NULL, .el_html_list(guide), raw = TRUE) else ""))

            bridge <- !is.null(groups) && length(unique(groups)) >= 2
            table <- self$results$cenTable
            for (i in seq_len(nrow(cen))) {
                values <- list(strength = .el_clean_num(cen$strength[i]), ei = .el_clean_num(cen$ei[i]),
                               ei2 = .el_clean_num(cen$ei2[i]))
                if (!is.null(groups)) {
                    values$group <- groups[[cen$item[i]]]
                    values$bstrength <- .el_clean_num(cen$bstrength[i])
                    values$bei <- .el_clean_num(cen$bei[i])
                }
                table$setRow(rowKey = cen$item[i], values = .el_blank_na(values))
            }
            table$setNote("values", txt("cen", if (z) "guide_z" else "guide_raw"))
            if (!is.null(groups) && !bridge)
                table$setNote("bridge", txt("cen", "bridge_none"))

            if (isTRUE(self$options$showCenPlot)) {
                labels <- private$.measureLabels()
                cols <- c(strength = "strength", ei = "expectedInfluence", ei2 = "expectedInfluence2")
                if (bridge)
                    cols <- c(cols, bstrength = "bridgeStrength", bei = "bridgeExpectedInfluence")
                group_of <- if (is.null(groups)) rep(txt("net", "row_vars"), nrow(cen)) else unname(groups[cen$item])
                long <- do.call(rbind, lapply(names(cols), function(m) data.frame(
                    item = cen$item, group = group_of, measure = labels[[cols[[m]]]],
                    value = cen[[m]], stringsAsFactors = FALSE)))
                self$results$cenPlot$setSize(if (bridge) 860 else 640, max(300, 22 * nrow(cen) + 90))
                self$results$cenPlot$setState(list(
                    data = long, measures = unname(unlist(labels[cols])), legend = !is.null(groups),
                    labels = list(x = if (z) .("z value") else .("Value"), group = .("Group"))))
            }
            attr(cen, "raw")
        },

        # ---------------------------------------------------------------------
        # Centrality interpretation, after stability: the order is singled
        # out only with a CS of .25 or more.
        # ES: Interpretación de la centralidad, después de la estabilidad: el
        # orden solo se destaca con un CS de .25 o más.
        # ---------------------------------------------------------------------
        .interpretCentrality = function(raw, groups, txt) {
            paragraphs <- character(0)
            labels <- private$.measureLabels()
            top_of <- function(col) {
                ord <- order(-raw[[col]])
                paste(raw$item[ord][seq_len(min(3, nrow(raw)))], collapse = ", ")
            }
            cs <- private$.cs
            if (is.null(cs)) {
                paragraphs <- c(paragraphs, txt("cen", "no_order"))
                private$.addKey("uncertain", txt("key", "cen_no_cs"))
            } else {
                for (m in c("strength", "expectedInfluence")) {
                    col <- if (m == "strength") "strength" else "ei"
                    value <- .el_clean_num(cs[[m]])
                    name <- tolower(labels[[m]])
                    if (is.na(value) || value < 0.25) {
                        paragraphs <- c(paragraphs, sprintf(txt("cen", "order_bad"), name, .el_fmt_num(value, 2)))
                    } else {
                        paragraphs <- c(paragraphs, sprintf(txt("cen", if (value >= 0.5) "order_good" else "order_mid"),
                                                            name, top_of(col), .el_fmt_num(value, 2)))
                        private$.addKey("findings", sprintf(txt("key", "cen_top"), name, top_of(col)))
                    }
                }
            }
            neg <- raw$item[raw$ei < raw$strength - 1e-10]
            paragraphs <- c(paragraphs, if (length(neg) == 0) txt("cen", "ei_same")
                            else sprintf(txt("cen", "ei_diff"), length(neg), paste(neg, collapse = ", ")))
            if (!is.null(groups) && length(unique(groups)) >= 2 && any(!is.na(raw$bstrength))) {
                value <- if (is.null(cs)) NA_real_ else .el_clean_num(cs[["bridgeStrength"]])
                if (!is.na(value) && value >= 0.25)
                    paragraphs <- c(paragraphs, sprintf(txt("cen", "bridge_top"), top_of("bstrength")))
            }
            self$results$cenInterpretation$setContent(.el_html_block(NULL, paragraphs))
        },

        # ---------------------------------------------------------------------
        # Accuracy and stability with bootnet, cached in bnStatus.
        # ES: Precisión y estabilidad con bootnet, en caché en bnStatus.
        # ---------------------------------------------------------------------
        .runStability = function(prep, network, estimator, groups, txt) {
            o <- self$options
            etxt <- function(section, key) .el_text(self, section, key)
            heading <- .("Accuracy and stability")
            intro <- if (isTRUE(o$showGuides)) .el_net_help(self)$stability$text else character(0)
            if (sum(network[upper.tri(network)] != 0) == 0) {
                self$results$bnStatus$setContent(.el_html_block(heading, intro))
                .el_notice(self, "bnStatus", txt("bn", "empty"), error = FALSE)
                return(character(0))
            }

            cache <- self$results$bnStatus$state
            if (is.null(cache)) {
                private$.checkpoint()
                fit <- .el_capture(.el_net_bootnet(
                    prep$data, estimator, iter = o$bnIter, case_iter = o$bnCaseIter,
                    seed = o$bnSeed, groups = groups, diff = isTRUE(o$diffTest),
                    checkpoint = function() private$.checkpoint()))
                if (is.null(fit$value)) {
                    self$results$bnStatus$setContent(.el_html_block(heading, intro))
                    .el_notice(self, "bnStatus", sprintf(txt("bn", "failed"), fit$error))
                    return(fit$warnings)
                }
                cache <- fit$value
                cache$warnings <- fit$warnings
                self$results$bnStatus$setState(cache)
            }
            private$.cs <- cache$cs

            self$results$bnStatus$setContent(paste0(
                .el_html_block(heading, c(intro, sprintf(txt("bn", "done"), cache$iter, cache$case_iter, cache$seed))),
                if (isTRUE(o$showGuides)) .el_html_block(NULL, .el_html_list(.el_net_help(self)$stability$items), raw = TRUE) else ""))

            labels <- private$.measureLabels()
            paragraphs <- private$.fillCS(cache$cs, labels, etxt, txt)
            paragraphs <- c(paragraphs, private$.fillBootEdges(cache$edges, etxt))
            if (isTRUE(o$diffTest))
                paragraphs <- c(paragraphs, private$.fillDiff(cache, labels, txt))
            if (isTRUE(o$showGuides))
                paragraphs <- c(paragraphs, txt("bn", "interp_next"))
            self$results$bnInterpretation$setContent(.el_html_block(NULL, paragraphs))
            private$.setStabilityPlots(cache, labels)

            cache$warnings
        },

        .fillCS = function(cs, labels, etxt, txt) {
            table <- self$results$bnCS
            paragraphs <- character(0)
            k <- 0
            for (m in names(cs)) {
                k <- k + 1
                value <- .el_clean_num(cs[[m]])
                reading <- if (is.na(value)) .("Not computable")
                           else if (value >= 0.5) etxt("bn", "cs_good")
                           else if (value >= 0.25) etxt("bn", "cs_mid") else etxt("bn", "cs_bad")
                .el_add_row(table, k, list(measure = labels[[m]], cs = value, reading = reading))
                if (!is.na(value)) {
                    # A CS below .25 changes the reading, so it is a warning.
                    # ES: Un CS menor de .25 cambia la lectura: es una advertencia.
                    if (value < 0.25)
                        private$.addKey("warnings", sprintf(txt("key", "cs_bad_line"), tolower(labels[[m]]), .el_fmt_num(value, 2)))
                    else
                        private$.addKey(if (value >= 0.5) "findings" else "uncertain",
                                        sprintf(txt("key", "cs_line"), tolower(labels[[m]]), .el_fmt_num(value, 2)))
                    if (m %in% c("strength", "expectedInfluence")) {
                        key <- if (value >= 0.5) "interp_cs_good" else if (value >= 0.25) "interp_cs_mid" else "interp_cs_bad"
                        args <- list(txt("bn", key), tolower(labels[[m]]), .el_fmt_num(value, 2))
                        if (key == "interp_cs_good") args <- c(args, paste0(round(100 * value), "%"))
                        paragraphs <- c(paragraphs, do.call(sprintf, args))
                    }
                }
            }
            # Bridge rows laid out in .init() but not computed (fewer than
            # two groups) say so.
            # ES: Las filas puente preparadas en .init() pero no calculadas
            # (menos de dos grupos) lo dicen.
            while (k < length(table$rowKeys)) {
                k <- k + 1
                table$setRow(rowNo = k, values = list(cs = NA, reading = .("Not computable")))
                table$setNote("bridge", txt("cen", "bridge_none"))
            }
            table$setNote("cs", etxt("bn", "cs_note"))
            paragraphs
        },

        .fillBootEdges = function(edges, etxt) {
            table <- self$results$bnEdges
            for (i in seq_len(nrow(edges)))
                .el_add_row(table, i, list(
                    edge = paste0(edges$a[i], " – ", edges$b[i]),
                    weight = .el_clean_num(edges$weight[i]),
                    low = .el_clean_num(edges$low[i]), high = .el_clean_num(edges$high[i]),
                    nonzero = .el_clean_num(edges$nonzero[i])))
            table$setNote("edges", etxt("bn", "edges_note"))
            if (nrow(edges) == 0)
                return(character(0))
            stable <- sum(edges$nonzero >= 0.9, na.rm = TRUE)
            zero <- sum(edges$low <= 0 & edges$high >= 0, na.rm = TRUE)
            c(sprintf(etxt("bn", "interp_edges"), stable, nrow(edges), zero),
              sprintf(etxt("bn", "interp_width"), .el_fmt_num(mean(edges$high - edges$low, na.rm = TRUE), 2)))
        },

        .fillDiff = function(cache, labels, txt) {
            paragraphs <- character(0)
            d <- cache$diff
            if (!is.null(d)) {
                table <- self$results$bnDiff
                for (i in seq_len(nrow(d)))
                    .el_add_row(table, i, list(item = d$item[i], measure = labels[[d$measure[i]]],
                                               higher = as.integer(d$higher[i]), lower = as.integer(d$lower[i])))
                table$setNote("diff", txt("bn", "diff_note"))
                s <- d[d$measure == "strength", , drop = FALSE]
                p <- nrow(s)
                paragraphs <- c(paragraphs, sprintf(txt("bn", "interp_diff"), as.integer(sum(s$higher)),
                                                    as.integer(p * (p - 1) / 2)))
            }
            if (!is.null(cache$edge_diff))
                paragraphs <- c(paragraphs, sprintf(txt("bn", "interp_edge_diff"),
                                                    as.integer(cache$edge_diff$pairs), as.integer(cache$edge_diff$differ)))
            paragraphs
        },

        .setStabilityPlots = function(cache, labels) {
            o <- self$options
            edges <- cache$edges
            if (isTRUE(o$showEdgeCIPlot) && nrow(edges) > 0) {
                self$results$bnEdgePlot$setSize(600, max(300, 16 * nrow(edges) + 110))
                self$results$bnEdgePlot$setState(list(
                    edges = edges, labels = list(x = .("Edge weight (95% bootstrap interval)"))))
            }
            if (isTRUE(o$showCasePlot)) {
                cases <- cache$cases
                cases$measure <- unname(unlist(labels[cases$measure]))
                n_measures <- length(unique(cases$measure))
                self$results$bnCasePlot$setSize(600, 160 * ceiling(n_measures / 2) + 120)
                self$results$bnCasePlot$setState(list(
                    cases = cases,
                    labels = list(x = .("Cases dropped"),
                                  y = .("Correlation with the original order"),
                                  note = .("Line: mean correlation. Band: 95% of the samples. Dashed line: .70."))))
            }
        },

        # ---------------------------------------------------------------------
        # Network Comparison Test: groups, comparisons, tables, plots.
        # ES: Network Comparison Test: grupos, comparaciones, tablas,
        # gráficos.
        # ---------------------------------------------------------------------
        .ncGroups = function(prep, txt) {
            o <- self$options
            etxt <- function(section, key) .el_text(self, section, key)
            items <- names(prep$data)
            sizes <- self$results$groupSizes
            notes <- character(0)
            g <- NULL
            dropped_sizes <- integer(0)
            if (length(o$group) == 1 && nzchar(o$group)) {
                g <- .el_group_vector(self$data, rownames(prep$data), o$group)
                order_counts <- function(x) table(factor(x[!is.na(x)], levels = unique(x[!is.na(x)])))
                counts <- order_counts(g)
                # Cases with no group are counted before the small groups
                # are left out, so neither count includes the other.
                # ES: Los casos sin grupo se cuentan antes de excluir los
                # grupos pequeños, para que ningún recuento incluya al otro.
                missing <- sum(is.na(g))
                dropped <- .el_small_groups(counts, function(key) etxt("groups", key))
                dropped_sizes <- dropped$sizes
                notes <- c(notes, dropped$notes)
                g[g %in% dropped$small] <- NA
                if (missing > 0)
                    notes <- c(notes, sprintf(etxt("groups", "missing_group"), missing))
                if (length(dropped$small) > 0 || missing > 0)
                    private$.addKey("warnings", sprintf(txt("key", "groups_left_out"),
                                                        as.integer(missing + sum(dropped$sizes))))
                counts <- order_counts(g)
                .el_group_flow(sizes, counts, dropped, missing, length(g), function(key) etxt("groups", key))
                if (length(counts) < 2) {
                    notes <- c(notes, etxt("groups", "need_two"))
                    g <- NULL
                } else if (length(counts) > 2) {
                    notes <- c(notes, sprintf(etxt("groups", "pairwise"), length(counts)))
                }
            }
            d2 <- NULL
            paired <- as.character(unlist(o$pairedVars))
            if (length(paired) > 0) {
                if (length(paired) != length(items)) {
                    notes <- c(notes, sprintf(txt("nct", "paired_count"), length(paired), length(items)))
                } else {
                    index <- match(rownames(prep$data), rownames(self$data))
                    d2 <- as.data.frame(lapply(paired, function(v) jmvcore::toNumeric(self$data[[v]][index])))
                    names(d2) <- items
                    rownames(d2) <- rownames(prep$data)
                    both <- stats::complete.cases(prep$data) & stats::complete.cases(d2)
                    .el_add_row(sizes, sizes$rowCount + 1, list(group = .("Same people, both measurements"),
                                                                 n = as.integer(sum(both))))
                }
            }
            list(g = g, d2 = d2, notes = notes, dropped = dropped_sizes)
        },

        .ncComparisons = function(prep, g, d2) {
            comps <- list()
            items <- names(prep$data)
            if (!is.null(g)) {
                levels <- unique(g[!is.na(g)])
                for (pr in utils::combn(levels, 2, simplify = FALSE)) {
                    a <- prep$data[!is.na(g) & g == pr[1], items, drop = FALSE]
                    b <- prep$data[!is.na(g) & g == pr[2], items, drop = FALSE]
                    comps[[length(comps) + 1]] <- list(
                        label = jmvcore::format(.("{a} vs. {b}"), a = pr[1], b = pr[2]), names = pr,
                        d1 = a[stats::complete.cases(a), , drop = FALSE],
                        d2 = b[stats::complete.cases(b), , drop = FALSE], paired = FALSE)
                }
            }
            if (!is.null(d2)) {
                a <- prep$data[, items, drop = FALSE]
                both <- stats::complete.cases(a) & stats::complete.cases(d2)
                comps[[length(comps) + 1]] <- list(label = .("Measurement 1 vs. 2"),
                    names = c(.("Measurement 1"), .("Measurement 2")),
                    d1 = a[both, , drop = FALSE], d2 = d2[both, , drop = FALSE], paired = TRUE)
            }
            comps
        },

        .runNCT = function(prep, gamma, txt) {
            o <- self$options
            etxt <- function(section, key) .el_text(self, section, key)
            heading <- .("Network Comparison Test")
            global <- self$results$nctGlobal
            edge_table <- self$results$nctEdgeTable
            cen_table <- self$results$nctCentralityTable
            for (t in list(global, edge_table, cen_table)) t$deleteRows()
            self$results$groupSizes$deleteRows()

            gr <- private$.ncGroups(prep, txt)
            gamma_text <- formatC(gamma, format = "f", digits = 2)
            # Fixed introduction with Reading guides; the description of the
            # chosen estimator and permutations with About your choices.
            # ES: Introducción fija con Reading guides; la descripción del
            # estimador y las permutaciones elegidas con About your choices.
            help <- .el_net_help(self)$nct
            status <- c(if (isTRUE(o$showGuides)) help$text,
                        if (isTRUE(o$showChoicesGuide)) c(
                            jmvcore::format(txt("nct", if (identical(o$nctCorr, "same")) "estimator_same" else "estimator_pearson"),
                                            gamma = gamma_text),
                            sprintf(txt("nct", "blocks"), as.integer(o$nctIter), as.integer(o$groupSeed), .el_net_block())),
                        gr$notes)
            comps <- private$.ncComparisons(prep, gr$g, gr$d2)
            if (length(comps) == 0) {
                # The empty tables stay in place; a notice says why.
                # ES: Las tablas vacías siguen en su sitio; un aviso dice por qué.
                self$results$nctStatus$setContent(.el_html_block(heading, c(status, txt("nct", "nothing"))))
                return(c(gr$notes, txt("nct", "nothing")))
            }
            if (anyNA(prep$data))
                status <- c(status, txt("nct", "complete_cases"))
            self$results$nctStatus$setContent(paste0(
                .el_html_block(heading, status),
                if (isTRUE(o$showGuides)) .el_html_block(NULL, .el_html_list(help$items), raw = TRUE) else ""))

            corr <- if (identical(o$nctCorr, "same")) o$corr else "pearson"
            estimator <- .el_net_estimator(corr, "pairwise", gamma)
            done <- list()
            cache <- self$results$nctStatus$state
            if (is.null(cache)) cache <- list()
            warnings <- character(0)
            paragraphs <- character(0)
            k <- 0; ke <- 0; kc <- 0
            networks <- list()
            for (ci in seq_along(comps)) {
                cmp <- comps[[ci]]
                key <- paste0("c", ci)
                fit <- cache[[key]]
                if (is.null(fit)) {
                    private$.checkpoint()
                    fit <- .el_net_nct(cmp$d1, cmp$d2, paired = cmp$paired, iter = o$nctIter,
                                       estimator = estimator, edges = isTRUE(o$nctEdges),
                                       centrality = isTRUE(o$nctCentrality), adjust = o$nctAdjust,
                                       seed = o$groupSeed, checkpoint = function() private$.checkpoint())
                    cache[[key]] <- fit
                    self$results$nctStatus$setState(cache)
                }
                if (is.null(fit$value)) {
                    # A variable with no variation in a permutation shows up
                    # as R's "missing value where TRUE/FALSE needed" error or
                    # a "standard deviation is zero" warning; only then is
                    # that cause explained. Any other failure shows its error.
                    # ES: Una variable sin variación en una permutación aparece
                    # como el error "missing value where TRUE/FALSE needed" de
                    # R o el aviso "standard deviation is zero"; solo entonces
                    # se explica esa causa. Cualquier otro fallo muestra su error.
                    no_variation <- any(grepl("missing value where|standard deviation is zero",
                                              c(fit$error, fit$warnings)))
                    paragraphs <- c(paragraphs, if (no_variation) sprintf(txt("nct", "failed"), cmp$label)
                                    else sprintf(txt("nct", "failed_other"), cmp$label, fit$error))
                    next
                }
                done[[length(done) + 1]] <- cmp
                warnings <- c(warnings, fit$warnings)
                v <- fit$value
                networks[[cmp$names[1]]] <- v$nw1
                networks[[cmp$names[2]]] <- v$nw2
                counts <- private$.fillNCT(cmp, v, global, edge_table, cen_table, k, ke, kc, txt)
                k <- counts$k; ke <- counts$ke; kc <- counts$kc
                paragraphs <- c(paragraphs, private$.interpretNCT(cmp, v, counts, txt))
            }
            # With no edge left after the correction, the table stays empty
            # and a note says why (a row of blank number cells shows NaN).
            # ES: Si ninguna arista queda tras la corrección, la tabla queda
            # vacía y una nota dice por qué (una fila de celdas numéricas en
            # blanco se ve como NaN).
            # Only when at least one comparison ran: if every one failed,
            # nothing was tested and an empty table is not a null result.
            # ES: Solo si se ejecutó al menos una comparación: si todas
            # fallaron, no se probó nada y la tabla vacía no es un resultado
            # nulo.
            if (isTRUE(o$nctEdges) && length(done) > 0 && ke == 0)
                edge_table$setNote("none", .el_nct_edges_note(function(k) etxt("nct", k), o$nctAdjust,
                    vapply(done, function(cmp) cmp$label, ""), length(comps)))
            if (length(comps) == 1) {
                for (t in list(global, edge_table, cen_table)) t$getColumn("pair")$setVisible(FALSE)
                global$getColumn("value1")$setTitle(comps[[1]]$names[1])
                global$getColumn("value2")$setTitle(comps[[1]]$names[2])
                edge_table$getColumn("w1")$setTitle(sprintf(.("Weight, %s"), comps[[1]]$names[1]))
                edge_table$getColumn("w2")$setTitle(sprintf(.("Weight, %s"), comps[[1]]$names[2]))
            }
            # The record and the report paragraph describe only the
            # comparisons that ran.
            # ES: El registro y el párrafo del informe describen solo las
            # comparaciones que se ejecutaron.
            if (length(done) > 0) {
                private$.nctDone <- done
                private$.nctCorr <- corr
                private$.nctRecord <- private$.nctRecordLines(done, corr, gamma, gr$dropped)
            }
            global$setNote("M", etxt("nct", "note_table"))
            if (isTRUE(o$showGuides))
                paragraphs <- c(paragraphs, txt("nct", "interp_next"))
            self$results$nctInterpretation$setContent(.el_html_block(NULL, paragraphs))
            private$.setGroupPlots(networks, txt)
            unique(warnings)
        },

        # Runnable R code for the NCT, from the settings the test used: the
        # estimator (correlation, missing values, gamma), the data of each
        # comparison, the groups left out, permutations, seed and correction.
        # ES: Código R ejecutable para el NCT, con los ajustes que usó la
        # prueba: el estimador, los datos de cada comparación, los grupos
        # excluidos, permutaciones, semilla y corrección.
        .nctRecordLines = function(comps, corr, gamma, dropped) {
            o <- self$options
            q <- function(x) deparse(as.character(x))
            iter <- as.integer(o$nctIter)
            seed <- as.integer(o$groupSeed)
            lines <- c("",
                "# Network Comparison Test (complete cases only: na.omit / complete.cases below)",
                sprintf("est_nct <- function(x, ...) EGAnet::network.estimation(x, corr = %s, na.data = \"pairwise\", model = \"glasso\", gamma = %s)",
                        q(corr), format(gamma)))
            if (length(o$group) == 1 && nzchar(o$group))
                lines <- c(lines, sprintf("grp <- as.character(data[[%s]])", q(o$group)))
            if (length(dropped) > 0)
                lines <- c(lines, sprintf("# Groups left out (fewer than 10 cases): %s",
                    paste(sprintf("%s (n = %d)", names(dropped), as.integer(dropped)), collapse = ", ")))
            call <- function(a, b, paired) sprintf(
                "NetworkComparisonTest::NCT(%s, %s, it = %d, paired = %s, test.edges = %s, edges = \"all\", test.centrality = %s, centrality = c(\"strength\", \"expectedInfluence\"), p.adjust.methods = \"none\", estimator = est_nct)",
                a, b, iter, if (paired) "TRUE" else "FALSE", if (isTRUE(o$nctEdges)) "TRUE" else "FALSE",
                if (isTRUE(o$nctCentrality)) "TRUE" else "FALSE")
            for (ci in seq_along(comps)) {
                cmp <- comps[[ci]]
                lines <- c(lines, sprintf("# %s: n = %d and %d", cmp$label, nrow(cmp$d1), nrow(cmp$d2)))
                if (cmp$paired) {
                    paired <- paste0("\"", as.character(unlist(o$pairedVars)), "\"", collapse = ", ")
                    lines <- c(lines,
                        sprintf("t2 <- data[, c(%s)]; names(t2) <- vars", paired),
                        "both <- stats::complete.cases(data[, vars]) & stats::complete.cases(t2)",
                        sprintf("set.seed(%d)", seed),
                        sprintf("nct%d <- %s", ci, call("data[both, vars]", "t2[both, ]", TRUE)))
                } else {
                    lines <- c(lines,
                        sprintf("set.seed(%d)", seed),
                        sprintf("nct%d <- %s", ci, call(
                            sprintf("na.omit(data[!is.na(grp) & grp == %s, vars])", q(cmp$names[1])),
                            sprintf("na.omit(data[!is.na(grp) & grp == %s, vars])", q(cmp$names[2])), FALSE)))
                }
            }
            if (isTRUE(o$nctEdges) || isTRUE(o$nctCentrality))
                lines <- c(lines, sprintf(
                    "# p values of edges and centrality: NCT() is called with p.adjust.methods = \"none\"; EGAnetLab pools the permutations of all blocks and then applies stats::p.adjust(p, method = %s) once, over all edges and, separately, over all variables and measures.",
                    q(o$nctAdjust)))
            c(lines, sprintf(
                "# EGAnetLab runs the %d permutations in blocks of %d (seed %d + block - 1) and pools them; a single call as above gives the same test with other random permutations, so its p values can differ slightly.",
                iter, .el_net_block(), seed))
        },

        .fillNCT = function(cmp, v, global, edge_table, cen_table, k, ke, kc, txt) {
            etxt <- function(section, key) .el_text(self, section, key)
            labels <- private$.measureLabels()
            k <- k + 1
            .el_add_row(global, k, list(pair = cmp$label, test = etxt("nct", "row_M"),
                value1 = NA, value2 = NA, stat = .el_clean_num(v$M), p = .el_clean_num(v$M_p)))
            k <- k + 1
            .el_add_row(global, k, list(pair = cmp$label, test = etxt("nct", "row_S"),
                value1 = .el_clean_num(v$strength[1]), value2 = .el_clean_num(v$strength[2]),
                stat = .el_clean_num(v$S), p = .el_clean_num(v$S_p)))
            n_edges <- 0
            if (!is.null(v$edges)) {
                e <- v$edges[!is.na(v$edges$p) & v$edges$p <= 0.05, , drop = FALSE]
                n_edges <- nrow(e)
                for (i in seq_len(nrow(e))) {
                    ke <- ke + 1
                    .el_add_row(edge_table, ke, list(pair = cmp$label, edge = paste(e$a[i], "–", e$b[i]),
                        w1 = .el_clean_num(e$w1[i]), w2 = .el_clean_num(e$w2[i]),
                        diff = .el_clean_num(e$w1[i] - e$w2[i]), p = .el_clean_num(e$p[i])))
                }
            }
            n_cen <- 0
            if (!is.null(v$centrality)) {
                cen <- v$centrality
                n_cen <- sum(!is.na(cen$p) & cen$p <= 0.05)
                for (i in seq_len(nrow(cen))) {
                    kc <- kc + 1
                    .el_add_row(cen_table, kc, list(pair = cmp$label, item = cen$item[i],
                        measure = labels[[cen$measure[i]]],
                        diff = .el_clean_num(cen$diff[i]), p = .el_clean_num(cen$p[i])))
                }
            }
            list(k = k, ke = ke, kc = kc, n_edges = n_edges, n_cen = n_cen)
        },

        .interpretNCT = function(cmp, v, counts, txt) {
            o <- self$options
            etxt <- function(section, key) .el_text(self, section, key)
            paragraphs <- jmvcore::format(etxt("nct", if (cmp$paired) "interp_n_paired" else "interp_n"),
                pair = cmp$label, a = cmp$names[1], na = as.character(nrow(cmp$d1)),
                b = cmp$names[2], nb = as.character(nrow(cmp$d2)))
            m_sig <- isTRUE(v$M_p <= 0.05)
            s_sig <- isTRUE(v$S_p <= 0.05)
            paragraphs <- c(paragraphs,
                sprintf(txt("nct", if (m_sig) "interp_M_sig" else "interp_M_ns"), .el_fmt_num(v$M, 3), .el_fmt_p(v$M_p)),
                sprintf(txt("nct", if (s_sig) "interp_S_sig" else "interp_S_ns"),
                        .el_fmt_num(v$strength[1], 2), cmp$names[1], .el_fmt_num(v$strength[2], 2), cmp$names[2],
                        .el_fmt_p(v$S_p)),
                .el_nct_s_size(v, etxt("nct", "S_size")))
            pair_label <- paste(cmp$names, collapse = " / ")
            private$.addKey("findings", if (!m_sig && !s_sig) sprintf(txt("key", "nct_same"), pair_label)
                else sprintf(txt("key", "nct_diff"), pair_label,
                             txt("key", if (m_sig && s_sig) "nct_both" else if (m_sig) "nct_structure" else "nct_strength")))
            # The wording says whether the p values were corrected.
            # ES: El texto dice si los valores p se corrigieron.
            nk <- function(k) .el_nct_key(k, o$nctAdjust)
            if (isTRUE(o$nctEdges))
                paragraphs <- c(paragraphs, if (counts$n_edges == 0) etxt("nct", nk("interp_edges_none")) else
                    sprintf(etxt("nct", nk("interp_edges_some")), counts$n_edges))
            if (isTRUE(o$nctCentrality))
                paragraphs <- c(paragraphs, if (counts$n_cen == 0) txt("nct", nk("interp_cen_none")) else
                    sprintf(etxt("nct", nk("interp_cen_some")), counts$n_cen))
            paragraphs
        },

        # One network per group, drawn with common node positions.
        # ES: Una red por grupo, dibujada con posiciones comunes de los nodos.
        .setGroupPlots = function(networks, txt) {
            if (!isTRUE(self$options$showNctPlot) || length(networks) == 0)
                return()
            coords <- .el_net_common_layout(networks, self$options$layout)
            array <- self$results$nctPlots
            for (name in names(networks)) {
                if (!name %in% array$itemKeys)
                    array$addItem(key = name)
                image <- array$get(key = name)
                image$setState(list(network = networks[[name]], coords = coords,
                                    note = txt("nct", "plot_note")))
            }
        },

        # The NCT sentences of the report: permutations, seed, the estimator
        # the test really used (its own correlation, complete cases), the
        # size of each group compared and, when edges or centrality were
        # tested, the correction.
        # ES: Las frases del NCT en el informe: permutaciones, semilla, el
        # estimador que usó de verdad la prueba (su propia correlación, casos
        # completos), el tamaño de cada grupo comparado y, si se contrastaron
        # aristas o centralidad, la corrección.
        .nctReport = function(gamma, txt) {
            o <- self$options
            pairs <- vapply(private$.nctDone, function(cmp) jmvcore::format(
                txt("report", if (cmp$paired) "nct_pair_paired" else "nct_pair"),
                a = cmp$names[1], na = as.character(nrow(cmp$d1)),
                b = cmp$names[2], nb = as.character(nrow(cmp$d2))), "")
            text <- jmvcore::format(txt("report", "p_nct"),
                iter = as.character(o$nctIter), seed = as.character(o$groupSeed),
                gamma = formatC(gamma, format = "f", digits = 2),
                corr = txt("report", paste0("corr_", private$.nctCorr)),
                groups = paste(pairs, collapse = "; "))
            edges <- isTRUE(o$nctEdges)
            cen <- isTRUE(o$nctCentrality)
            if (edges || cen) {
                tests <- txt("report", if (edges && cen) "nct_t_both" else if (edges) "nct_t_edges" else "nct_t_cen")
                adjust <- c(holm = "Holm", BH = "Benjamini-Hochberg", bonferroni = "Bonferroni")[o$nctAdjust]
                text <- c(text, if (is.na(adjust)) jmvcore::format(txt("report", "p_nct_tests_none"), tests = tests)
                                else jmvcore::format(txt("report", "p_nct_tests"), tests = tests, adjust = unname(adjust)))
            }
            text
        },

        # ---------------------------------------------------------------------
        # Report paragraph (APA 7) and reproducibility record.
        # ES: Párrafo de informe (APA 7) y registro de reproducibilidad.
        # ---------------------------------------------------------------------
        .fillReport = function(prep, gamma, stats, groups, txt) {
            o <- self$options
            version <- .el_pkg_version
            paragraphs <- jmvcore::format(txt("report", "p_network"),
                p = as.character(stats$nodes), n = as.character(stats$n),
                gamma = formatC(gamma, format = "f", digits = 2),
                corr = txt("report", paste0("corr_", o$corr)), na = txt("report", paste0("na_", o$naData)),
                version = version("EGAnetLab"), edges = as.character(stats$edges),
                possible = as.character(stats$possible), density = .el_fmt_num(stats$density, 2))
            labels <- private$.measureLabels()
            if (isTRUE(o$runStability) && !is.null(private$.cs)) {
                cs <- paste(vapply(names(private$.cs), function(m)
                    sprintf("%s = %s", tolower(labels[[m]]), .el_fmt_num(private$.cs[[m]], 2)), ""), collapse = ", ")
                paragraphs <- c(paragraphs, jmvcore::format(txt("report", "p_stability"),
                    iter = as.character(o$bnIter), caseIter = as.character(o$bnCaseIter),
                    seed = as.character(o$bnSeed), cs = cs))
            }
            if (isTRUE(o$runNCT) && length(private$.nctDone) > 0)
                paragraphs <- c(paragraphs, private$.nctReport(gamma, txt))
            paragraphs <- c(paragraphs, txt("report", "p_causal"))
            self$results$report$setContent(.el_html_block(.("Report"), paste(paragraphs, collapse = " ")))

            vars <- paste0("\"", names(prep$data), "\"", collapse = ", ")
            lines <- c(
                sprintf("# EGAnetLab %s; R %s; EGAnet %s; bootnet %s; qgraph %s; networktools %s; NetworkComparisonTest %s",
                        version("EGAnetLab"), paste(R.version$major, R.version$minor, sep = "."), version("EGAnet"),
                        version("bootnet"), version("qgraph"), version("networktools"),
                        version("NetworkComparisonTest")),
                "",
                sprintf("est <- function(x, ...) EGAnet::network.estimation(x, corr = \"%s\", na.data = \"%s\", model = \"glasso\", gamma = %s)",
                        o$corr, o$naData, format(gamma)),
                sprintf("vars <- c(%s)", vars),
                "network <- est(data[, vars])")
            if (isTRUE(o$runStability))
                lines <- c(lines, sprintf(
                    "# bootnet::bootnet(estimateNetwork(..., fun = est), nBoots = %d / %d, type = \"nonparametric\" / \"case\"), blocks of %d, seed %d + block - 1",
                    as.integer(o$bnIter), as.integer(o$bnCaseIter), .el_net_block(), as.integer(o$bnSeed)))
            if (isTRUE(o$runNCT) && !is.null(private$.nctRecord))
                lines <- c(lines, private$.nctRecord)
            self$results$record$setContent(paste(lines, collapse = "\n"))
        },

        # ---------------------------------------------------------------------
        # Key findings and notices.
        # ES: Hallazgos clave y avisos.
        # ---------------------------------------------------------------------
        # R warnings in plain language: known causes get their explanation;
        # the report shows no raw R message.
        # ES: Avisos de R en lenguaje llano: las causas conocidas reciben su
        # explicación; el informe no muestra mensajes crudos de R.
        .plainWarnings = function(warnings, txt) {
            warnings <- .el_drop_notices(warnings)
            sd_zero <- grepl("standard deviation is zero", warnings, fixed = TRUE)
            unique(c(if (any(sd_zero)) txt("bn", "sd_zero"), warnings[!sd_zero]))
        },

        .reportNotices = function(notes, txt) {
            notes <- unique(notes[nzchar(notes)])
            if (isTRUE(self$options$showKeySummary)) {
                key <- private$.key
                etxt <- function(k) .el_text(self, "key", k)
                p_style <- "margin: 0.15em 0 0.65em 0; line-height: 1.40;"
                h_style <- "margin: 0.65em 0 0.20em 0; font-weight: bold;"
                section <- function(heading, lines, empty) {
                    lines <- unique(lines)
                    body <- if (length(lines) > 0) .el_html_list(lines)
                            else paste0("<p style=\"", p_style, "\">", .el_html_escape(empty), "</p>")
                    paste0("<p style=\"", h_style, "\">", .el_html_escape(heading), "</p>\n", body)
                }
                if (length(notes) > 0)
                    key$warnings <- c(key$warnings, sprintf(txt("key", "notes"), length(notes)))
                parts <- c(
                    paste0("<p style=\"", p_style, "\">", .el_html_escape(txt("key", "intro")), "</p>"),
                    section(etxt("h_findings"), key$findings, txt("key", "none_findings")),
                    section(etxt("h_uncertain"), key$uncertain, etxt("none_uncertain")),
                    section(etxt("h_warnings"), key$warnings, etxt("none_warnings")))
                self$results$keySummary$setContent(.el_html_block(etxt("title"), parts, raw = TRUE))
            }
            for (w in rev(notes))
                .el_notice(self, "keySummary", w, error = FALSE)
        },

        # ---------------------------------------------------------------------
        # Plots.
        # ES: Gráficos.
        # ---------------------------------------------------------------------
        .plotOptions = function(legend = TRUE) {
            names <- c("layout", "plotTitle", "nodeSize", "nodeShape", "nodeAlpha", "labelSize",
                       "labelColor", "edgeSize", "edgePosColor", "edgeNegColor", "edgeNegLty", "edgeMin",
                       "showEdgeLabels", "edgeLabelSize", "edgeLabelDigits", "edgeLabelMin", "showLegend",
                       "legendPosition", "legendTitle")
            opts <- lapply(names, function(n) self$options[[n]])
            names(opts) <- names
            if (!legend) opts$showLegend <- FALSE
            opts
        },

        .plotNetwork = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$network) || sum(state$network != 0) == 0)
                return(FALSE)
            plot <- .el_ega_plot(
                network = state$network, wc = state$wc,
                opts = private$.plotOptions(isTRUE(state$legend)),
                palette = .el_plot_series_palette(max(1L, length(unique(stats::na.omit(state$wc)))), theme),
                isolated_label = .("Isolated"))
            if (is.null(plot))
                return(FALSE)
            print(plot)
            TRUE
        },

        .plotGroupNetwork = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$network) || sum(state$network != 0) == 0)
                return(FALSE)
            opts <- private$.plotOptions(FALSE)
            opts$layout <- state$coords
            wc <- stats::setNames(rep("1", ncol(state$network)), colnames(state$network))
            plot <- .el_ega_plot(network = state$network, wc = wc, opts = opts,
                                 palette = .el_plot_series_palette(1L, theme))
            if (is.null(plot))
                return(FALSE)
            print(plot + ggplot2::labs(caption = state$note))
            TRUE
        },

        .plotCentrality = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$data) || nrow(state$data) == 0)
                return(FALSE)
            df <- state$data[!is.na(state$data$value), , drop = FALSE]
            if (nrow(df) == 0)
                return(FALSE)
            items <- unique(state$data$item)
            df$item <- factor(df$item, levels = rev(items))
            # Groups in the same (sorted) order as the network plot, so each
            # group keeps its color in both plots.
            # ES: Grupos en el mismo orden (ordenado) que el gráfico de red,
            # para que cada grupo conserve su color en ambos gráficos.
            df$group <- factor(df$group, levels = sort(unique(stats::na.omit(state$data$group))))
            df$measure <- factor(df$measure, levels = state$measures)
            plot <- ggplot2::ggplot(df, ggplot2::aes(x = value, y = item)) +
                ggplot2::geom_path(ggplot2::aes(group = measure), colour = "grey65", linewidth = 0.6) +
                ggplot2::geom_point(ggplot2::aes(colour = group), size = 3) +
                ggplot2::facet_grid(. ~ measure, scales = "free_x",
                                    labeller = ggplot2::label_wrap_gen(width = 14)) +
                ggplot2::labs(x = state$labels$x, y = NULL, colour = state$labels$group) +
                ggtheme
            palette <- .el_plot_series_palette(nlevels(df$group), theme)
            if (!is.null(palette))
                plot <- plot + ggplot2::scale_colour_manual(values = rep_len(palette, nlevels(df$group)))
            if (!isTRUE(state$legend))
                plot <- plot + ggplot2::theme(legend.position = "none")
            print(plot)
            TRUE
        },

        .plotEdgeCI = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$edges) || nrow(state$edges) == 0)
                return(FALSE)
            df <- state$edges
            df$edge <- paste0(df$a, " – ", df$b)
            df$edge <- factor(df$edge, levels = rev(df$edge[order(-df$weight)]))
            palette <- .el_plot_series_palette(1L, theme)
            colour <- if (!is.null(palette)) palette[1] else "#1f77b4"
            plot <- ggplot2::ggplot(df, ggplot2::aes(x = weight, y = edge)) +
                ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
                ggplot2::geom_errorbarh(ggplot2::aes(xmin = low, xmax = high), height = 0.3, colour = "grey55") +
                ggplot2::geom_point(size = 2.5, colour = colour) +
                ggplot2::labs(x = state$labels$x, y = NULL) +
                ggtheme
            print(plot)
            TRUE
        },

        .plotCaseDrop = function(image, ggtheme, theme, ...) {
            state <- image$state
            if (is.null(state) || is.null(state$cases) || nrow(state$cases) == 0)
                return(FALSE)
            df <- state$cases
            df$measure <- factor(df$measure, levels = unique(df$measure))
            plot <- ggplot2::ggplot(df, ggplot2::aes(x = drop, y = mean, colour = measure, fill = measure)) +
                ggplot2::geom_hline(yintercept = 0.7, linetype = "dashed", colour = "grey50") +
                ggplot2::geom_ribbon(ggplot2::aes(ymin = low, ymax = high), alpha = 0.20, colour = NA) +
                ggplot2::geom_line(linewidth = 0.9) +
                ggplot2::geom_point(size = 2) +
                ggplot2::facet_wrap(~ measure, ncol = 2) +
                ggplot2::scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) +
                ggplot2::coord_cartesian(ylim = c(min(0, min(df$low, na.rm = TRUE)), 1)) +
                ggplot2::labs(x = state$labels$x, y = state$labels$y, caption = state$labels$note) +
                ggtheme +
                ggplot2::theme(legend.position = "none")
            palette <- .el_plot_series_palette(nlevels(df$measure), theme)
            if (!is.null(palette))
                plot <- plot +
                    ggplot2::scale_colour_manual(values = rep_len(palette, nlevels(df$measure))) +
                    ggplot2::scale_fill_manual(values = rep_len(palette, nlevels(df$measure)))
            print(plot)
            TRUE
        }
    )
)

# Several numbers with the same decimals, for lists in sentences.
# ES: Varios números con los mismos decimales, para listas en frases.
.el_fmt_num_vec <- function(x, digits = 3) {
    vapply(x, function(v) .el_fmt_num(v, digits), character(1))
}
