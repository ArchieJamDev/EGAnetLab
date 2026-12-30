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
# Group comparison helpers (metric invariance and Network Comparison Test).
# ES: Funciones auxiliares de la comparación entre grupos (invarianza métrica
# y Network Comparison Test).
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .el_group_vector()
#
# Input: data - the analysis data (self$data); rows - row names of the items
#   used (rownames(prep$data)); var - the grouping variable name.
# Output: a character vector aligned to rows, NA where the group is missing.
# ES: Salida: un vector de caracteres alineado con rows, NA donde falta el
#   grupo.
# -----------------------------------------------------------------------------
.el_group_vector <- function(data, rows, var) {

    index <- match(rows, rownames(data))
    g <- data[[var]][index]
    out <- as.character(g)
    out[is.na(g)] <- NA_character_
    out
}

# -----------------------------------------------------------------------------
# .el_small_groups()
#
# Input: counts - table of cases per group; text - function(key) returning
#   the "groups" text for that key.
# Output: list(small = labels of the groups with fewer than 10 cases, notes =
#   the notice, with the size of each dropped group, plus a hint for each
#   dropped label that equals a kept one but for capitals or spaces (often a
#   typo in the data, such as "MUjer" next to "Mujer").
# ES: Salida: list(small = etiquetas de los grupos con menos de 10 casos,
#   notes = el aviso, con el tamaño de cada grupo excluido, más una pista
#   por cada etiqueta excluida que coincide con una conservada salvo por
#   mayúsculas o espacios (a menudo una errata en los datos, como "MUjer"
#   junto a "Mujer").
# -----------------------------------------------------------------------------
.el_small_groups <- function(counts, text) {

    small <- names(counts)[counts < 10]
    if (length(small) == 0)
        return(list(small = character(0), sizes = integer(0), notes = character(0)))
    kept <- setdiff(names(counts), small)
    sizes <- vapply(small, function(s) sprintf("%s (n = %d)", s, as.integer(counts[[s]])), "")
    notes <- sprintf(text("small_dropped"), paste(sizes, collapse = ", "))
    simplify <- function(x) tolower(gsub("[[:space:]]+", "", x))
    for (s in small) {
        twin <- kept[simplify(kept) == simplify(s)]
        if (length(twin) > 0)
            notes <- c(notes, sprintf(text("typo_hint"), s, twin[1]))
    }
    list(small = small, sizes = stats::setNames(as.integer(counts[small]), small), notes = notes)
}

# -----------------------------------------------------------------------------
# .el_group_flow()
#
# Input: table - the group sizes table; counts - cases per kept group;
#   dropped - .el_small_groups() result; missing - cases with no group;
#   total - cases in the analysis; text - function(key) for "groups" texts.
# Output: none. Fills one row per kept group, one per group left out, one
#   for the cases with no group and, when any case was left out, the total,
#   so the rows add up to the cases of the analysis.
# ES: Salida: ninguna. Llena una fila por grupo conservado, una por grupo
#   excluido, una para los casos sin grupo y, si se excluyó algún caso, el
#   total, para que las filas sumen los casos del análisis.
# -----------------------------------------------------------------------------
.el_group_flow <- function(table, counts, dropped, missing, total, text) {

    rows <- lapply(seq_along(counts), function(i)
        list(group = names(counts)[i], n = as.integer(counts[[i]])))
    for (s in names(dropped$sizes))
        rows[[length(rows) + 1]] <- list(group = sprintf(text("row_small"), s), n = dropped$sizes[[s]])
    if (missing > 0)
        rows[[length(rows) + 1]] <- list(group = text("row_missing"), n = as.integer(missing))
    if (length(dropped$sizes) > 0 || missing > 0)
        rows[[length(rows) + 1]] <- list(group = text("row_total"), n = as.integer(total))
    for (i in seq_along(rows))
        .el_add_row(table, i, rows[[i]])
}

# -----------------------------------------------------------------------------
# .el_nct_s_size()
#
# Input: v - the summary of one NCT comparison (strength, S); template - the
#   "S_size" text.
# Output: a sentence with S and its size relative to the higher global
#   strength, or NULL when it cannot be computed.
# ES: Salida: una frase con S y su tamaño relativo a la fuerza global más
#   alta, o NULL cuando no se puede calcular.
# -----------------------------------------------------------------------------
.el_nct_s_size <- function(v, template) {

    top <- suppressWarnings(max(abs(as.numeric(v$strength))))
    S <- abs(as.numeric(v$S)[1])
    if (length(S) == 0 || !is.finite(S) || !is.finite(top) || top <= 0)
        return(NULL)
    sprintf(template, .el_fmt_num(S, 2), formatC(100 * S / top, format = "f", digits = 0))
}

# -----------------------------------------------------------------------------
# .el_nct_key(key, adjust)
#
# Input: key - a text key of the NCT section; adjust - the p-value correction.
# Output: the key of the version that says no correction was applied
#   ("<key>_nocorr") when the correction is None, otherwise key.
# ES: Devuelve la clave del texto que dice que no se aplicó corrección
#   cuando la corrección es Ninguna; si no, la misma clave.
# -----------------------------------------------------------------------------
.el_nct_key <- function(key, adjust) {
    if (identical(adjust, "none")) paste0(key, "_nocorr") else key
}

# -----------------------------------------------------------------------------
# .el_nct_edges_note(text, adjust, ran, total)
#
# Input: text - function(key) returning a text of the NCT section of
#   .el_text(); adjust - the p-value correction; ran - labels of the
#   comparisons that ran; total - number of comparisons asked for.
# Output: the note for an edge table with no row, or NULL when no comparison
#   ran (an empty table then is not a null result). When only some
#   comparisons ran, the note names them.
# ES: Nota de la tabla de aristas vacía, o NULL si no se ejecutó ninguna
#   comparación (la tabla vacía no es entonces un resultado nulo). Si solo
#   se ejecutaron algunas, la nota las nombra.
# -----------------------------------------------------------------------------
.el_nct_edges_note <- function(text, adjust, ran, total) {
    if (length(ran) == 0)
        return(NULL)
    note <- text(.el_nct_key("no_edges_note", adjust))
    if (length(ran) < total)
        note <- paste(note, sprintf(text("no_edges_partial"), paste(ran, collapse = "; ")))
    note
}

# -----------------------------------------------------------------------------
# .el_nct()
#
# Input: d1, d2 - item data frames of the two groups (same columns); paired -
#   TRUE when the rows of d1 and d2 are the same people; iter - permutations;
#   edges, centrality - whether to test every edge and node strength /
#   expected influence; adjust - p-value correction; ordinal - TRUE to use
#   polychoric correlations (qgraph::cor_auto) as EGA does with automatic
#   correlations; seed - integer.
# Output: .el_capture() list whose value is a small summary: global strength
#   of each network, the global strength difference (S) and the maximum
#   edge difference (M) with their p values, the two networks, and the edge
#   and centrality tests when asked.
# NCT estimates each network with EBICglasso (gamma = 0.5), the default of
#   EGA's glasso model, and draws its permutations from R's generator, so
#   the seed makes it reproducible.
# ES: NCT estima cada red con EBICglasso (gamma = 0.5), el valor por defecto
#   del modelo glasso de EGA, y sus permutaciones usan el generador de R, así
#   que la semilla las hace reproducibles.
# -----------------------------------------------------------------------------
.el_nct <- function(d1, d2, paired = FALSE, iter = 1000, edges = FALSE, centrality = FALSE,
                    adjust = "holm", ordinal = FALSE, seed = 2026) {

    # NCT() is called directly, not through do.call(): it inspects its own
    # call, which fails when the data frames are spliced into it.
    # ES: NCT() se llama directamente, no con do.call(): revisa su propia
    # llamada, que falla cuando los data frames van insertados en ella.
    data1 <- as.data.frame(d1)
    data2 <- as.data.frame(d2)
    estimator_args <- if (ordinal) list(corMethod = "cor_auto") else list()

    fit <- .el_capture(suppressMessages(.el_with_seed(seed,
        NetworkComparisonTest::NCT(
            data1, data2, it = as.integer(iter), paired = paired,
            test.edges = edges, edges = "all",
            test.centrality = centrality, centrality = c("strength", "expectedInfluence"),
            p.adjust.methods = adjust, progressbar = FALSE, verbose = FALSE,
            estimatorArgs = estimator_args))))
    if (is.null(fit$value))
        return(fit)

    r <- fit$value
    out <- list(
        strength = as.numeric(r$glstrinv.sep),
        S = as.numeric(r$glstrinv.real), S_p = as.numeric(r$glstrinv.pval),
        M = as.numeric(r$nwinv.real), M_p = as.numeric(r$nwinv.pval),
        nw1 = as.matrix(r$nw1), nw2 = as.matrix(r$nw2),
        edges = NULL, centrality = NULL)
    items <- colnames(d1)
    dimnames(out$nw1) <- dimnames(out$nw2) <- list(items, items)

    if (edges && !is.null(r$einv.pvals)) {
        e <- as.data.frame(r$einv.pvals)
        out$edges <- data.frame(
            a = as.character(e[[1]]), b = as.character(e[[2]]),
            p = as.numeric(e[[3]]), stringsAsFactors = FALSE)
        out$edges$w1 <- out$nw1[cbind(out$edges$a, out$edges$b)]
        out$edges$w2 <- out$nw2[cbind(out$edges$a, out$edges$b)]
    }
    if (centrality && !is.null(r$diffcen.real)) {
        real <- as.matrix(r$diffcen.real)
        pval <- as.matrix(r$diffcen.pval)
        rows <- list()
        for (m in colnames(real))
            rows[[m]] <- data.frame(item = rownames(real), measure = m,
                                    diff = as.numeric(real[, m]), p = as.numeric(pval[, m]),
                                    stringsAsFactors = FALSE)
        out$centrality <- do.call(rbind, rows)
        rownames(out$centrality) <- NULL
    }

    fit$value <- out
    fit
}
