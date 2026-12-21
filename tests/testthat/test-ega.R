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
# ega edge-case tests.
# ES: Pruebas de casos límite de ega.
#
# Category A conditions must reject with an explanation; a valid structure
# must fill every table. See CODE_STYLE.md §19.1.
# ES: Las condiciones de Categoría A deben rechazar con una explicación; una
# estructura válida debe llenar cada tabla. Ver CODE_STYLE.md §19.1.
# -----------------------------------------------------------------------------

test_that("ega recovers a clean three-dimensional structure", {

    data <- edgeStructureData()
    res <- EGAnetLab::ega(data = data, vars = names(data), showNetworkPlot = FALSE)

    expect_true(res$summary$isFilled())
    expect_true(res$membership$isFilled())
    expect_equal(nrow(res$membership$asDF), 12)

    solution <- res$solution$asDF
    expect_equal(solution$dims, 3)
    expect_equal(solution$isolated, 0)
    expect_true(is.numeric(solution$tefi))

    # The summary rows are laid out by .init() and filled in place.
    # ES: Las filas del resumen las dispone .init() y se llenan en su lugar.
    summary <- res$summary$asDF
    expect_equal(summary$element[1:2], c("Items", "Cases used"))
    expect_equal(summary$value[1], "12")
    expect_equal(summary$value[summary$element == "Network model"], "GLASSO")
    expect_equal(summary$value[summary$element == "Community detection"], "Walktrap")
})

test_that("the introduction and the reading guides follow their options", {

    data <- edgeStructureData()
    res <- EGAnetLab::ega(showGuides = TRUE, data = data, vars = names(data), showNetworkPlot = FALSE)
    expect_false(res$intro$visible)
    expect_true(res$summaryGuide$visible)

    # Off by default, as in the rest of the suite.
    # ES: Desactivadas por defecto, como en el resto de la suite.
    quiet <- EGAnetLab::ega(data = data, vars = names(data), showNetworkPlot = FALSE)
    expect_false(quiet$summaryGuide$visible)
    expect_false(quiet$loadingsGuide$visible)
})

test_that("ega renders the report in Spanish when jamovi runs in Spanish", {

    data <- edgeStructureData()
    res <- inSpanish(EGAnetLab::ega(data = data, vars = names(data), showNetworkPlot = FALSE))

    expect_true("Casos usados" %in% res$summary$asDF$element)
})

test_that("ega tolerates accented and symbol item names", {

    data <- edgeSpecialNameData()
    res <- EGAnetLab::ega(data = data, vars = names(data), showNetworkPlot = FALSE)

    expect_true("café ± más" %in% res$membership$asDF$item)
})

# An empty item selection cannot be exercised through the R wrapper: in that
# path jmvcore::Analysis always calls jmvcore::select(data, varsRequired),
# which fails on zero columns ("invalid 'row.names' length") before .run()
# is reached. Inside jamovi the data is read through readDataset() instead,
# and .run() returns early showing only the introduction. What can be tested
# here is the validation helper's verdict on an empty selection.
# ES: Una selección vacía de ítems no puede probarse a través de la función
# envoltorio de R: en esa vía jmvcore::Analysis siempre llama a
# jmvcore::select(data, varsRequired), que falla con cero columnas
# ("invalid 'row.names' length") antes de llegar a .run(). Dentro de jamovi
# los datos se leen con readDataset() y .run() retorna temprano mostrando
# solo la introducción. Lo que sí puede probarse aquí es el veredicto del
# helper de validación ante una selección vacía.
# The results themselves can be built without data, which is how jamovi
# shows the empty analysis: only the introduction, no empty tables.
# ES: Los resultados pueden construirse sin datos, que es como jamovi
# muestra el análisis vacío: solo la introducción, sin tablas vacías.
test_that("an empty analysis shows no empty tables or plots", {

    results <- EGAnetLab:::egaResults$new(options = EGAnetLab:::egaOptions$new())
    expect_true(results$intro$visible)
    # jmvcore evaluates each `visible` expression in .update(), which the
    # analysis calls during init; here it is called directly.
    # ES: jmvcore evalúa cada expresión `visible` en .update(), que el
    # análisis llama durante init; aquí se llama directamente.
    for (name in c("summary", "solution", "membership", "interpretation",
                   "loadings", "networkPlot", "keySummary", "summaryGuide")) {
        results[[name]]$.update()
        expect_false(results[[name]]$visible, info = name)
    }

    chosen <- EGAnetLab:::egaResults$new(
        options = EGAnetLab:::egaOptions$new(vars = c("a", "b", "c")))
    for (name in c("summary", "solution", "membership", "networkPlot")) {
        chosen[[name]]$.update()
        expect_true(chosen[[name]]$visible, info = name)
    }
})

test_that("item preparation flags an empty selection as too few items", {

    data <- edgeStructureData()
    prep <- EGAnetLab:::.el_prepare_items(data, character(0))

    expect_false(prep$ok)
    expect_identical(prep$reason, "too_few_items")
})

test_that("ega rejects fewer than three items", {

    data <- edgeStructureData()
    expect_error(EGAnetLab::ega(data = data, vars = c("item1", "item2")), "three")
})

test_that("ega rejects a constant item and names it", {

    data <- edgeConstantItemData()
    expect_error(EGAnetLab::ega(data = data, vars = names(data)), "item1")
})

test_that("ega rejects an entirely missing item and names it", {

    data <- edgeEmptyItemData()
    expect_error(EGAnetLab::ega(data = data, vars = names(data)), "item1")
})

test_that("ega rejects a single-row data set", {

    data <- edgeSingleRowData()
    expect_error(EGAnetLab::ega(data = data, vars = names(data)))
})

test_that("ega explains the selected estimation choices in both languages", {

    data <- edgeStructureData()

    res <- EGAnetLab::ega(data = data, vars = names(data), model = "TMFG",
                          algorithm = "louvain", showNetworkPlot = FALSE)
    html <- res$choicesGuide$content
    expect_match(html, "Network model: TMFG", fixed = TRUE)
    expect_match(html, "Community detection: Louvain", fixed = TRUE)
    expect_match(html, "3(p - 2)", fixed = TRUE)

    res_es <- inSpanish(EGAnetLab::ega(data = data, vars = names(data), showNetworkPlot = FALSE))
    expect_match(res_es$choicesGuide$content, "Modelo de red: GLASSO (EBIC)", fixed = TRUE)
})

test_that("every choice explanation exists in English and Spanish", {

    keys <- EGAnetLab:::.el_text_keys()$choices

    values <- list(
        corr = c("auto", "pearson", "spearman", "cosine"),
        naData = c("pairwise", "listwise"),
        model = c("glasso", "TMFG", "BGGM"),
        algorithm = c("walktrap", "louvain", "leiden"),
        uniMethod = c("louvain", "expand", "LE")
    )
    for (option in names(values))
        for (value in values[[option]]) {
            key <- paste0(option, "_", value)
            expect_true(key %in% keys, info = key)
            en <- EGAnetLab:::.el_text(textSelf(), "choices", key)
            es <- inSpanish(EGAnetLab:::.el_text(textSelf(), "choices", key))
            expect_false(identical(en, es), info = key)
        }
})

test_that("every report text resolves, and the catalog translates it", {

    keys <- EGAnetLab:::.el_text_keys()
    n <- 0; same <- 0
    for (section in names(keys))
        for (key in keys[[section]]) {
            en <- EGAnetLab:::.el_text(textSelf(), section, key)
            es <- inSpanish(EGAnetLab:::.el_text(textSelf(), section, key))
            expect_false(any(grepl("[missing text", c(en, es), fixed = TRUE)), info = key)
            expect_equal(length(en), length(es), info = key)
            n <- n + 1; same <- same + identical(en, es)
        }
    # A few short labels are spelled the same in both languages.
    # ES: Algunas etiquetas cortas se escriben igual en ambos idiomas.
    expect_lt(same / n, 0.05)
})
