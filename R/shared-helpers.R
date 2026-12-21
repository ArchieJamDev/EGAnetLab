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
# Shared, purely structural helpers used across module .b.R files.
# ES: Helpers compartidos y puramente estructurales, usados por los archivos
# .b.R de los módulos.
#
# Same contract as AssumptionsLab's shared-helpers.R: this file holds only
# plumbing (translation, HTML assembly, row adding, number cleaning, palette
# lookup, item preparation, error capture). Narrative and interpretation text
# lives in texts.R; statistical decisions live in each module's .b.R. Every
# helper uses the `.el_` prefix (EGAnetLab) so that this module can be loaded
# next to AssumptionsLab (`.al_`) in the same R session without name clashes.
#
# ES: Mismo contrato que el shared-helpers.R de AssumptionsLab: este archivo
# contiene solo plomería (traducción, ensamblado HTML, filas, limpieza de
# números, paletas, preparación de ítems, captura de errores). El texto
# narrativo e interpretativo vive en texts.R; las decisiones estadísticas
# viven en el .b.R de cada módulo. Cada helper usa el prefijo `.el_`
# (EGAnetLab) para que este módulo pueda cargarse junto a AssumptionsLab
# (`.al_`) en la misma sesión de R sin choques de nombres.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# .el_html_escape() / .el_html_block() / .el_html_list()
#
# HTML assembly for every `Html` result. Identical in behavior to
# AssumptionsLab's .al_html_* family (justified paragraphs, 7.25in maximum
# width, real <ul>/<ol> lists instead of hyphen-prefixed prose).
#
# ES: Ensamblado HTML para cada resultado `Html`. Mismo comportamiento que la
# familia .al_html_* de AssumptionsLab (párrafos justificados, ancho máximo
# de 7.25in, listas <ul>/<ol> reales en vez de prosa con guiones).
# -----------------------------------------------------------------------------
.el_html_escape <- function(x) {
    x <- as.character(x)
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x <- gsub("\"", "&quot;", x, fixed = TRUE)
    x
}

.el_html_block <- function(title = NULL, text, paragraphs = TRUE, escape = TRUE, raw = FALSE) {

    if (isTRUE(raw)) {
        body <- paste(text, collapse = "\n")
    } else {
        parts <- .el_clean_text(text)

        # A section heading stays even when its text is hidden (Reading
        # guides unticked).
        # ES: El encabezado de una sección se mantiene aunque su texto esté
        # oculto (Reading guides desmarcada).
        if (length(parts) == 0) {
            if (is.null(title) || !nzchar(title))
                return("")
            parts <- character(0)
        }

        p_style <- "margin: 0.15em 0 0.65em 0; line-height: 1.40;"
        maybe_escape <- if (isTRUE(escape)) .el_html_escape else identity

        if (length(parts) == 0) {
            body <- ""
        } else if (isTRUE(paragraphs)) {
            body <- paste0("<p style=\"", p_style, "\">", maybe_escape(parts), "</p>", collapse = "\n")
        } else {
            body <- paste0("<p style=\"", p_style, "\">", maybe_escape(paste(parts, collapse = " ")), "</p>")
        }
    }

    if (!nzchar(body) && (is.null(title) || !nzchar(title)))
        return("")

    h_style <- "margin: 0.55em 0 0.50em 0; line-height: 1.25;"
    div_style <- "max-width: 7.25in; width: 100%; box-sizing: border-box; text-align: justify;"

    if (!is.null(title) && nzchar(title))
        body <- paste0("<h3 style=\"", h_style, "\">", .el_html_escape(title), "</h3>\n", body)

    paste0("<div style=\"", div_style, "\">\n", body, "\n</div>")
}

.el_html_list <- function(items, ordered = FALSE, escape = TRUE) {
    parts <- .el_clean_text(items)

    if (length(parts) == 0)
        return("")

    maybe_escape <- if (isTRUE(escape)) .el_html_escape else identity
    tag <- if (isTRUE(ordered)) "ol" else "ul"
    li_style <- "margin: 0 0 0.30em 0; line-height: 1.40; text-align: justify;"
    list_style <- "margin: 0.15em 0 0.65em 0; padding-left: 1.35em;"

    items_html <- paste0("<li style=\"", li_style, "\">", maybe_escape(parts), "</li>", collapse = "\n")

    paste0("<", tag, " style=\"", list_style, "\">\n", items_html, "\n</", tag, ">")
}

# -----------------------------------------------------------------------------
# .el_choice_label()
#
# The name of an estimation choice as the report shows it ("GLASSO",
# "Walktrap", "pairwise" in the report language), instead of the internal
# option value ("glasso", "walktrap").
#
# ES: El nombre de una opción de estimación como lo muestra el informe
# ("GLASSO", "Walktrap", "por pares" en el idioma del informe), en lugar del
# valor interno de la opción ("glasso", "walktrap").
# -----------------------------------------------------------------------------
.el_choice_label <- function(self, value) {
    label <- switch(as.character(value),
        glasso = "GLASSO", TMFG = "TMFG", BGGM = "BGGM",
        walktrap = "Walktrap", louvain = "Louvain", leiden = "Leiden",
        expand = .("Expand"), LE = .("Leading eigenvalue"),
        pairwise = tolower(.("Pairwise")), listwise = tolower(.("Listwise")),
        NULL)
    if (is.null(label)) as.character(value) else label
}

# -----------------------------------------------------------------------------
# .el_add_row() / .el_clean_num() / .el_fmt_num()
#
# Row adding and number cleaning. .el_clean_num() turns NULL, NA, NaN and
# Inf into NA_real_, so that a Category B failure (a statistic that came
# back non-finite without an error) is never displayed as a real number.
#
# ES: Agregar filas y limpiar números. .el_clean_num() convierte NULL, NA,
# NaN e Inf en NA_real_, para que un fallo de Categoría B (un estadístico que
# volvió no finito sin lanzar error) nunca se muestre como número real.
# -----------------------------------------------------------------------------
.el_add_row <- function(table, key, values) {
    # Rows laid out in .init() (fixed labels) are filled in place; any other
    # row is added.
    # ES: Las filas preparadas en .init() (etiquetas fijas) se llenan en su
    # lugar; cualquier otra fila se agrega.
    # jmvcore finds a row key with identical(), so 1 and 1L differ; the row
    # is set by its position instead.
    # ES: jmvcore busca la clave con identical(), así que 1 y 1L difieren;
    # la fila se fija por su posición.
    # A numeric NA reaches jamovi as a number and shows as NaN; a logical NA
    # is sent as a missing value and shows as an empty cell.
    # ES: Un NA numérico llega a jamovi como número y se ve como NaN; un NA
    # lógico se envía como valor ausente y se ve como celda vacía.
    values <- .el_blank_na(values)
    row_no <- match(as.character(key), vapply(table$rowKeys, as.character, character(1)))
    if ( ! is.na(row_no))
        table$setRow(rowNo = row_no, values = values)
    else
        table$addRow(rowKey = key, values = values)
}

# -----------------------------------------------------------------------------
# .el_fixed_text()
#
# Input: self - the analysis; section, key - a text key; value - its text.
# Output: the text, or nothing when it is a fixed teaching text (the same
#   whatever the results: introductions, reading guides, "Next step"
#   sentences) and Reading guides is unticked. The help for an empty
#   analysis (ega.intro, dyn.intro) is always kept.
# ES: Salida: el texto, o nada cuando es un texto didáctico fijo (igual sean
#   cuales sean los resultados: introducciones, guías de lectura, frases de
#   "Siguiente paso") y Reading guides está desmarcada. La ayuda del análisis
#   vacío (ega.intro, dyn.intro) se conserva siempre.
# -----------------------------------------------------------------------------
.el_fixed_keys <- c("intro", "guide", "interp_next", "interp_with_bn", "ind_intro", "interp_causal")

.el_fixed_text <- function(self, section, key, value) {
    if (!(key %in% .el_fixed_keys) || section %in% c("ega", "dyn") && key == "intro")
        return(value)
    if (isTRUE(getOption("eganetlab.all_texts")))
        return(value)
    show <- tryCatch(self$options$showGuides, error = function(e) NULL)
    if (is.null(show) || isTRUE(show)) value else character(0)
}

.el_blank_na <- function(values) {
    lapply(values, function(v)
        if (is.numeric(v) && length(v) == 1 && is.na(v)) NA else v)
}

.el_clean_num <- function(x) {
    if (length(x) == 0)
        return(NA_real_)

    x <- suppressWarnings(as.numeric(x[1]))

    if (is.na(x) || is.nan(x) || is.infinite(x))
        return(NA_real_)

    x
}

.el_fmt_num <- function(x, digits = 3, missing = "") {
    x <- .el_clean_num(x)
    if (is.na(x))
        return(missing)
    formatC(x, format = "f", digits = digits)
}

# -----------------------------------------------------------------------------
# .el_plot_series_palette()
#
# Input: n - number of colors needed; theme - the `theme` argument jamovi
#   passes to every render function.
# Output: a character vector of n colors from the palette chosen in jamovi's
#   own settings (Settings > Plot color palette), or NULL when jamovi gives
#   none, so the plot keeps its default scale.
#
# EGAnetLab has no palette option of its own: the dimension colors follow
# jamovi's global setting, like every jmv plot.
#
# ES: EGAnetLab no tiene opción de paleta propia: los colores de las
# dimensiones siguen el ajuste global de jamovi (Ajustes > Paleta de colores
# de los gráficos), como todos los gráficos de jmv.
# -----------------------------------------------------------------------------
.el_plot_series_palette <- function(n, theme = NULL) {
    n <- max(1L, as.integer(n))
    pal <- if (is.list(theme) && !is.null(theme$palette)) theme$palette else "jmv"
    colors <- tryCatch(jmvcore::colorPalette(n = n, pal = pal, type = "fill"),
                       error = function(e) NULL)
    if (is.null(colors) || length(colors) < n)
        return(NULL)
    colors
}

# -----------------------------------------------------------------------------
# .el_prepare_items()
#
# Input: data - self$data; vars - the item names selected by the user;
#   na_data - "pairwise" or "listwise"; min_items - minimum number of usable
#   items (EGA needs at least 3 to form a network with communities).
# Output: list(ok =, reason =, data =, n_total =, n_complete =,
#   dropped_constant =, ordinal_like =).
#   `ok = FALSE` carries a `reason` code that the caller turns into a
#   Category A jmvcore::reject() message.
#
# Never removes observations silently (CODE_STYLE §21): listwise deletion
# only happens when the user chose it, and the counts are returned so the
# report can state how many cases were used. Zero-variance items are
# returned by name rather than dropped, because the decision to drop them
# is reported to the user as a Category A block, not taken quietly.
#
# ES: Nunca elimina observaciones en silencio (CODE_STYLE §21): la
# eliminación por lista solo ocurre cuando el usuario la eligió, y se
# devuelven los conteos para que el informe diga cuántos casos se usaron.
# Los ítems de varianza cero se devuelven por nombre en lugar de eliminarse,
# porque la decisión de quitarlos se informa al usuario como bloqueo de
# Categoría A, no se toma calladamente.
# -----------------------------------------------------------------------------
.el_prepare_items <- function(data, vars, na_data = "pairwise", min_items = 3) {

    out <- list(ok = FALSE, reason = NULL, data = NULL, n_total = 0L,
                n_complete = 0L, constant = character(0), ordinal_like = FALSE)

    if (is.null(data) || nrow(data) == 0) {
        out$reason <- "no_data"
        return(out)
    }

    vars <- vars[!is.na(vars) & nzchar(vars)]

    if (length(vars) < min_items) {
        out$reason <- "too_few_items"
        return(out)
    }

    items <- as.data.frame(
        lapply(vars, function(v) jmvcore::toNumeric(data[[v]])),
        stringsAsFactors = FALSE
    )
    names(items) <- vars
    # Keep jamovi's row numbers (they skip filtered rows) so scores saved
    # back to the dataset land on the right rows.
    # ES: Se conservan los números de fila de jamovi (omiten las filas
    # filtradas) para que las puntuaciones guardadas en el conjunto de datos
    # caigan en las filas correctas.
    rownames(items) <- rownames(data)

    out$n_total <- nrow(items)
    complete <- stats::complete.cases(items)
    out$n_complete <- sum(complete)

    if (identical(na_data, "listwise")) {
        items <- items[complete, , drop = FALSE]
        # Checked before the per-item checks: with no complete rows every
        # item would otherwise be reported as empty.
        # ES: Se revisa antes que los ítems: sin filas completas, cada ítem
        # se informaría como vacío.
        if (nrow(items) < 2) {
            out$reason <- "too_few_cases"
            return(out)
        }
    }

    observed <- vapply(items, function(x) sum(!is.na(x)), numeric(1))
    if (any(observed < 2)) {
        out$reason <- "empty_item"
        out$constant <- names(observed)[observed < 2]
        return(out)
    }

    spread <- vapply(items, function(x) stats::sd(x, na.rm = TRUE), numeric(1))
    constant <- names(spread)[!is.finite(spread) | spread == 0]
    if (length(constant) > 0) {
        out$reason <- "constant_item"
        out$constant <- constant
        return(out)
    }

    # Items with 7 or fewer distinct values are what EGAnet's "auto"
    # correlation treats as ordinal (polychoric/tetrachoric); the report says
    # so explicitly instead of leaving the choice implicit.
    # ES: Los ítems con 7 o menos valores distintos son los que la correlación
    # "auto" de EGAnet trata como ordinales (policórica/tetracórica); el
    # informe lo dice explícitamente en lugar de dejar la elección implícita.
    categories <- vapply(items, function(x) length(unique(x[!is.na(x)])), numeric(1))
    out$ordinal_like <- any(categories <= 7)

    if (nrow(items) < 2) {
        out$reason <- "too_few_cases"
        return(out)
    }

    out$ok <- TRUE
    out$data <- items
    out
}

# -----------------------------------------------------------------------------
# .el_capture()
#
# Input: expr - an expression (usually an EGAnet call).
# Output: list(value =, error =, warnings =). `value` is NULL on error;
#   `warnings` keeps every warning message so the report can surface it
#   instead of suppressing it (CODE_STYLE §21: never suppress warnings
#   without justification). jamovi's restart request from .checkpoint() is
#   not captured: it is raised again so the out-of-date run stops.
#
# ES: Entrada: expr - una expresión (normalmente una llamada a EGAnet).
# Salida: list(value =, error =, warnings =). `value` es NULL si hubo error;
# `warnings` conserva cada advertencia para que el informe la muestre en vez
# de suprimirla (CODE_STYLE §21: nunca suprimir advertencias sin
# justificación). La petición de reinicio de jamovi desde .checkpoint() no
# se captura: se vuelve a lanzar para que el cálculo desactualizado se
# detenga.
# -----------------------------------------------------------------------------
.el_capture <- function(expr) {
    warnings <- character(0)
    value <- withCallingHandlers(
        tryCatch(expr, error = function(e) {
            # jamovi's checkpoint stops an out-of-date run with an error whose
            # code is "restart"; it is passed on so the run really stops.
            # ES: el checkpoint de jamovi detiene un cálculo desactualizado con
            # un error de código "restart"; se deja pasar para que se detenga.
            if (identical(e$code, "restart"))
                stop(e)
            structure(list(message = conditionMessage(e)), class = "el_error")
        }),
        warning = function(w) {
            # EGAnet styles some messages with terminal color codes; they
            # are removed so the report shows plain text.
            # ES: EGAnet da formato a algunos mensajes con códigos de color
            # de terminal; se quitan para que el informe muestre texto plano.
            warnings <<- c(warnings, gsub("\033?\\[[0-9;]*m", "", conditionMessage(w)))
            invokeRestart("muffleWarning")
        }
    )

    if (inherits(value, "el_error"))
        return(list(value = NULL, error = gsub("\033?\\[[0-9;]*m", "", value$message),
                    warnings = unique(warnings)))

    list(value = value, error = NULL, warnings = unique(warnings))
}

# -----------------------------------------------------------------------------
# .el_estimation_choice_labels() / .el_choices_guide()
#
# Input: self - the analysis, for jmvcore's `.()`; options - self$options;
#   labels - named list option -> (value -> label), usually
#   .el_estimation_choice_labels(self) plus analysis-specific entries;
#   extra - further plain paragraphs appended at the end.
# Output: the HTML of the "About your choices" block: an introduction, then
#   one paragraph per option in `labels`, headed "Decision: selected value."
#   and explained by texts.R section "choices", key "<option>_<value>".
#
# Shared by every analysis that estimates an EGA network, so the five
# estimation decisions are explained with the same words everywhere.
# ES: Compartido por todo análisis que estima una red EGA, para que las cinco
# decisiones de estimación se expliquen con las mismas palabras en todos.
# -----------------------------------------------------------------------------
.el_estimation_choice_labels <- function(self) {
    list(
        corr = list(
            auto = .("Automatic (Pearson / polychoric)"), pearson = "Pearson",
            spearman = "Spearman", cosine = .("Cosine")),
        naData = list(
            pairwise = .("Pairwise"), listwise = .("Listwise")),
        model = list(glasso = "GLASSO (EBIC)", TMFG = "TMFG", BGGM = "BGGM"),
        algorithm = list(walktrap = "Walktrap", louvain = "Louvain", leiden = "Leiden"),
        uniMethod = list(
            louvain = "Louvain", expand = .("Expand"),
            LE = .("Leading eigenvalue"))
    )
}

.el_choices_guide <- function(self, options, labels, extra = character(0), bodies = list()) {

    p_style <- "margin: 0.15em 0 0.65em 0; line-height: 1.40;"
    parts <- paste0("<p style=\"", p_style, "\">",
                    .el_html_escape(.el_text(self, "choices", "intro")), "</p>")

    for (option in names(labels)) {
        value <- as.character(options[[option]])
        label <- labels[[option]][[value]]
        if (length(value) == 0 || is.null(label))
            next
        heading <- paste0(.el_text(self, "choices", paste0("h_", option)), ": ", label, ".")
        body <- bodies[[paste0(option, "_", value)]]
        if (is.null(body))
            body <- .el_text(self, "choices", paste0(option, "_", value))
        parts <- c(parts, paste0(
            "<p style=\"", p_style, "\"><strong>", .el_html_escape(heading), "</strong> ",
            .el_html_escape(body), "</p>"))
    }

    for (paragraph in extra)
        parts <- c(parts, paste0("<p style=\"", p_style, "\">", .el_html_escape(paragraph), "</p>"))

    .el_html_block(NULL, parts, raw = TRUE)
}

# -----------------------------------------------------------------------------
# .el_reverse_items()
#
# Input: data - item data frame; items - names of the items to reverse.
# Output: data with those items reversed as observed minimum + observed
#   maximum - score (a 1-5 item becomes 5-1). Other columns are untouched.
# ES: Salida: data con esos ítems invertidos como mínimo observado + máximo
#   observado - puntaje (un ítem 1-5 pasa a 5-1). Las demás columnas no
#   cambian.
# -----------------------------------------------------------------------------
.el_reverse_items <- function(data, items) {

    for (v in intersect(items, names(data))) {
        x <- data[[v]]
        if (all(is.na(x)))
            next
        data[[v]] <- min(x, na.rm = TRUE) + max(x, na.rm = TRUE) - x
    }
    data
}

# -----------------------------------------------------------------------------
# .el_drop_notices()
#
# Input: warnings - messages captured from EGAnet and lavaan.
# Output: the same messages without the purely informative notices whose
#   content the report already explains (Leiden's default objective
#   function, hierEGA marked as experimental, the change of default loading
#   method) and without lavaan's numerical notes on the parameter covariance
#   matrix, which the hierarchical models table reports as a footnote.
# ES: Salida: los mismos mensajes sin los avisos puramente informativos cuyo
#   contenido el informe ya explica (función objetivo por defecto de Leiden,
#   hierEGA marcado como experimental, cambio del método de cargas por
#   defecto) y sin las notas numéricas de lavaan sobre la matriz de
#   covarianzas de los parámetros, que la tabla de modelos jerárquicos
#   informa como nota al pie.
# -----------------------------------------------------------------------------
.el_drop_notices <- function(warnings) {

    patterns <- c("default objective function in the Leiden",
                  "implementation of `hierEGA` is",
                  "default 'loading.method' has changed",
                  "variance-covariance matrix of the estimated parameters")
    keep <- !vapply(warnings, function(w) any(vapply(patterns, grepl, logical(1), x = w, fixed = TRUE)),
                    logical(1))
    unname(warnings[keep])
}

# -----------------------------------------------------------------------------
# .el_edge_list()
#
# Input: network - the estimated network (partial correlations); wc - the
#   dimension of each item (NA for isolated items).
# Output: data frame with a, b (items), w (weight), da, db (their
#   dimensions) and same (TRUE within one dimension), one row per non-zero
#   edge, from the strongest absolute weight to the weakest.
# ES: Salida: un data frame con una fila por arista distinta de cero, de la
#   más fuerte (en valor absoluto) a la más débil.
# -----------------------------------------------------------------------------
.el_edge_list <- function(network, wc) {
    m <- as.matrix(network)
    items <- colnames(m)
    if (is.null(items)) items <- names(wc)
    idx <- which(upper.tri(m) & abs(m) > 1e-12, arr.ind = TRUE)
    if (nrow(idx) == 0)
        return(data.frame(a = character(0), b = character(0), w = numeric(0),
                          da = character(0), db = character(0), same = logical(0)))
    dim_of <- as.character(wc[items])
    out <- data.frame(a = items[idx[, 1]], b = items[idx[, 2]], w = m[idx],
                      da = dim_of[idx[, 1]], db = dim_of[idx[, 2]], stringsAsFactors = FALSE)
    out$same <- ifelse(is.na(out$da) | is.na(out$db), NA, out$da == out$db)
    out[order(-abs(out$w)), , drop = FALSE]
}

# -----------------------------------------------------------------------------
# .el_tag_notices()
#
# Input: warnings - character vector; source - name of the analysis that
#   produced them.
# Output: the same warnings; those about items without a dimension get the
#   source appended after a "@@" marker, which .el_translate_notices() reads.
#   A warning that already has a source keeps it.
# ES: Salida: las mismas advertencias; las de ítems sin dimensión llevan el
#   origen añadido tras una marca "@@", que lee .el_translate_notices(). Una
#   advertencia que ya tiene origen lo conserva.
# -----------------------------------------------------------------------------
.el_tag_notices <- function(warnings, source) {
    if (length(warnings) == 0)
        return(character(0))
    hit <- grepl("did not belong to a dimension", warnings, fixed = TRUE) &
        !grepl("@@", warnings, fixed = TRUE)
    warnings[hit] <- paste0(warnings[hit], "@@", source)
    warnings
}

# -----------------------------------------------------------------------------
# .el_translate_notices()
#
# Input: self - the analysis, for jmvcore's `.()`; warnings - messages left
#   after .el_drop_notices().
# Output: the same messages with the known EGAnet notices rewritten in the
#   language of the analysis. Internal notices about temporary variable names (v1,
#   v2, ...) or an empty network in a unidimensional subsample are left out,
#   because the report already states their consequence.
# ES: Salida: los mismos mensajes, con los avisos conocidos de EGAnet
#   reescritos en el idioma del análisis. Se omiten los avisos internos sobre
#   nombres temporales de variables (v1, v2, ...) o sobre una red vacía en
#   una submuestra unidimensional, porque el informe ya dice su consecuencia.
# -----------------------------------------------------------------------------
.el_translate_notices <- function(self, warnings) {
    out <- character(0)
    for (w in warnings) {
        if (grepl("network input is empty", w, fixed = TRUE))
            next
        m <- regmatches(w, regexec("did not belong to a dimension: (.*?)\\s*Use caution", w))[[1]]
        if (length(m) == 2) {
            items <- sub("\\.(DerivOrd|Ord)[0-9]+$", "", trimws(strsplit(m[2], ",")[[1]]))
            if (all(grepl("^v[0-9]+$", items)))
                next
            source <- if (grepl("@@", w, fixed = TRUE)) sub(".*@@", "", w) else ""
            w <- if (nzchar(source))
                sprintf(.("Items without a dimension in %s, left out of the TEFI calculation: %s."),
                    source, paste(items, collapse = ", "))
            else
                sprintf(.("Items without a dimension, left out of the TEFI calculation: %s."),
                        paste(items, collapse = ", "))
        }
        w <- sub("@@.*$", "", w)
        out <- c(out, w)
    }
    unique(out)
}

# -----------------------------------------------------------------------------
# .el_key_summary()
#
# Input: self - the analysis, for jmvcore's `.()`; key - list with character vectors findings, uncertain and
#   warnings, each a one-sentence line that names its section.
# Output: the HTML of the key findings summary shown at the top of the
#   report: a short introduction and three headed lists. Empty lists say so,
#   so the reader knows they were checked.
# ES: Entrada: self - el análisis, para `.()` de jmvcore; key - lista con los vectores findings, uncertain y
#   warnings, cada uno con líneas de una oración que nombran su sección.
#   Salida: el HTML del resumen de hallazgos que se muestra al inicio del
#   informe: una introducción breve y tres listas con encabezado. Las listas
#   vacías lo dicen, para que el lector sepa que se revisaron.
# -----------------------------------------------------------------------------
.el_key_summary <- function(self, key) {
    txt <- function(k) .el_text(self, "key", k)
    p_style <- "margin: 0.15em 0 0.65em 0; line-height: 1.40;"
    h_style <- "margin: 0.65em 0 0.20em 0; font-weight: bold;"
    section <- function(heading, lines, empty) {
        lines <- unique(lines)
        body <- if (length(lines) > 0) .el_html_list(lines)
                else paste0("<p style=\"", p_style, "\">", .el_html_escape(empty), "</p>")
        paste0("<p style=\"", h_style, "\">", .el_html_escape(heading), "</p>\n", body)
    }
    parts <- c(
        paste0("<p style=\"", p_style, "\">", .el_html_escape(txt("intro")), "</p>"),
        section(txt("h_findings"), key$findings, txt("dims_none")),
        section(txt("h_uncertain"), key$uncertain, txt("none_uncertain")),
        section(txt("h_warnings"), key$warnings, txt("none_warnings")))
    .el_html_block(txt("title"), parts, raw = TRUE)
}

# -----------------------------------------------------------------------------
# .el_notice()
#
# Input: self - the analysis; near - name of the result the notice belongs
#   to; content - plain text, already translated; error - TRUE when the
#   section produced nothing (jamovi's ERROR style), FALSE for a warning;
#   before - TRUE to place the notice above `near` instead of below it.
# Output: the jmvcore::Notice, inserted in the results next to `near`.
#
# A section that fails or does not apply keeps its tables and plots in
# place and says why with a native jamovi notice, instead of hiding them,
# so the layout does not jump while options change (jamovi's review,
# 2026). Each notice gets a unique name within the analysis.
# ES: Una sección que falla o no aplica mantiene sus tablas y gráficos en su
# sitio y explica el motivo con un aviso nativo de jamovi, en vez de
# ocultarlos, para que el diseño no salte mientras cambian las opciones
# (revisión de jamovi, 2026). Cada aviso tiene un nombre único en el
# análisis.
# -----------------------------------------------------------------------------
.el_notice <- function(self, near, content, error = TRUE, before = FALSE) {
    items <- self$results$items
    names_now <- vapply(items, function(item) item$name, character(1))
    base <- paste0(near, "Notice")
    name <- base
    k <- 1
    while (name %in% names_now) {
        k <- k + 1
        name <- paste0(base, k)
    }
    notice <- jmvcore::Notice$new(
        self$options,
        name = name,
        type = if (isTRUE(error)) jmvcore::NoticeType$ERROR else jmvcore::NoticeType$WARNING,
        content = paste(content, collapse = " "))
    pos <- match(near, names_now)
    index <- if (is.na(pos)) 1 else if (isTRUE(before)) pos else pos + 1
    self$results$insert(index, notice)
    invisible(notice)
}
