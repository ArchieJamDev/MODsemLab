# -----------------------------------------------------------------------------
# MODsemLab
# A jamovi module for latent moderation in covariance-based structural
# equation modeling, with evidence-based methodological guidance.
#
# Copyright (C) 2027 Arquímedes De León Chacón Chacón
#
# This file is part of MODsemLab, licensed under the GNU Affero General Public
# License, version 3 or later. See https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# Shared helpers.
# ES: Funciones auxiliares compartidas.
#
# Description
#   Small functions used by more than one part of the module, adapted from
#   PLSsemLab with the prefix `.mo_`: translation, Markdown, capture of lavaan
#   messages, jamovi notices, detection of missing-data codes and loops.
#
# ES: Descripción
#   Funciones pequeñas que usa más de una parte del módulo, adaptadas de
#   PLSsemLab con el prefijo `.mo_`: traducción, Markdown, captura de mensajes
#   de lavaan, avisos de jamovi, códigos de perdidos y ciclos.
# -----------------------------------------------------------------------------

# Separator of the two constructs of an interaction, as shown in every table.
# ES: Separador de los dos constructos de una interacción en las tablas.
.MO_X <- " \u00d7 "
.MO_ARROW <- " \u2192 "

# Translator of this run; jamovi sends its language with every run.
# ES: Traductor de esta ejecución; jamovi envía su idioma en cada una.
.mo_lang <- function(options) {
    lang <- new.env(parent = emptyenv())
    lang$tr <- function(text) {
        if (is.null(text) || length(text) != 1 || is.na(text) || !nzchar(text))
            return(text)
        tryCatch(options$translate(text), error = function(e) text)
    }
    lang$texts <- NULL
    lang
}

# Markdown builders for the Text results.
# ES: Constructores de Markdown para los resultados Text.
.mo_md_escape <- function(x) {
    x <- gsub("\\", "\\\\", as.character(x), fixed = TRUE)
    x <- gsub("([*_~`\\[\\]|])", "\\\\\\1", x, perl = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub("\r?\n", " ", x, perl = TRUE)
    x <- sub("^(\\s*)([0-9]+)([.)])", "\\1\\2\\\\\\3", x, perl = TRUE)
    sub("^(\\s*)([-+#>])", "\\1\\\\\\2", x, perl = TRUE)
}

.mo_md_strong <- function(x) paste0("**", .mo_md_escape(x), "**")

.mo_md_block <- function(paragraphs, title = NULL) {
    body <- paste0(.mo_md_escape(paragraphs), collapse = "\n\n")
    if (!is.null(title)) body <- paste0(.mo_md_strong(title), "\n\n", body)
    body
}

.mo_md_list <- function(items, ordered = FALSE) {
    items <- .mo_md_escape(items)
    paste0(if (ordered) paste0(seq_along(items), ". ") else "- ", items, collapse = "\n")
}

.mo_md_join <- function(...) paste(Filter(nzchar, c(...)), collapse = "\n\n")

# jamovi's restart signal is not an error of the analysis: it must pass through.
# ES: La señal de reinicio de jamovi no es un error del análisis: debe pasar.
.mo_is_restart <- function(e) identical(e$code, "restart")

# Value, error and warnings of a lavaan call, without console output.
# ES: Valor, error y advertencias de una llamada a lavaan, sin salida de consola.
.mo_capture <- function(expr) {
    warnings <- character(0)
    value <- NULL
    utils::capture.output(
        value <- withCallingHandlers(
            tryCatch(expr, error = function(e) {
                if (.mo_is_restart(e)) stop(e)
                structure(list(message = conditionMessage(e)), class = "mo_error")
            }),
            warning = function(w) {
                warnings <<- c(warnings, trimws(gsub("[[:space:]]+", " ", conditionMessage(w))))
                invokeRestart("muffleWarning")
            }
        )
    )
    if (inherits(value, "mo_error"))
        return(list(value = NULL, error = trimws(gsub("[[:space:]]+", " ", value$message)),
                    warnings = unique(warnings)))
    list(value = value, error = NULL, warnings = unique(warnings))
}

# One jamovi notice per message at the top of the results.
# ES: Un aviso de jamovi por mensaje, arriba de los resultados.
.mo_insert_notices <- function(results, options, messages, type = jmvcore::NoticeType$WARNING,
                               prefix = ".latentmodNote") {
    messages <- unique(trimws(messages[nzchar(trimws(messages))]))
    for (k in rev(seq_along(messages)))
        results$insert(1, jmvcore::Notice$new(options, name = paste0(prefix, k),
                                              type = type, content = messages[k]))
    invisible(NULL)
}

# The constructs of one loop in order, or NULL: UCA and CA need a recursive model.
# ES: Los constructos de un ciclo en orden, o NULL.
.mo_find_loop <- function(paths) {
    adj <- split(paths$to, paths$from)
    state <- list()
    stack <- character(0)
    found <- NULL
    visit <- function(node) {
        if (!is.null(found)) return(invisible())
        state[[node]] <<- 1
        stack <<- c(stack, node)
        for (nxt in adj[[node]]) {
            if (identical(state[[nxt]], 1)) {
                found <<- c(stack[match(nxt, stack):length(stack)], nxt)
                return(invisible())
            }
            if (is.null(state[[nxt]])) visit(nxt)
            if (!is.null(found)) return(invisible())
        }
        stack <<- stack[-length(stack)]
        state[[node]] <<- 2
    }
    for (node in unique(paths$from))
        if (is.null(state[[node]]) && is.null(found)) visit(node)
    found
}

# First usual missing-data code far outside the range of the other values, or NULL.
# ES: Primer código habitual de perdidos muy fuera del rango de los demás valores.
.mo_sentinel <- function(x) {
    x <- x[is.finite(x)]
    for (code in c(-99, -999, -9, 99, 999, 9999)) {
        hit <- x == code
        if (!any(hit) || all(hit))
            next
        other <- x[!hit]
        low <- min(other); high <- max(other)
        width <- max(high - low, 1)
        if (code < low - width || code > high + width)
            return(list(code = code, count = sum(hit), low = low, high = high))
    }
    NULL
}

