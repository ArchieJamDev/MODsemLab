# -----------------------------------------------------------------------------
# MODsemLab
# A jamovi module for latent moderation in covariance-based structural
# equation modeling, with evidence-based methodological guidance.
#
# Copyright (C) 2027 Arquímedes De León Chacón Chacón
#
# This file is part of MODsemLab, licensed under the GNU General Public
# License, version 3 or later. See https://www.gnu.org/licenses/.
# -----------------------------------------------------------------------------

# -----------------------------------------------------------------------------
# From the panel to the model.
# ES: Del panel al modelo.
#
# Description
#   Reads the construct boxes, the structural rows and the quadratic effects,
#   validates them with messages that name the construct at fault, and prepares
#   the data. Constructs get internal names (C1, C2, ...), so any name the user
#   writes is safe. A construct with one indicator enters as an observed
#   variable, without measurement error correction.
#
# ES: Descripción
#   Lee las cajas de constructos, las filas estructurales y los efectos
#   cuadráticos, los valida con mensajes que nombran el constructo con
#   problemas y prepara los datos. Los constructos reciben nombres internos.
#   Un constructo con un solo indicador entra como variable observada.
# -----------------------------------------------------------------------------

# Output: list(labels, vars, ids, paths, terms, unused). paths: one row per
# predictor (from, to, kind, x, m), with labels; terms: the interactions and
# quadratic effects among them. The first construct of an interaction is the
# predictor and the second the moderator, as the term was built in the panel.
# ES: Salida: el modelo con etiquetas. El primer constructo de una interacción
# es el predictor y el segundo el moderador, en el orden del panel.
.mo_read_model <- function(options) {
    labels <- character(0)
    vars <- list()
    for (item in options$constructs) {
        v <- as.character(unlist(item$vars))
        if (!length(v)) next
        labels <- c(labels, trimws(if (is.null(item$label)) "" else as.character(item$label)))
        vars[[length(vars) + 1]] <- v
    }
    # the rows of the panel follow the constructs with a name, without repeats
    # ES: las filas del panel siguen a los constructos con nombre, sin repetir
    rows <- unique(labels[nzchar(labels)])
    paths <- data.frame(from = character(0), to = character(0), kind = character(0),
                        x = character(0), m = character(0), stringsAsFactors = FALSE)
    add <- function(parts, to) {
        kind <- if (length(parts) == 1) "main" else if (length(parts) > 2) "higher"
                else if (parts[1] == parts[2]) "quadratic" else "interaction"
        from <- if (kind == "quadratic") paste0(parts[1], "\u00b2") else paste(parts, collapse = .MO_X)
        same <- paths$to == to & vapply(seq_len(nrow(paths)), function(i)
            setequal(c(paths$x[i], paths$m[i]), c(parts[1], parts[length(parts)])) && paths$kind[i] == kind, TRUE)
        if (any(same)) return()
        paths[nrow(paths) + 1, ] <<- list(from, to, kind, parts[1], parts[length(parts)])
    }
    for (i in seq_along(options$structural)) {
        if (i > length(rows)) break
        for (term in options$structural[[i]]) {
            term <- as.character(unlist(term))
            if (length(term)) add(term, rows[i])
        }
    }
    for (term in options$quadratic) {
        key <- as.character(unlist(term))[1]
        main <- paths[paths$kind == "main", , drop = FALSE]
        hit <- which(paste0(main$from, .MO_ARROW, main$to) == key)
        if (length(hit)) add(rep(main$from[hit[1]], 2), main$to[hit[1]])
    }
    if (isTRUE(options$swapRoles)) {
        k <- paths$kind == "interaction"
        paths[k, c("x", "m")] <- paths[k, c("m", "x")]
    }
    used <- labels %in% c(paths$x, paths$m, paths$to)
    list(labels = labels, vars = vars, paths = paths, used = used,
         terms = paths[paths$kind %in% c("interaction", "quadratic"), , drop = FALSE])
}

# The model can be estimated: two constructs, paths and something nonlinear.
# ES: El modelo ya se puede estimar.
.mo_ready <- function(model) length(model$labels) >= 2 && any(model$paths$kind != "main")

# Category A messages; empty when the model is valid.
# ES: Mensajes de Categoría A; vacío si el modelo es válido.
.mo_validate_model <- function(model, lang) {
    txt <- function(key) .mo_text(lang, "errors", key)
    say <- function(key, x) vapply(x, function(v) sprintf(txt(key), v), "")
    lab <- model$labels
    errors <- c(if (any(!nzchar(lab))) txt("no_name"),
                say("duplicated", unique(lab[duplicated(lab) & nzchar(lab)])))
    used <- unlist(model$vars)
    errors <- c(errors, say("twice", unique(used[duplicated(used)])))
    if (length(errors)) return(unname(errors))
    p <- model$paths
    errors <- c(errors, say("unknown", setdiff(c(p$x, p$m), lab)),
                say("order", p$from[p$kind == "higher"]),
                say("self", unique(p$to[p$kind == "main" & p$x == p$to])))
    for (i in which(p$kind == "interaction")) {
        if (p$to[i] %in% c(p$x[i], p$m[i])) {
            errors <- c(errors, sprintf(txt("interaction_self"), p$from[i], p$to[i]))
            next
        }
        gap <- setdiff(c(p$x[i], p$m[i]), p$from[p$to == p$to[i]])
        if (length(gap))
            errors <- c(errors, sprintf(txt("interaction_main"), p$from[i], p$to[i],
                                        paste(gap, collapse = ", "), p$to[i]))
    }
    if (length(errors)) return(unname(errors))
    loop <- .mo_find_loop(p[p$kind == "main", c("from", "to")])
    if (!is.null(loop)) errors <- sprintf(txt("loop"), paste(loop, collapse = .MO_ARROW))
    unname(errors)
}

# Constructs that SAM cannot use: it needs three indicators to estimate each
# measurement model on its own.
# ES: Constructos que SAM no puede usar: necesita tres indicadores.
.mo_sam_short <- function(model) model$labels[model$used & lengths(model$vars) == 2]

# Numeric data of the constructs in use, with Category A messages.
# ES: Datos numéricos de los constructos en uso, con mensajes de Categoría A.
.mo_prepare_data <- function(data, model, missing, lang) {
    txt <- function(key) .mo_text(lang, "errors", key)
    errors <- character(0)
    out <- data.frame(row.names = seq_len(nrow(data)))
    for (v in unlist(model$vars[model$used])) {
        x <- data[[v]]
        if (is.factor(x)) x <- jmvcore::toNumeric(x)
        if (!is.numeric(x)) { errors <- c(errors, sprintf(txt("not_numeric"), v)); next }
        x <- as.numeric(x)
        if (length(unique(x[is.finite(x)])) <= 1) { errors <- c(errors, sprintf(txt("constant"), v)); next }
        s <- .mo_sentinel(x)
        if (!is.null(s))
            errors <- c(errors, sprintf(txt("sentinel"), v, s$count, format(s$code), format(s$low), format(s$high)))
        out[[v]] <- x
    }
    res <- list(errors = errors, total = nrow(data), incomplete = 0L, empty = 0L)
    if (length(errors)) return(res)
    res$n_missing <- vapply(out, function(x) sum(is.na(x)), 0L)
    complete <- stats::complete.cases(out)
    empty <- rowSums(!is.na(out)) == 0
    res$incomplete <- sum(!complete)
    res$data <- if (missing == "fiml") out[!empty, , drop = FALSE] else out[complete, , drop = FALSE]
    res$used <- nrow(res$data)
    if (res$used < 10) res$errors <- sprintf(txt("few_cases"), res$used)
    res
}

# What the engine needs: data, constructs and paths with internal names.
# ES: Lo que necesita el motor: datos, constructos y rutas con nombres internos.
.mo_engine_input <- function(model, data) {
    ids <- stats::setNames(paste0("C", seq_along(model$labels)), model$labels)
    single <- lengths(model$vars) == 1 & model$used
    multi <- lengths(model$vars) > 1 & model$used
    for (i in which(single)) names(data)[match(model$vars[[i]], names(data))] <- ids[[i]]
    # one spelling per product, whatever the order in which it was dragged
    # ES: una sola escritura por producto, sin importar el orden
    p <- model$paths
    term <- vapply(seq_len(nrow(p)), function(i) {
        parts <- unname(ids[if (p$kind[i] == "main") p$x[i] else c(p$x[i], p$m[i])])
        paste(parts[order(match(parts, ids))], collapse = ":")
    }, "")
    list(data = data, ids = ids, term = term,
         constructs = stats::setNames(model$vars[multi], ids[multi]),
         paths = lapply(split(term, factor(unname(ids[p$to]), unique(unname(ids[p$to])))), unname))
}
