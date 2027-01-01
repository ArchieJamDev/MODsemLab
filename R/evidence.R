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
# Evidence about each interaction.
# ES: Evidencia sobre cada interacción.
#
# Description
#   Test of each nonlinear term against the model without it, share of cases
#   in the Johnson-Neyman regions, predicted curves, comparison of the
#   methods, bootstrap, diagnostics and the equivalent R code.
#
# ES: Descripción
#   Prueba de cada término no lineal frente al modelo sin él, proporción de
#   casos en las regiones de Johnson-Neyman, curvas predichas, comparación de
#   los métodos, bootstrap, diagnósticos y el código R equivalente.
# -----------------------------------------------------------------------------

.MO_FITTING <- c("chisq", "df", "pvalue", "cfi", "tli", "rmsea", "rmsea.ci.lower", "rmsea.ci.upper", "srmr")

# Fit indices; the robust version when the estimator is MLR.
# ES: Índices de ajuste; la versión robusta cuando el estimador es MLR.
.mo_fit_indices <- function(m) {
    fit <- m$fit
    if (m$method == "sam") {
        # SAM estimates measurement and structure apart; what the data can
        # contradict here is the measurement model, so its fit is the one shown.
        # ES: SAM estima medida y estructura por separado; se muestra el ajuste
        # del modelo de medida.
        lines <- grep("=~", strsplit(m$syntax, "\n", fixed = TRUE)[[1]], fixed = TRUE, value = TRUE)
        fit <- lavaan::cfa(paste(lines, collapse = "\n"), m$data, estimator = "MLR")
    }
    fm <- lavaan::fitMeasures(fit)
    pick <- function(name) {
        for (n in paste0(name, c(".scaled", "")))
            if (n %in% names(fm) && is.finite(fm[[n]])) return(fm[[n]])
        NA_real_
    }
    robust <- function(name) {
        n <- paste0(name, ".robust")
        if (n %in% names(fm) && is.finite(fm[[n]])) fm[[n]] else pick(name)
    }
    list(chisq = pick("chisq"), df = pick("df"), p = pick("pvalue"), cfi = robust("cfi"), tli = robust("tli"),
         rmsea = robust("rmsea"), lower = robust("rmsea.ci.lower"), upper = robust("rmsea.ci.upper"),
         srmr = pick("srmr"))
}

# One nonlinear term against the same model with its coefficient at zero: the
# product indicators stay in both models, so the models are nested.
# ES: Un término no lineal frente al mismo modelo con su coeficiente en cero:
# los indicadores producto siguen en ambos, así que son modelos anidados.
.mo_term_test <- function(m, y, term) {
    label <- .mo_coef(m, y, term)
    r2 <- function(fit) unname(lavaan::lavInspect(fit, "r2")[m$names[[y]]])
    if (m$method == "sam") {
        # no likelihood ratio in SAM: Wald test, and R2 without the term
        # ES: SAM no tiene razón de verosimilitud: prueba de Wald
        part <- paste0(label, "*", m$names[[term]])
        h0 <- .mo_estimate(m, sub(paste0(" + ", part), "", m$syntax, fixed = TRUE))
        w <- lavaan::coef(m$fit)[[label]]^2 / unclass(lavaan::vcov(m$fit))[label, label]
        test <- list(chisq = w, df = 1L, p = stats::pchisq(w, 1, lower.tail = FALSE))
    } else {
        h0 <- .mo_estimate(m, paste0(m$syntax, "\n", label, " == 0"))
        lrt <- lavaan::lavTestLRT(h0, m$fit)
        test <- list(chisq = lrt[["Chisq diff"]][2], df = lrt[["Df diff"]][2], p = lrt[["Pr(>Chisq)"]][2])
    }
    with <- r2(m$fit); without <- r2(h0)
    # R2 can drop a hair when the term adds nothing: the coefficients move too
    # ES: R2 puede bajar una pizca si el término no aporta: los demás
    # coeficientes también se mueven
    gain <- max(with - without, 0)
    c(test, list(with = with, without = without, delta = gain, f2 = gain / (1 - with)))
}

# Values of a construct for each case, centred: factor scores, or the observed
# variable. Used only to describe where the cases are.
# ES: Valores de un constructo por caso, centrados: puntuaciones factoriales o
# la variable observada. Solo describen dónde están los casos.
.mo_scores <- function(m, name, latent = NULL) {
    v <- m$names[[name]]
    s <- if (!is.null(latent) && v %in% colnames(latent)) latent[, v] else m$data[[v]]
    s <- as.numeric(s)
    s[is.finite(s)] - mean(s[is.finite(s)])
}

# Significance of the slope at the moderator values v, given .mo_jn().
# ES: Significación de la pendiente en los valores v del moderador.
.mo_in_region <- function(jn, v) switch(jn$region,
    always = rep(TRUE, length(v)), never = rep(FALSE, length(v)),
    above = v > jn$limits[1], below = v < jn$limits[1],
    outside = v < jn$limits[1] | v > jn$limits[2],
    within = v > jn$limits[1] & v < jn$limits[2])

# Predicted outcome (centred, other predictors at their mean) over the values
# xs of the predictor at each value zs of the moderator, with its interval.
# ES: Resultado predicho (centrado, demás predictores en su media).
.mo_curve <- function(m, x, z, y, xs, zs, level = .95) {
    cf <- lavaan::coef(m$fit)
    V <- unclass(lavaan::vcov(m$fit))
    q <- stats::qnorm(1 - (1 - level) / 2)
    terms <- m$paths[[y]]
    grid <- if (x == z) data.frame(x = xs, z = xs) else expand.grid(x = xs, z = zs)
    parts <- strsplit(terms, ":", fixed = TRUE)
    value <- function(name) if (name == x) grid$x else if (name == z) grid$z else 0 * grid$x
    G <- vapply(parts, function(e) Reduce(`*`, lapply(e, value)), numeric(nrow(grid)))
    G <- matrix(G, nrow = nrow(grid))
    l <- .mo_coef(m, y, terms)
    fit <- as.vector(G %*% cf[l])
    se <- sqrt(pmax(rowSums((G %*% V[l, l]) * G), 0))
    data.frame(x = grid$x, level = grid$z, y = fit, lower = fit - q * se, upper = fit + q * se)
}

# The slope of x on y along the values zs of the moderator.
# ES: La pendiente de x sobre y a lo largo del moderador.
.mo_slope_line <- function(m, x, z, y, zs, level = .95) {
    s <- .mo_slope_parts(m, x, z, y)
    q <- stats::qnorm(1 - (1 - level) / 2)
    est <- s$b[1] + s$b[2] * zs
    se <- sqrt(s$V[1, 1] + zs^2 * s$V[2, 2] + 2 * zs * s$V[1, 2])
    data.frame(z = zs, est = est, lower = est - q * se, upper = est + q * se)
}

# Bootstrap of the structural coefficients: the product indicators are rebuilt
# in every resample, because their centring is part of the method.
# ES: Bootstrap de los coeficientes: los indicadores producto se rehacen en
# cada remuestra, porque su centrado es parte del método.
.mo_bootstrap <- function(input, method, reps, seed, args, tick = function() NULL) {
    old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
    on.exit(if (is.null(old)) suppressWarnings(rm(".Random.seed", envir = globalenv()))
            else assign(".Random.seed", old, globalenv()))
    set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
    n <- nrow(input$data)
    rows <- lapply(seq_len(reps), function(i) sample.int(n, n, TRUE))
    args$estimator <- "ML"
    draws <- NULL
    for (r in rows) {
        tick()
        fit <- suppressWarnings(tryCatch(
            do.call(.mo_fit, c(list(input$data[r, , drop = FALSE], input$constructs, input$paths, method,
                                    se = "none", test = "none", baseline = FALSE), args)),
            error = function(e) if (.mo_is_restart(e)) stop(e)))
        if (is.null(fit) || !lavaan::lavInspect(fit$fit, "converged")) next
        b <- lavaan::coef(fit$fit)
        draws <- rbind(draws, b[grepl("^b_", names(b))])
    }
    draws
}

# Skewness and excess kurtosis; values far from 0 are the reason to prefer a
# robust estimator.
# ES: Asimetría y curtosis en exceso; valores lejos de 0 justifican un
# estimador robusto.
.mo_shape <- function(x) {
    x <- x[is.finite(x)]
    z <- (x - mean(x)) / sqrt(mean((x - mean(x))^2))
    c(skew = mean(z^3), kurtosis = mean(z^4) - 3)
}

# A list of elements in lines of up to 88 characters, so that the PDF of jamovi
# does not cut them; a line only breaks after a separator.
# ES: Una lista en líneas de hasta 88 caracteres, para que el PDF de jamovi no
# las corte; una línea solo se parte después de un separador.
.mo_code_lines <- function(open, items, sep, close = "") {
    items <- paste0(items, c(rep(sep, length(items) - 1), close))
    out <- open
    for (item in items) {
        last <- length(out)
        if (nchar(paste0(out[last], item)) > 88 && nzchar(trimws(out[last])) && !identical(out[last], open))
            out[last + 1] <- paste0("    ", item)
        else out[last] <- paste0(out[last], item)
    }
    paste(sub(" +$", "", out), collapse = "\n")
}

# R code that reproduces the estimation with lavaan alone, from `data`.
# ES: Código R que reproduce la estimación solo con lavaan, a partir de `data`.
.mo_code <- function(m, model, input, note) {
    q <- function(x) encodeString(x, quote = '"')
    source <- stats::setNames(unlist(model$vars[model$used]), unlist(model$vars[model$used]))
    for (i in which(lengths(model$vars) == 1 & model$used))
        names(source)[match(model$vars[[i]], source)] <- input$ids[[i]]
    own <- m$names[names(m$names) %in% names(source)]
    used <- unname(own)
    syntax <- vapply(strsplit(m$syntax, "\n", fixed = TRUE)[[1]], function(l)
        .mo_code_lines("", strsplit(l, " + ", fixed = TRUE)[[1]], " + "), "", USE.NAMES = FALSE)
    label <- function(id) names(input$ids)[match(id, input$ids)]
    lat <- names(input$constructs)
    prods <- setdiff(names(m$data), used)
    pairs <- strsplit(prods, "x", fixed = TRUE)
    lines <- c(paste("#", note), "library(lavaan)", "",
               .mo_code_lines("d <- data[c(", q(unname(source[names(own)])), ", ", ")]"),
               .mo_code_lines("names(d) <- c(", q(used), ", ", ")"),
               paste0("# ", m$names[lat], " = ", label(lat)), "")
    if (is.null(m$args$missing)) lines <- c(lines, "d <- na.omit(d)")
    if (m$method == "sam")
        return(paste(c(lines, "d[] <- scale(d, scale = FALSE)", "", "model <- '", syntax, "'", "",
                       "fit <- sam(model, d, sam.method = \"local\", se = \"local\")",
                       "summary(fit, rsquare = TRUE)"), collapse = "\n"))
    lines <- c(lines, "cen <- as.data.frame(scale(d, scale = FALSE))",
               vapply(seq_along(prods), function(i)
                   sprintf("d$%s <- cen$%s * cen$%s", prods[i], pairs[[i]][1], pairs[[i]][2]), ""))
    if (m$method == "dblcent")
        lines <- c(lines, .mo_code_lines("p <- c(", q(prods), ", ", ")"),
                   "d[p] <- scale(d[p], scale = FALSE)")
    if (m$method == "rca") for (t in names(m$products)) {
        pr <- m$products[[t]]
        lines <- c(lines, .mo_code_lines("p <- c(", q(pr$p), ", ", ")"),
                   .mo_code_lines("d[p] <- residuals(lm(as.matrix(d[p]) ~ ", unique(c(pr$a, pr$b)), " + ", ","),
                   "    d, na.action = na.exclude))")
    }
    args <- vapply(names(m$args), function(a) paste0(", ", a, " = ", q(m$args[[a]])), "")
    paste(c(lines, "", "model <- '", syntax, "'", "",
            paste0("fit <- sem(model, d", paste(args, collapse = ""), ")"),
            "summary(fit, fit.measures = TRUE, rsquare = TRUE)"), collapse = "\n")
}
