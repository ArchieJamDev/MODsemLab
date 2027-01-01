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
# Latent Moderation: the analysis class.
# ES: Moderación latente: la clase del análisis.
#
# Workflow
#   .init() lays out every row from the options alone; .run() validates,
#   estimates with .mo_fit() and fills the results. jamovi runs .init() with
#   the header of the data only, so nothing there reads values.
#
# ES: Flujo
#   .init() arma las filas solo con las opciones; .run() valida, estima con
#   .mo_fit() y llena los resultados.
# -----------------------------------------------------------------------------

.MO_REPORT <- c("interpretation", "diagram", "modelSection", "structuralSection", "moderationSection",
                "compareSection", "diagnosticsSection", "methodsText", "code")
.MO_CITE <- list(dblcent = list(ref = "lin_2010", text = "Lin et al., 2010"), rca = list(ref = "little_2006", text = "Little et al., 2006"),
                 uca = list(ref = "marsh_2004", text = "Marsh et al., 2004"), ca = list(ref = "algina_2001", text = "Algina & Moulder, 2001"),
                 sam = list(ref = "rosseel_2025", text = "SAM; Rosseel et al., 2025"))
.MO_GUIDES <- list(model = c("modelSection", "modelGuide"), paths = c("structuralSection", "pathsGuide"),
                   test = c("moderationSection", "testGuide"), slopes = c("moderationSection", "slopesGuide"),
                   jn = c("moderationSection", "jnGuide"), compare = c("compareSection", "compareGuide"))

.mo_p <- function(p) if (is.na(p)) "= ?" else if (p < .001) "< .001" else paste("=", sub("^0", "", sprintf("%.3f", p)))
# A small value gets one more decimal before it is shown as zero, and a zero
# never has a sign. ES: un valor pequeño recibe un decimal más antes de
# mostrarse como cero, y un cero nunca lleva signo.
.mo_num <- function(x, digits = 2) {
    if (isTRUE(x != 0 && abs(x) < .5 * 10^-digits)) digits <- digits + 1
    sub("^-(0[.]?0*)$", "\\1", formatC(x, format = "f", digits = digits))
}
.mo_valid <- function(x, low, high) length(x) == 1 && is.finite(x) && x >= low && x <= high

latentmodClass <- if (requireNamespace("jmvcore", quietly = TRUE)) R6::R6Class(
    "latentmodClass",
    inherit = latentmodBase,
    private = list(

        .model = NULL,
        .drawn = NULL,
        .lang = NULL,
        .warn = NULL,
        .info = NULL,

        .txt = function(section, key) {
            if (is.null(private$.lang)) private$.lang <- .mo_lang(self$options)
            .mo_text(private$.lang, section, key)
        },

        .level = function() if (.mo_valid(self$options$ciLevel, .5, .999)) self$options$ciLevel else .95,
        .probe = function() if (.mo_valid(self$options$probeSd, .1, 3)) self$options$probeSd else 1,
        .reps = function() if (.mo_valid(self$options$bootReps, 100, 10000)) self$options$bootReps else 1000L,

        # "X on Y, moderated by M"
        .effect = function(t) {
            if (t$kind == "quadratic") sprintf(private$.txt("labels", "effect_quadratic"), t$x, t$to, t$x)
            else sprintf(private$.txt("labels", "effect"), t$x, t$to, t$m)
        },

        .term = function(i) as.list(private$.model$terms[i, ]),

        .init = function() {
            model <- private$.model <- .mo_read_model(self$options)
            if (!.mo_ready(model)) {
                # a group counts as visible while any of its items is
                # ES: un grupo cuenta como visible mientras lo sea algún ítem
                for (name in .MO_REPORT) {
                    item <- self$results$get(name)
                    item$setVisible(FALSE)
                    if (inherits(item, "Group"))
                        for (child in item$itemNames) item$get(child)$setVisible(FALSE)
                }
                return()
            }
            self$results$intro$setVisible(FALSE)
            if (length(.mo_validate_model(model, private$.language()))) return()
            if (self$options$pathDiagram) {
                look <- .mo_diagram_look(self$options)
                d <- private$.drawn <- .mo_diagram_nodes(model, look)
                self$results$diagram$setSize(round(d$width * look$scale), round((d$height + d$top + d$bottom) * look$scale))
            }
            private$.initModel(model)
            private$.initModeration(model)
        },

        .language = function() {
            private$.txt("labels", "mean")
            private$.lang
        },

        .initModel = function(model) {
            section <- self$results$modelSection
            paths <- model$paths
            for (i in which(model$used)) {
                name <- model$labels[i]
                single <- length(model$vars[[i]]) == 1
                own <- paths[paths$to == name, ]
                section$model$addRow(rowKey = name, values = list(
                    construct = name, indicators = paste(model$vars[[i]], collapse = ", "),
                    role = private$.txt("labels", if (single) "observed" else "latent"),
                    predictors = paste(own$from[order(match(own$kind, c("main", "interaction", "quadratic")))], collapse = ", ")))
                if (!single) for (v in model$vars[[i]])
                    section$loadings$addRow(rowKey = v, values = list(construct = name, indicator = v))
                for (v in model$vars[[i]])
                    self$results$diagnosticsSection$shape$addRow(rowKey = v, values = list(variable = v))
            }
            if (!any(lengths(model$vars) > 1 & model$used)) section$loadings$setVisible(FALSE)
            level <- sprintf("%s%% CI", format(100 * private$.level()))
            tables <- list(self$results$structuralSection$paths, self$results$moderationSection$slopes,
                           self$results$compareSection$compare)
            for (table in tables) for (column in c("lower", "upper"))
                table$getColumn(column)$setSuperTitle(level)
            table <- self$results$structuralSection$paths
            table$setRefs(c(.MO_CITE[[self$options$method]]$ref, "wen_2010"))
            paths <- paths[order(match(paths$to, model$labels), match(paths$kind, c("main", "interaction", "quadratic"))), ]
            for (i in seq_len(nrow(paths)))
                table$addRow(rowKey = paste(paths$to[i], paths$from[i], sep = "\r"),
                             values = list(to = paths$to[i], from = paths$from[i]))
        },

        .initModeration = function(model) {
            section <- self$results$moderationSection
            sd <- format(private$.probe())
            levels <- c(sprintf(private$.txt("labels", "low"), sd), private$.txt("labels", "mean"),
                        sprintf(private$.txt("labels", "high"), sd), private$.txt("labels", "difference"))
            for (i in seq_len(nrow(model$terms))) {
                t <- private$.term(i)
                effect <- private$.effect(t)
                section$test$addRow(rowKey = i, values = list(to = t$to, term = t$from))
                for (j in 1:4)
                    section$slopes$addRow(rowKey = paste(i, j), values = list(effect = effect, level = levels[j]))
                section$jn$addRow(rowKey = i, values = list(effect = effect))
                section$slopesPlots$addItem(key = effect)
                section$jnPlots$addItem(key = effect)
                for (method in .MO_METHODS)
                    self$results$compareSection$compare$addRow(rowKey = paste(i, method), values = list(
                        effect = paste0(t$from, .MO_ARROW, t$to), method = private$.txt("labels", method)))
            }
            self$results$compareSection$comparePlot$setSize(560, 120 + 170 * nrow(model$terms))
        },

        .run = function() {
            model <- private$.model
            if (!.mo_ready(model)) {
                # a repeated name takes its row away, so it must be said here
                # ES: un nombre repetido quita su fila: hay que decirlo aquí
                twice <- unique(model$labels[duplicated(model$labels)])
                if (length(twice)) jmvcore::reject(sprintf(private$.txt("errors", "duplicated"), twice[1]))
                return(private$.fillIntro(model))
            }
            lang <- private$.language()
            errors <- .mo_validate_model(model, lang)
            if (length(errors)) jmvcore::reject(paste(errors, collapse = "\n"))
            sam <- self$options$method == "sam"
            if (sam && length(.mo_sam_short(model)))
                jmvcore::reject(sprintf(private$.txt("errors", "sam_indicators"), paste(.mo_sam_short(model), collapse = ", ")))
            if (sam && !any(lengths(model$vars) > 2 & model$used)) jmvcore::reject(private$.txt("errors", "sam_latent"))
            # SAM has no standard errors with FIML, so it always uses complete cases
            # ES: SAM no da errores estándar con FIML: usa siempre casos completos
            missing <- if (sam) "listwise" else self$options$missing
            prep <- .mo_prepare_data(self$data, model, missing, lang)
            if (length(prep$errors)) jmvcore::reject(paste(prep$errors, collapse = "\n"))
            input <- .mo_engine_input(model, prep$data)
            args <- list(estimator = self$options$estimator)
            if (missing == "fiml") args$missing <- "fiml"

            private$.checkpoint()
            r <- .mo_capture(do.call(.mo_fit, c(list(input$data, input$constructs, input$paths, self$options$method), args)))
            if (!is.null(r$error)) jmvcore::reject(sprintf(private$.txt("errors", "estimation"), r$error))
            m <- r$value
            if (!lavaan::lavInspect(m$fit, "converged")) jmvcore::reject(private$.txt("errors", "no_convergence"))

            private$.notes(model, prep, m, r$warnings)
            fit <- private$.fillModel(model, input, m, prep)
            boot <- private$.runBootstrap(input, args)
            private$.fillPaths(model, input, m, boot)
            private$.fillDiagram(model, input, m)
            evidence <- private$.fillModeration(model, input, m)
            evidence$compare <- private$.fillCompare(model, input, args, m)
            private$.fillReport(model, input, m, prep, fit, evidence, boot)
            .mo_insert_notices(self$results, self$options, private$.warn)
        },

        .fillIntro = function(model) {
            need <- if (length(model$labels) < 2) "need_constructs"
                    else if (!nrow(model$paths)) "need_paths" else "need_term"
            txt <- function(key) private$.txt("intro", key)
            self$results$intro$setContent(.mo_md_join(
                .mo_md_block(txt("what")), .mo_md_list(c(txt("step1"), txt("step2"), txt("step3")), ordered = TRUE),
                .mo_md_strong(txt(need))))
        },

        # Category B: everything the reader should know, without blocking.
        # ES: Categoría B: lo que el lector debe saber, sin bloquear.
        .notes = function(model, prep, m, warnings) {
            txt <- function(key) private$.txt("notices", key)
            add <- function(...) private$.warn <- c(private$.warn, ...)
            n_ind <- lengths(model$vars)
            names_of <- function(which) paste(model$labels[which], collapse = ", ")
            if (any(!model$used)) add(sprintf(txt("unused"), names_of(!model$used)))
            sam <- m$method == "sam"
            if (prep$incomplete > 0 && (sam || self$options$missing == "listwise"))
                add(sprintf(txt(if (sam) "listwise_sam" else "listwise"), prep$incomplete, prep$total))
            if (sam && prep$used < 200) add(sprintf(txt(if (prep$used < 100) "sam_tiny" else "sam_small"), prep$used))
            if (any(model$used & n_ind == 1)) add(sprintf(txt("single"), names_of(model$used & n_ind == 1)))
            if (any(model$used & n_ind == 2)) add(sprintf(txt("two"), names_of(model$used & n_ind == 2)))
            products <- ncol(m$data) - sum(n_ind[model$used])
            if (prep$used < 10 * products) add(sprintf(txt("products"), products, prep$used))
            for (z in unique(model$terms$m[model$terms$kind == "interaction"])) {
                v <- model$vars[[match(z, model$labels)]]
                if (length(v) == 1 && length(unique(stats::na.omit(prep$data[[v]]))) == 2)
                    add(sprintf(txt("binary"), z))
            }
            # the warning of lavaan about it stays out: this notice says the same
            # ES: la advertencia de lavaan se omite: este aviso dice lo mismo
            ok <- isTRUE(.mo_capture(lavaan::lavInspect(m$fit, "post.check"))$value)
            if (!ok) add(txt("improper"))
            keep <- warnings[!grepl("variances are negative|not positive definite", warnings)]
            if (length(keep)) add(sprintf(txt("package"), keep))
            if (private$.level() != self$options$ciLevel) add(txt("level"))
            if (private$.probe() != self$options$probeSd) add(txt("probe"))
            if (self$options$pathDiagram && .mo_diagram_look(self$options)$changed) add(txt("diagram"))
            if (self$options$bootstrap && private$.reps() != self$options$bootReps) add(txt("reps"))
        },

        .fillModel = function(model, input, m, prep) {
            section <- self$results$modelSection
            fit <- .mo_fit_indices(m)
            section$fit$setRow(rowNo = 1, values = fit)
            section$fit$setNote("fit", sprintf(private$.txt("notes", "fit"), prep$used, if (m$method == "sam") "ML" else self$options$estimator,
                                               private$.txt("labels", self$options$method)))
            if (m$method == "sam") section$fit$setNote("sam", private$.txt("notes", "fit_sam"))
            else if (self$options$estimator == "MLR") section$fit$setNote("robust", private$.txt("notes", "fit_robust"))
            if (self$options$measurementTable) {
                pe <- .mo_loadings(m)
                for (v in unlist(input$constructs)) {
                    row <- pe[pe$rhs == m$names[[v]], ][1, ]
                    fixed <- is.na(row$z)
                    section$loadings$setRow(rowKey = v, values = list(
                        est = row$est, se = if (fixed) "" else row$se, z = if (fixed) "" else row$z,
                        p = if (fixed) "" else row$pvalue, std = row$std.all))
                }
                if (m$method != "sam") section$loadings$setNote("products", private$.txt("notes", "loadings"))
            }
            if (self$options$diagnosticsTable) for (v in unlist(model$vars[model$used])) {
                shape <- .mo_shape(prep$data[[v]])
                self$results$diagnosticsSection$shape$setRow(rowKey = v, values = list(
                    missing = prep$n_missing[[v]], skew = shape[["skew"]], kurtosis = shape[["kurtosis"]]))
            }
            fit
        },

        # Cached in the state of the path table, which jamovi clears when the
        # model, the data or the bootstrap options change.
        # ES: En caché en el estado de la tabla de rutas.
        .runBootstrap = function(input, args) {
            if (!self$options$bootstrap) return(NULL)
            table <- self$results$structuralSection$paths
            if (!is.null(table$state)) return(table$state)
            draws <- .mo_bootstrap(input, self$options$method, private$.reps(), self$options$bootSeed, args,
                                   tick = function() private$.checkpoint(flush = FALSE))
            table$setState(list(draws = draws))
            table$state
        },

        .fillPaths = function(model, input, m, boot) {
            table <- self$results$structuralSection$paths
            est <- .mo_path_table(m, private$.level())
            draws <- boot$draws
            enough <- !is.null(draws) && nrow(draws) >= 50
            for (i in seq_len(nrow(model$paths))) {
                y <- input$ids[[model$paths$to[i]]]
                e <- est[est$outcome == y & est$term == input$term[i], ]
                values <- as.list(e[c("est", "se", "lower", "upper", "z", "p", "std")])
                if (enough) {
                    label <- .mo_coef(m, y, input$term[i])
                    a <- (1 - private$.level()) / 2
                    q <- stats::quantile(draws[, label], c(a, 1 - a), names = FALSE)
                    values$bootLower <- q[1]
                    values$bootUpper <- q[2]
                }
                table$setRow(rowKey = paste(model$paths$to[i], model$paths$from[i], sep = "\r"), values = values)
            }
            table$setNote("std", private$.txt("notes", "std"))
            if (!self$options$bootstrap) return()
            failed <- private$.reps() - NROW(draws)
            if (enough) table$setNote("boot", sprintf(private$.txt("notes", "boot"), nrow(draws), self$options$bootSeed))
            if (enough && private$.reps() < 1000) table$setNote("few", private$.txt("notes", "boot_few"))
            else private$.warn <- c(private$.warn, private$.txt("notices", "boot_none"))
            if (enough && failed > 0)
                private$.warn <- c(private$.warn, sprintf(private$.txt("notices", "boot_failed"), failed, private$.reps()))
        },

        .fillDiagram = function(model, input, m) {
            if (!self$options$pathDiagram) return()
            value <- self$options$diagramValues
            paths <- .mo_path_table(m)
            e <- paths[match(paste(input$ids[model$paths$to], input$term), paste(paths$outcome, paths$term)), ]
            est <- cbind(model$paths, value = e[[value]], sig = e$p < 1 - private$.level())
            pe <- .mo_loadings(m)
            own <- unlist(input$constructs)
            loadings <- stats::setNames(pe[[if (value == "std") "std.all" else "est"]][match(m$names[own], pe$rhs)], own)
            r2 <- lavaan::lavInspect(m$fit, "r2")
            ends <- unique(model$paths$to)
            r2 <- stats::setNames(r2[m$names[unname(input$ids[ends])]], ends)
            caption <- paste(private$.txt("labels", paste0("diagram_", value)),
                             sprintf(private$.txt("labels", "diagram_note"), sub("^0", "", format(1 - private$.level()))))
            legend <- c(private$.txt("labels", "significant"), private$.txt("labels", "not_significant"))
            self$results$diagram$setState(.mo_diagram_state(model, private$.drawn, est, loadings, r2,
                                                            .mo_diagram_look(self$options), caption, legend))
        },

        .plotDiagram = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            print(.mo_plot_diagram(image$state, .mo_diagram_look(self$options), theme))
            TRUE
        },

        .fillModeration = function(model, input, m) {
            section <- self$results$moderationSection
            level <- private$.level()
            latent <- .mo_capture(lavaan::lavPredict(m$fit))$value
            paths <- .mo_path_table(m, level)
            out <- list(terms = list())
            for (i in seq_len(nrow(model$terms))) {
                private$.checkpoint()
                t <- private$.term(i)
                x <- input$ids[[t$x]]; z <- input$ids[[t$m]]; y <- input$ids[[t$to]]
                term <- input$term[match(paste(t$to, t$from), paste(model$paths$to, model$paths$from))]

                test <- .mo_capture(.mo_term_test(m, y, term))$value
                if (!is.null(test)) {
                    section$test$setRow(rowKey = i, values = test)
                    if (isTRUE(test$with < test$without))
                        section$test$addFootnote(rowKey = i, "delta", private$.txt("notes", "no_gain"))
                }
                else section$test$addFootnote(rowKey = i, "p", private$.txt("notices", "compare_failed"))

                slopes <- .mo_slopes(m, x, z, y, at = c(-1, 0, 1) * private$.probe(), level = level)
                keep <- c("est", "se", "lower", "upper", "z", "p")
                for (j in 1:3) section$slopes$setRow(rowKey = paste(i, j), values = as.list(slopes$slopes[j, keep]))
                section$slopes$setRow(rowKey = paste(i, 4), values = as.list(slopes$difference[keep]))

                scores <- .mo_scores(m, z, latent)
                jn <- .mo_jn(m, x, z, y, level, df = Inf)
                share <- mean(.mo_in_region(jn, scores))
                two <- jn$limits / jn$sd
                section$jn$setRow(rowKey = i, values = list(
                    region = private$.txt("labels", jn$region), cases = share,
                    low = if (length(two) == 2 || jn$region == "above") two[1] else "",
                    high = if (length(two) == 2) two[2] else if (jn$region == "below") two[1] else ""))
                shown <- if (length(two) == 2) c(low = two[1], high = two[2]) else stats::setNames(two, if (jn$region == "above") "low" else "high")
                for (k in names(shown)) if (shown[[k]] * jn$sd < min(scores) || shown[[k]] * jn$sd > max(scores))
                    section$jn$addFootnote(rowKey = i, k, private$.txt("notes", "jn_out"))
                effect <- paths[paths$outcome == y & paths$term == term, ]
                # limits without an interaction come from the precision alone
                # ES: sin interacción, los límites solo reflejan la precisión
                if (length(two) && !isTRUE(effect$p < 1 - level))
                    section$jn$addFootnote(rowKey = i, "region", private$.txt("notes", "jn_ns"))
                private$.plotStates(t, m, x, z, y, slopes, jn, scores, .mo_scores(m, x, latent))
                out$terms[[i]] <- list(t = t, test = test, slopes = slopes, jn = jn, share = share, path = effect)
            }
            section$test$setNote("test", private$.txt("notes", if (m$method == "sam") "test_sam" else "test"))
            section$slopes$setNote("slopes", private$.txt("notes", "slopes"))
            section$jn$setNote("jn", private$.txt("notes", "jn"))
            out
        },

        .plotStates = function(t, m, x, z, y, slopes, jn, scores, xscores) {
            section <- self$results$moderationSection
            key <- private$.effect(t)
            lab <- function(k) private$.txt("labels", k)
            quadratic <- t$kind == "quadratic"
            xs <- seq(min(xscores), max(xscores), length.out = 60)
            at <- slopes$slopes$value
            sd <- format(private$.probe())
            section$slopesPlots$get(key = key)$setState(list(
                curve = .mo_curve(m, x, z, y, xs, at, private$.level()), quadratic = quadratic, values = at,
                levels = c(sprintf(lab("low"), sd), lab("mean"), sprintf(lab("high"), sd)), m = t$m,
                xlab = sprintf(lab("axis_value"), t$x), ylab = sprintf(lab("axis_value"), t$to)))
            # the limits join the grid, so the regions change exactly there
            # ES: los límites entran en la malla: las regiones cambian justo ahí
            inside <- jn$limits[jn$limits > min(scores) & jn$limits < max(scores)]
            zs <- sort(c(seq(min(scores), max(scores), length.out = 200), inside))
            line <- .mo_slope_line(m, x, z, y, zs, private$.level())
            line$sig <- .mo_in_region(jn, zs)
            section$jnPlots$get(key = key)$setState(list(
                line = transform(line, z = z / jn$sd), limits = inside / jn$sd, scores = scores / jn$sd, labels = c(lab("significant"), lab("not_significant")),
                xlab = sprintf(lab("axis_sd"), t$m), ylab = sprintf(lab("axis_slope"), t$x, t$to)))
        },

        # Every method, cached in the state of the table.
        # ES: Todos los métodos, en caché en el estado de la tabla.
        .fillCompare = function(model, input, args, m) {
            if (!self$options$compareMethods) return(NULL)
            section <- self$results$compareSection
            rows <- section$compare$state
            if (is.null(rows)) {
                for (method in .MO_METHODS) {
                    private$.checkpoint()
                    fit <- if (method == m$method) m else
                        .mo_capture(do.call(.mo_fit, c(list(input$data, input$constructs, input$paths, method), args)))$value
                    if (is.null(fit) || !lavaan::lavInspect(fit$fit, "converged")) next
                    ok <- isTRUE(.mo_capture(lavaan::lavInspect(fit$fit, "post.check"))$value)
                    est <- .mo_path_table(fit, private$.level())
                    for (i in seq_len(nrow(model$terms))) {
                        t <- private$.term(i)
                        term <- input$term[match(paste(t$to, t$from), paste(model$paths$to, model$paths$from))]
                        e <- est[est$outcome == input$ids[[t$to]] & est$term == term, ]
                        rows <- rbind(rows, cbind(i = i, key = method, ok = ok, e[c("est", "se", "lower", "upper", "p", "std")]))
                    }
                }
                section$compare$setState(rows)
            }
            for (i in seq_len(nrow(model$terms))) for (method in .MO_METHODS) {
                row <- rows[rows$i == i & rows$key == method, ]
                key <- paste(i, method)
                if (NROW(row)) {
                    section$compare$setRow(rowKey = key, values = as.list(row[-(1:3)]))
                    if (!row$ok) section$compare$addFootnote(rowKey = key, "est", private$.txt("notices", "compare_improper"))
                }
                else section$compare$addFootnote(rowKey = key, "est", private$.txt("notices",
                    if (method == "sam" && anyNA(input$data)) "sam_missing"
                    else if (method == "sam" && length(.mo_sam_short(model))) "sam_two" else "compare_failed"))
            }
            if (NROW(rows)) {
                plot <- rows
                plot$method <- vapply(rows$key, function(k) private$.txt("labels", k), "")
                plot$effect <- paste0(model$terms$from, .MO_ARROW, model$terms$to)[rows$i]
                section$comparePlot$setState(list(rows = plot[order(rows$i), ], xlab = private$.txt("labels", "axis_estimate")))
            }
            rows
        },

        .fillReport = function(model, input, m, prep, fit, evidence, boot) {
            opt <- self$options
            if (opt$showInterpretation)
                self$results$interpretation$setContent(.mo_md_list(private$.findings(fit, evidence)))
            if (opt$showHelp) for (g in names(.MO_GUIDES))
                self$results$get(.MO_GUIDES[[g]][1])$get(.MO_GUIDES[[g]][2])$setContent(
                    .mo_md_block(private$.txt("guides", g)))
            if (opt$showMethodsText) {
                txt <- function(key) private$.txt("methods", key)
                version <- function(pkg) utils::packageDescription(pkg)$Version
                text <- c(if (opt$method == "sam")
                              sprintf(txt("main_sam"), version("lavaan"), version("MODsemLab"), as.integer(prep$used))
                          else sprintf(txt("main"), private$.cited(opt$method), version("lavaan"),
                                       version("MODsemLab"), as.integer(prep$used), opt$estimator, txt(opt$missing)),
                          sprintf(txt(if (opt$method == "sam") "probing_sam" else "probing"), format(private$.probe()), format(100 * private$.level())),
                          if (NROW(boot$draws) >= 50)
                              sprintf(txt("boot"), as.integer(private$.reps()), as.integer(opt$bootSeed)),
                          if (NROW(evidence$compare))
                              sprintf(txt("compare"), private$.others(evidence$compare)))
                self$results$methodsText$setContent(.mo_md_escape(paste(text, collapse = " ")))
            }
            if (opt$showCode) self$results$code$setContent(.mo_code(m, model, input, private$.txt("code", "note")))
        },

        # The other methods that gave a result, as a list for the methods text.
        # ES: Los demás métodos que dieron resultado, para el párrafo de métodos.
        .others = function(rows) {
            keys <- setdiff(unique(rows$key), self$options$method)
            paste(vapply(keys, private$.cited, ""), collapse = "; ")
        },

        # A method inside a sentence, with its reference.
        # ES: Un método dentro de una frase, con su referencia.
        .cited = function(method) {
            name <- private$.txt("labels", method)
            sprintf("%s (%s)", sub(" \\(SAM\\)$", "", paste0(tolower(substr(name, 1, 1)), substring(name, 2))), .MO_CITE[[method]]$text)
        },

        .findings = function(fit, evidence) {
            txt <- function(key) private$.txt("findings", key)
            alpha <- 1 - private$.level()
            bad <- c(if (isTRUE(fit$cfi < .90)) paste("CFI =", .mo_num(fit$cfi)),
                     if (isTRUE(fit$rmsea > .08)) paste("RMSEA =", .mo_num(fit$rmsea)),
                     if (isTRUE(fit$srmr > .08)) paste("SRMR =", .mo_num(fit$srmr)))
            out <- if (length(bad)) sprintf(txt("fit_poor"), paste(bad, collapse = ", ")) else txt("fit_good")
            for (i in seq_along(evidence$terms)) {
                e <- evidence$terms[[i]]
                t <- e$t
                yes <- isTRUE(e$path$p < alpha)
                who <- if (t$kind == "interaction") list(t$m, t$x, t$to) else list(t$x, t$to)
                values <- c(who, .mo_num(e$path$est), .mo_p(e$path$p),
                            if (yes) list(if (is.null(e$test)) "?" else .mo_num(100 * e$test$delta, 1), t$to))
                line <- do.call(sprintf, c(list(txt(paste0(t$kind, if (yes) "_yes" else "_no"))), values))
                if (yes) line <- paste(line,
                    sprintf(txt("slopes"), t$x, t$to, .mo_num(e$slopes$slopes$est[1]), t$m, .mo_num(e$slopes$slopes$est[3])),
                    sprintf(txt("jn"), .mo_num(100 * e$share, 0)))
                rows <- evidence$compare[evidence$compare$i == i & evidence$compare$ok, ]
                if (NROW(rows) > 1) {
                    sig <- rows$p < alpha
                    name <- function(k) paste(vapply(rows$key[k], function(v) private$.txt("labels", v), ""), collapse = ", ")
                    label <- paste0(t$from, .MO_ARROW, t$to)
                    line <- paste(line, if (all(sig) || !any(sig)) sprintf(txt("agree"), label)
                                        else sprintf(txt("disagree"), label, name(sig), name(!sig)))
                }
                out <- c(out, line)
            }
            out
        },

        .plotSlopes = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            print(.mo_plot_slopes(image$state, ggtheme, theme))
            TRUE
        },

        .plotJn = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            print(.mo_plot_jn(image$state, ggtheme, theme))
            TRUE
        },

        .plotCompare = function(image, ggtheme, theme, ...) {
            if (is.null(image$state)) return(FALSE)
            print(.mo_plot_compare(image$state, ggtheme, theme))
            TRUE
        }
    )
)
