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


test_that("every table agrees with lavaan", {
    r <- moderate(estimator = "ML")
    p <- r$structuralSection$paths$asDF
    d <- demands[c(paste0("dem", 1:3), paste0("sup", 1:3), paste0("exh", 1:3))]
    cen <- as.data.frame(scale(d, scale = FALSE))
    pr <- expand.grid(a = paste0("dem", 1:3), b = paste0("sup", 1:3), stringsAsFactors = FALSE)
    for (i in 1:9) { v <- cen[[pr$a[i]]] * cen[[pr$b[i]]]; d[[paste0("p", i)]] <- v - mean(v) }
    cov <- character(0)
    for (i in 1:8) for (j in (i + 1):9)
        if (pr$a[i] == pr$a[j] || pr$b[i] == pr$b[j]) cov <- c(cov, paste0("p", i, "~~p", j))
    fit <- lavaan::sem(paste(c("X =~ dem1+dem2+dem3", "Z =~ sup1+sup2+sup3", "Y =~ exh1+exh2+exh3",
                               paste("XZ =~", paste0("p", 1:9, collapse = "+")), "Y ~ X+Z+XZ", cov), collapse = "\n"), d)
    pe <- lavaan::parameterEstimates(fit); pe <- pe[pe$op == "~", ]
    expect_equal(p$est, pe$est, tolerance = 1e-4)
    expect_equal(p$se, pe$se, tolerance = 1e-4)
    expect_equal(r$modelSection$fit$asDF$chisq, lavaan::fitMeasures(fit, "chisq")[[1]], tolerance = 1e-4)
    # the test of the interaction is the usual chi-square difference
    h0 <- lavaan::sem(sub("X+Z+XZ", "X+Z+0*XZ", lavaan_syntax <- paste(c("X =~ dem1+dem2+dem3", "Z =~ sup1+sup2+sup3",
        "Y =~ exh1+exh2+exh3", paste("XZ =~", paste0("p", 1:9, collapse = "+")), "Y ~ X+Z+XZ", cov), collapse = "\n"), fixed = TRUE), d)
    expect_equal(r$moderationSection$test$asDF$chisq,
                 lavaan::fitMeasures(h0, "chisq")[[1]] - lavaan::fitMeasures(fit, "chisq")[[1]], tolerance = 1e-3)
    expect_true(r$moderationSection$test$asDF$delta > 0)
})

test_that("the equivalent R code reproduces every method", {
    skip_if_not_installed("lavaan")
    for (method in .MO_METHODS) {
        r <- moderate(method = method, showCode = TRUE)
        env <- new.env(); env$data <- demands
        utils::capture.output(suppressWarnings(eval(parse(text = r$code$content), env)))
        b <- lavaan::coef(env$fit)
        expect_equal(unname(b[!duplicated(names(b)) & grepl("^b_", names(b))]), r$structuralSection$paths$asDF$est,
                     tolerance = 1e-6, info = method)
    }
    gaps <- demands; gaps$dem1[1:40] <- NA
    r <- moderate(data = gaps, method = "rca", missing = "fiml", showCode = TRUE)
    env <- new.env(); env$data <- gaps
    utils::capture.output(suppressWarnings(eval(parse(text = r$code$content), env)))
    b <- lavaan::coef(env$fit)
    expect_equal(unname(b[grepl("^b_", names(b))]), r$structuralSection$paths$asDF$est, tolerance = 1e-5)
})

test_that("simple slopes change sign of the roles, not the interaction", {
    a <- moderate()
    b <- moderate(swapRoles = TRUE)
    expect_equal(a$structuralSection$paths$asDF$est, b$structuralSection$paths$asDF$est)
    expect_match(a$moderationSection$jn$asDF$effect, "^Demands on Exhaustion, moderated by Support$")
    expect_match(b$moderationSection$jn$asDF$effect, "^Support on Exhaustion, moderated by Demands$")
    expect_equal(b$moderationSection$slopes$asDF$est[2], a$structuralSection$paths$asDF$est[2])
})

test_that("quadratic effects, an observed moderator and the regions", {
    r <- moderate(constructs = list(DEMANDS, construct("Support", "sup", 1), EXHAUSTION),
                  quadratic = list("Demands \u2192 Exhaustion"))
    p <- r$structuralSection$paths$asDF
    expect_setequal(p$from, c("Demands", "Support", "Demands \u00d7 Support", "Demands\u00b2"))
    expect_false(anyNA(p$est))
    expect_match(notices(r), "observed variable", all = FALSE)
    s <- r$moderationSection$slopes$asDF
    b <- p$est[p$from == "Demands\u00b2"]
    sd <- s$est[8] / (4 * b)   # high minus low = 2 b (2 SD)
    expect_equal(s$est[7] - s$est[6], 2 * b * sd, tolerance = 1e-6)
    share <- r$moderationSection$jn$asDF$cases
    expect_true(all(share >= 0 & share <= 1))
})

test_that("the slope is significant exactly inside the reported region", {
    r <- moderate()
    state <- r$moderationSection$jnPlots$get(key = r$moderationSection$jnPlots$itemKeys[[1]])$state
    off <- !state$line$z %in% state$limits
    expect_equal(state$line$sig[off], (state$line$lower > 0 | state$line$upper < 0)[off])
})

test_that("the methods are compared", {
    r <- moderate(compareMethods = TRUE)
    d <- r$compareSection$compare$asDF
    expect_equal(nrow(d), 5)
    expect_lt(diff(range(d$est)), .05)
    expect_equal(d$est[1], r$structuralSection$paths$asDF$est[3])
    expect_match(r$interpretation$content, "same conclusion")
})

test_that("the bootstrap is reproducible and leaves the session's seed alone", {
    set.seed(7); before <- .Random.seed
    a <- moderate(bootstrap = TRUE, bootReps = 100, data = demands[1:200, ])$structuralSection$paths$asDF
    expect_identical(before, .Random.seed)
    b <- moderate(bootstrap = TRUE, bootReps = 100, data = demands[1:200, ])$structuralSection$paths$asDF
    expect_equal(a$bootLower, b$bootLower)
    expect_true(all(a$bootLower < a$est & a$est < a$bootUpper))
})

test_that("an incomplete model shows only the introduction", {
    r <- moderate(structural = list(list(), list(), list("Demands")))
    expect_true(r$intro$visible)
    expect_match(r$intro$content, "add an interaction")
    expect_false(r$structuralSection$visible)
    expect_match(moderate(constructs = list(DEMANDS), structural = list())$intro$content, "define the constructs")
})

test_that("errors name the construct at fault", {
    expect_error(moderate(structural = list(list(), list(), list("Demands", c("Demands", "Support")))), "Support is not also")
    expect_error(moderate(constructs = list(DEMANDS, DEMANDS, EXHAUSTION)), "more than one construct")
    expect_error(moderate(constructs = list(DEMANDS, construct("Support", "dem"), EXHAUSTION)), "more than one construct")
    expect_error(moderate(structural = list(list("Exhaustion"), list(), ROWS[[3]])), "loop")
    bad <- demands; bad$dem1[1:3] <- -999
    expect_error(moderate(data = bad), "missing-data code")
    bad <- demands; bad$dem1 <- 3
    expect_error(moderate(data = bad), "same value")
    expect_error(moderate(data = demands[1:5, ]), "too few")
})

test_that("notices explain what was left out", {
    bad <- demands; bad$dem1[1:25] <- NA
    expect_match(notices(moderate(data = bad)), "25 of 500 cases", all = FALSE)
    expect_false(any(grepl("excluded", notices(moderate(data = bad, missing = "fiml")))))
    extra <- moderate(constructs = list(DEMANDS, SUPPORT, EXHAUSTION, construct("Turnover", "tur")),
                      structural = c(ROWS, list(list())))
    expect_match(notices(extra), "left out of the analysis: Turnover", all = FALSE)
    expect_match(notices(moderate(ciLevel = 2)), "0.95 was used", all = FALSE)
    group <- demands; group$g <- rep(0:1, 250)
    r <- moderate(data = group, constructs = list(DEMANDS, list(label = "Support", vars = list("g")), EXHAUSTION))
    expect_match(notices(r), "only two values", all = FALSE)
})

test_that("names with symbols are safe", {
    d <- demands; names(d)[1:3] <- c("Ítem 1 (a:b)", "it'em\"2", "a + b")
    con <- list(list(label = "Carga: trabajo", vars = as.list(names(d)[1:3])), SUPPORT, EXHAUSTION)
    r <- moderate(data = d, constructs = con, showCode = TRUE,
                  structural = list(list(), list(), list("Carga: trabajo", "Support", c("Carga: trabajo", "Support"))))
    expect_equal(r$structuralSection$paths$asDF$est, moderate()$structuralSection$paths$asDF$est)
    env <- new.env(); env$data <- d
    expect_no_error(utils::capture.output(eval(parse(text = r$code$content), env)))
})

test_that("plots draw", {
    r <- moderate(compareMethods = TRUE, quadratic = list("Demands \u2192 Exhaustion"))
    file <- withr::local_tempfile(fileext = ".png")
    grDevices::png(file)
    m <- r$moderationSection
    for (image in c(list(r$diagram), m$slopesPlots$items, m$jnPlots$items, list(r$compareSection$comparePlot)))
        expect_no_error(utils::capture.output(print(image)))
    grDevices::dev.off()
})

test_that("what was not asked for is not shown", {
    r <- moderate()
    expect_false(r$compareSection$visible)
    expect_false(r$diagnosticsSection$visible)
    expect_true(moderate(compareMethods = TRUE)$compareSection$visible)
})

test_that("the report follows jamovi's language", {
    withr::local_envvar(c(LANGUAGE = "es"))
    r <- moderate()
    expect_match(r$interpretation$content, "Support modera el efecto de Demands")
    expect_equal(r$modelSection$model$asDF$role[1], "Latente")
    expect_error(moderate(data = demands[1:5, ]), "muy pocos para estimar")
})

test_that("the diagram shows the numbers of the tables", {
    r <- moderate(quadratic = list("Demands \u2192 Exhaustion"))
    s <- r$diagram$state
    label <- vapply(s$arrows, `[[`, "", "label"); kind <- vapply(s$arrows, `[[`, "", "kind")
    p <- r$structuralSection$paths$asDF
    shown <- function(k) as.numeric(gsub("\u2212", "-", sub("\\*$", "", sub("^.*: ", "", label[kind == k]))))
    expect_equal(shown("path"), round(p$std[p$from %in% c("Demands", "Support")], 2))
    expect_equal(shown("moderation"), round(p$std[grepl("\u00d7", p$from)], 2))
    expect_equal(shown("quadratic"), round(p$std[grepl("\u00b2", p$from)], 2))
    expect_equal(sort(shown("loading")), sort(round(r$modelSection$loadings$asDF$std, 2)))
    # no two nodes overlap
    n <- s$nodes
    for (i in 2:nrow(n)) for (j in seq_len(i - 1))
        expect_true(abs(n$x[i] - n$x[j]) >= n$rx[i] + n$rx[j] || abs(n$y[i] - n$y[j]) >= n$ry[i] + n$ry[j])
    expect_lt(nrow(moderate(diagramIndicators = FALSE)$diagram$state$nodes), nrow(n))
    expect_false(moderate(pathDiagram = FALSE)$diagram$visible)
})

test_that("the diagram is drawn for every method and with observed variables", {
    observed <- list(DEMANDS, construct("Support", "sup", 1), EXHAUSTION)
    runs <- c(lapply(.MO_METHODS, function(m) moderate(method = m)),
              list(moderate(constructs = observed), moderate(diagramValues = "est")),
              lapply(c("treeTB", "circle"), function(l) moderate(diagramLayout = l)))
    for (r in runs) {
        s <- r$diagram$state
        expect_false(any(grepl("NA", vapply(s$arrows, `[[`, "", "label"))))
        expect_equal(sum(vapply(s$arrows, `[[`, "", "kind") == "moderation"), 1)
        expect_s3_class(.mo_plot_diagram(s, .mo_diagram_look(r$options), list(fill = c("#FFFFFF", "#9FC5E8"), color = c("#333333", "#6D9EEB"))), "ggplot")
    }
})

test_that("the settings of the diagram do what they say", {
    image <- function(...) moderate(...)$diagram
    base <- image()
    expect_lt(base$width, 650)
    expect_equal(image(diagramSize = 50)$width, base$width / 2, tolerance = .01)
    expect_gt(image(latentSize = 150)$width, base$width)
    expect_lt(image(diagramCaption = FALSE)$height, base$height)
    expect_gt(image(diagramTitle = "My model")$height, base$height)
    label <- function(i) vapply(i$state$arrows, `[[`, "", "label")
    expect_true(all(label(image(edgeLabels = FALSE)) == ""))
    expect_match(label(image(edgeDigits = 3))[1], "^.?0[.][0-9]{3}[*]?$")
    # colours and dashes follow significance, not the kind of arrow
    r <- moderate(sigColor = "green", nsColor = "custom", nsCustom = "#123456")
    s <- r$diagram$state
    tested <- which(vapply(s$arrows, `[[`, "", "kind") != "loading")
    s$arrows[[tested[1]]]$sig <- FALSE
    layers <- .mo_plot_diagram(s, .mo_diagram_look(r$options), list(fill = c("#FFFFFF", "#9FC5E8"), color = c("#333333", "#6D9EEB")))$layers
    drawn <- function(what) vapply(layers[seq_along(s$arrows)], function(l) l$aes_params[[what]], "")
    expect_equal(unname(drawn("colour")[tested]), ifelse(seq_along(tested) == 1, "#123456", "#4CA552"))
    expect_equal(unname(drawn("linetype")[tested]), ifelse(seq_along(tested) == 1, "dashed", "solid"))
    expect_true(all(drawn("colour")[-tested] == "#333333"))
    expect_null(.mo_diagram_look(list(sigColor = "ink"))$sig)
    expect_equal(unname(.MO_COLORS), jmvcore::colorPalette(6, "jmv", "color"))
})

test_that("a null interaction is reported without odd numbers", {
    r <- moderate(constructs = list(construct("C1", "dem"), construct("C2", "sup"), construct("C3", "aut"), construct("C4", "exh")),
                  structural = list(list("C3"), list("C1", "C3", c("C1", "C4"), "C4"), list(), list()),
                  showMethodsText = TRUE, bootstrap = TRUE, bootReps = 100)
    test <- r$moderationSection$test
    expect_lt(test$asDF$with, test$asDF$without)
    expect_equal(c(test$asDF$delta, test$asDF$f2), c(0, 0))
    expect_match(test$getCell(rowNo = 1, "delta")$footnotes, "did not rise")
    expect_match(r$moderationSection$jn$getCell(rowNo = 1, "region")$footnotes, "not significant")
    expect_match(r$interpretation$content, "b = -0.004", fixed = TRUE)
    expect_false(any(grepl("\u22120.00", vapply(r$diagram$state$arrows, `[[`, "", "label"), fixed = TRUE)))
    expect_match(r$structuralSection$paths$notes$few$note, "1000")
    expect_equal(r$modelSection$model$asDF$predictors[2], "C1, C3, C4, C1 \u00d7 C4")
    expect_match(r$methodsText$content, "double centering (Lin et al., 2010)", fixed = TRUE)
    # the plot and the table of the regions use the same scale
    state <- r$moderationSection$jnPlots$get(key = r$moderationSection$jnPlots$itemKeys[[1]])$state
    jn <- r$moderationSection$jn$asDF
    expect_equal(state$limits, c(jn$low, jn$high))
})

test_that("a limit outside the data is marked", {
    jn <- moderate()$moderationSection$jn
    expect_gt(jn$asDF$high, 5)
    expect_match(jn$getCell(rowNo = 1, "high")$footnotes, "Beyond the values")
    expect_length(jn$getCell(rowNo = 1, "low")$footnotes, 0)
})

test_that("numbers out of range get a notice, not an error", {
    r <- moderate(diagramSize = 5, edgeDigits = 9, latentSize = 1)
    expect_match(notices(r), "nearest possible value", all = FALSE)
    expect_false(anyNA(r$structuralSection$paths$asDF$est))
    expect_length(grep("nearest possible value", notices(moderate())), 0)
    skip_if_not(file.exists("../../jamovi/latentmod.a.yaml"))
    limits <- grep("^ +(min|max):", readLines("../../jamovi/latentmod.a.yaml", encoding = "UTF-8"))
    expect_length(limits, 0)
})

test_that("difficult data end with a message of the module", {
    expect_error(moderate(data = demands[0, ]), "numeric|cases|same value")
    empty <- demands; empty$dem1 <- NA_real_
    expect_error(moderate(data = empty), "dem1|cases")
    accents <- demands; names(accents)[match(c("dem1", "sup1"), names(accents))] <- c("presi\u00f3n, d\u00eda + 1", "\u00bfapoyo?")
    r <- moderate(data = accents, showCode = TRUE, constructs = list(
        list(label = "Exigencias \u00f1", vars = list("presi\u00f3n, d\u00eda + 1", "dem2", "dem3")),
        list(label = "Apoyo", vars = list("\u00bfapoyo?", "sup2", "sup3")), EXHAUSTION),
        structural = list(list(), list(), list("Exigencias \u00f1", "Apoyo", c("Exigencias \u00f1", "Apoyo"))))
    expect_equal(r$structuralSection$paths$asDF$est, moderate()$structuralSection$paths$asDF$est, tolerance = 1e-6)
    env <- new.env(); env$data <- accents
    utils::capture.output(eval(parse(text = r$code$content), env))
    expect_true(lavaan::lavInspect(env$fit, "converged"))
})

test_that("the R code has no line that the PDF would cut", {
    for (method in .MO_METHODS) {
        code <- moderate(method = method, showCode = TRUE)$code$content
        expect_lte(max(nchar(strsplit(code, "\n")[[1]])), 92)
    }
})
