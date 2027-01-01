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

test_that("the four methods are compared", {
    r <- moderate(compareMethods = TRUE)
    d <- r$compareSection$compare$asDF
    expect_equal(nrow(d), 4)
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
    for (image in c(m$slopesPlots$items, m$jnPlots$items, list(r$compareSection$comparePlot)))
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
