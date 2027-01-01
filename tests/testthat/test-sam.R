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


test_that("SAM equals a direct call to lavaan", {
    r <- moderate(method = "sam", quadratic = list("Demands \u2192 Exhaustion"))
    # the alphabetical order of the construct names moves lavaan's SAM standard
    # errors by about 0.2%, so the names here keep the order of the module's
    # ES: el orden alfabético de los nombres mueve cerca de un 0,2 % los errores
    # estándar de SAM en lavaan; aquí se conserva el orden del módulo
    fit <- lavaan::sam("A =~ dem1+dem2+dem3\nB =~ sup1+sup2+sup3\nC =~ exh1+exh2+exh3\nC ~ A+B+A:B+A:A",
                       as.data.frame(scale(demands, scale = FALSE)), sam.method = "local", se = "local")
    pe <- lavaan::parameterEstimates(fit); pe <- pe[pe$op == "~", ]
    p <- r$structuralSection$paths$asDF
    p <- p[match(c("Demands", "Support", "Demands \u00d7 Support", "Demands\u00b2"), p$from), ]
    expect_equal(p$est, pe$est, tolerance = 1e-6)
    expect_equal(p$se, pe$se, tolerance = 1e-6)
    test <- r$moderationSection$test$asDF
    expect_equal(test$p[1], pe$pvalue[3], tolerance = 1e-6)
    expect_true(all(test$delta > -.01))
    expect_true(is.finite(r$modelSection$fit$asDF$cfi))
})

test_that("SAM's limits are explained", {
    two <- list(DEMANDS, construct("Support", "sup", 1:2), EXHAUSTION)
    expect_error(moderate(method = "sam", constructs = two), "these have two: Support")
    expect_false(is.na(moderate(compareMethods = TRUE, constructs = two)$compareSection$compare$asDF$est[1]))
    gaps <- demands; gaps$dem1[1:25] <- NA
    r <- moderate(data = gaps, method = "sam", missing = "fiml")
    expect_match(notices(r), "SAM uses complete cases only", all = FALSE)
    expect_match(r$modelSection$fit$notes$fit$note, "N = 475")
    d <- moderate(data = gaps, missing = "fiml", compareMethods = TRUE)$compareSection$compare$asDF
    expect_equal(which(is.na(d$est)), 5)
    expect_match(notices(moderate(data = demands[1:90, ], method = "sam")), "very unstable", all = FALSE)
    # a 0/1 moderator, which fails in lavaan when it is not centred
    group <- demands; group$g <- rep(0:1, 250)
    r <- moderate(data = group, method = "sam", structural = list(list(), list(), list(), list("Demands", "Support", "G", c("Demands", "G"))),
                  constructs = list(DEMANDS, SUPPORT, list(label = "G", vars = list("g")), EXHAUSTION))
    expect_false(anyNA(r$structuralSection$paths$asDF$se))
})

test_that("the loadings of SAM are those of one factor model per construct", {
    l <- moderate(method = "sam")$modelSection$loadings$asDF
    one <- lapply(c("dem", "sup", "exh"), function(p) {
        v <- paste0(p, 1:3)
        e <- lavaan::parameterEstimates(lavaan::cfa(paste("f =~", paste(v, collapse = "+")), demands), standardized = TRUE)
        e[e$op == "=~", ]
    })
    one <- do.call(rbind, one); free <- one$se > 0
    expect_equal(l$est, one$est, tolerance = 1e-4)
    expect_equal(l$std, one$std.all, tolerance = 1e-4)
    expect_equal(as.numeric(l$se[free]), one$se[free], tolerance = 1e-3)
})
