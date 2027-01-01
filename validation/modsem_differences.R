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
# Validation: recovery of known effects where MODsemLab differs on purpose from
# modsem 1.0.24. Needs modsem installed; about one minute with 4 cores.
# ES: Validación: recuperación de efectos conocidos donde MODsemLab difiere a
# propósito de modsem 1.0.24.
# Run from the root of the repository: Rscript validation/modsem_differences.R
# -----------------------------------------------------------------------------

library(MODsemLab)
fit_model <- MODsemLab:::.mo_fit
paths_of <- MODsemLab:::.mo_path_table
REPS <- 24
S3 <- list(X = paste0("x", 1:3), Z = paste0("z", 1:3), Y = paste0("y", 1:3))
SYNTAX <- "X =~ x1+x2+x3\nZ =~ z1+z2+z3\nY =~ y1+y2+y3\n"

simulate <- function(n, bxx = 0, bxz = 0) {
    X <- rnorm(n); Z <- .3 * X + sqrt(1 - .3^2) * rnorm(n)
    Y <- .4 * X + .3 * Z + bxx * X^2 + bxz * X * Z + rnorm(n, sd = .7)
    items <- function(f, p) stats::setNames(as.data.frame(
        sapply(c(1, .9, .8), function(l) l * f + rnorm(n, sd = .6))), paste0(p, 1:3))
    cbind(items(X, "x"), items(Z, "z"), items(Y, "y"))
}
reference <- function(d, term, method, ...) {
    m <- modsem::modsem(paste0(SYNTAX, "Y ~ X + Z + ", term), d, method = method, ...)
    p <- lavaan::parameterEstimates(modsem::extract_lavaan(m))
    p <- p[p$op == "~" & p$rhs == gsub(":", "", term), ]
    c(est = p$est, se = p$se, chisq = lavaan::fitMeasures(modsem::extract_lavaan(m), "chisq")[[1]])
}
own <- function(d, term, method, ...) {
    m <- fit_model(d, S3, list(Y = c("X", "Z", term)), method, ...)
    p <- paths_of(m)[3, ]
    c(est = p$est, se = p$se, chisq = lavaan::fitMeasures(m$fit, "chisq")[[1]])
}
study <- function(name, truth, term, method, make, ...) {
    draws <- parallel::mclapply(seq_len(REPS), function(i) {
        set.seed(i); d <- make()
        suppressWarnings(rbind(own(d, term, method, ...), reference(d, term, method, ...)))
    }, mc.cores = if (.Platform$OS.type == "windows") 1 else min(4, parallel::detectCores()))
    do.call(rbind, lapply(1:2, function(k) {
        r <- do.call(rbind, lapply(draws, function(x) x[k, ]))
        data.frame(case = name, engine = c("MODsemLab", "modsem")[k], truth = truth, mean = round(mean(r[, 1]), 3),
                   coverage = round(mean(abs(r[, 1] - truth) < 1.96 * r[, 2]), 2), chisq = round(mean(r[, 3]), 1))
    }))
}
gaps <- function() {
    d <- simulate(1000, bxz = .25) + 2
    for (v in names(d)) d[sample(1000, 50), v] <- NA
    d
}
out <- rbind(study("Constrained, quadratic", .20, "X:X", "ca", function() simulate(1000, bxx = .2)),
             study("Residual centering, FIML", .25, "X:Z", "rca", gaps, missing = "fiml"))
print(out)
write.csv(out, "validation/modsem_differences_results.csv", row.names = FALSE)
ok <- out$engine == "MODsemLab"
stopifnot(abs(out$mean[ok] - out$truth[ok]) < .03, out$coverage[ok] >= .8)
