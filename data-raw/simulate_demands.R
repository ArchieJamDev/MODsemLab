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
# Simulates data/modsemlab_demands.csv from a known population model.
# ES: Simula data/modsemlab_demands.csv a partir de un modelo poblacional.
#
# Standardized latent variables, n = 500:
#   exhaustion = .45 demands - .30 support - .20 demands x support + e
#   engagement = .40 autonomy - .20 autonomy^2 - .30 exhaustion + e
#   turnover   = .50 exhaustion + e
# Indicators: loadings .85, .80, .75; 1-7 scale with one decimal.
# Run from the root of the repository: Rscript data-raw/simulate_demands.R
# -----------------------------------------------------------------------------

set.seed(20270101, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
n <- 500
demands <- rnorm(n)
support <- -.30 * demands + sqrt(1 - .30^2) * rnorm(n)
autonomy <- .25 * support + sqrt(1 - .25^2) * rnorm(n)
exhaustion <- .45 * demands - .30 * support - .20 * demands * support + sqrt(.55) * rnorm(n)
engagement <- .40 * autonomy - .20 * (autonomy^2 - 1) - .30 * exhaustion + sqrt(.60) * rnorm(n)
turnover <- .50 * exhaustion + sqrt(.75) * rnorm(n)

items <- function(f, prefix) {
    load <- c(.85, .80, .75)
    out <- vapply(load, function(l) round(pmin(pmax(4 + 1.0 * (l * f + sqrt(1 - l^2) * rnorm(n)), 1), 7), 1), numeric(n))
    stats::setNames(as.data.frame(out), paste0(prefix, 1:3))
}
data <- cbind(items(demands, "dem"), items(support, "sup"), items(autonomy, "aut"),
              items(exhaustion, "exh"), items(engagement, "eng"), items(turnover, "tur"))
write.csv(data, "data/modsemlab_demands.csv", row.names = FALSE, quote = FALSE)
