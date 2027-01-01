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


# Shared model of the analysis tests: the bundled data set, whose population
# model is in data-raw/simulate_demands.R.
# ES: Modelo compartido de las pruebas del análisis: los datos incluidos.
demands <- local({
    for (f in c("../../data/modsemlab_demands.csv", system.file("data/modsemlab_demands.csv", package = "MODsemLab")))
        if (nzchar(f) && file.exists(f)) return(utils::read.csv(f))
    NULL
})
construct <- function(label, prefix, k = 1:3) list(label = label, vars = as.list(paste0(prefix, k)))
DEMANDS <- construct("Demands", "dem")
SUPPORT <- construct("Support", "sup")
EXHAUSTION <- construct("Exhaustion", "exh")
ROWS <- list(list(), list(), list("Demands", "Support", c("Demands", "Support")))

moderate <- function(..., data = demands, constructs = list(DEMANDS, SUPPORT, EXHAUSTION), structural = ROWS)
    suppressWarnings(latentmod(data = data, constructs = constructs, structural = structural, ...))

# The names and texts of the notices at the top of the results.
# ES: Los textos de los avisos al inicio de los resultados.
notices <- function(r) {
    items <- lapply(r$itemNames, r$get)
    unlist(lapply(items[vapply(items, inherits, TRUE, "Notice")], function(n) n$content))
}
