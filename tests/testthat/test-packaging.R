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


# The Spanish catalog is complete and keeps every placeholder in order.
# ES: El catálogo en español está completo y conserva los marcadores en orden.
test_that("the Spanish catalog is complete", {
    skip_if_not(file.exists("../../jamovi/i18n/es.po"))
    blocks <- strsplit(paste(readLines("../../jamovi/i18n/es.po", encoding = "UTF-8"), collapse = "\n"), "\n\n")[[1]][-1]
    join <- function(x) paste(gsub('^(msgid |msgstr )?"|"$', "", grep('"', strsplit(x, "\n")[[1]], value = TRUE)), collapse = "")
    marks <- function(x) regmatches(x, gregexpr("%%|%[sd]", x))[[1]]
    expect_gt(length(blocks), 150)
    for (b in blocks) {
        at <- regexpr("\nmsgstr ", b)
        en <- join(sub("^(#[^\n]*\n)*", "", substr(b, 1, at)))
        es <- join(substr(b, at + 1, nchar(b)))
        expect_true(nzchar(es), info = en)
        expect_identical(marks(en), marks(es), info = en)
    }
})

test_that("modsem stays out of DESCRIPTION, or the compiler would bundle it", {
    skip_if_not(file.exists("../../DESCRIPTION"))
    expect_false(any(grepl("modsem\\b", read.dcf("../../DESCRIPTION", c("Depends", "Imports", "Suggests")))))
})

test_that("every work cited in the report is in the references", {
    skip_if_not(file.exists("../../jamovi/00refs.yaml"))
    refs <- paste(readLines("../../jamovi/00refs.yaml", encoding = "UTF-8"), collapse = "\n")
    for (cite in .MO_CITE) expect_match(refs, paste0("\n    ", cite$ref, ":"), fixed = TRUE)
    expect_match(refs, "\n    wen_2010:", fixed = TRUE)
})

# jamovi shows the version of 0000.yaml and the report that of DESCRIPTION.
# ES: jamovi muestra la versión de 0000.yaml y el informe, la de DESCRIPTION.
test_that("every file gives the same version", {
    skip_if_not(file.exists("../../jamovi/0000.yaml"))
    version <- read.dcf("../../DESCRIPTION", "Version")[[1]]
    for (f in c("jamovi/0000.yaml", "jamovi/latentmod.a.yaml", "CITATION.cff"))
        expect_match(paste(readLines(file.path("../..", f), encoding = "UTF-8"), collapse = "\n"),
                     paste0("\nversion: ['\"]?", gsub(".", "[.]", version, fixed = TRUE), "['\"]?\n"))
    expect_match(readLines("../../NEWS.md", 1), version, fixed = TRUE)
})
