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


S3 <- list(X=paste0('x', 1:3), Z=paste0('z', 1:3), Y=paste0('y', 1:3))
sim <- function(n, bxx=0, bxz=0, bx=.4, bz=.3, r=.3) {
    X <- rnorm(n); Z <- r * X + sqrt(1 - r^2) * rnorm(n)
    Y <- bx * X + bz * Z + bxx * X^2 + bxz * X * Z + rnorm(n, sd=.7)
    f <- function(F, p) setNames(as.data.frame(sapply(c(1, .9, .8), function(l) l * F + rnorm(n, sd=.6))), paste0(p, 1:3))
    cbind(f(X, 'x'), f(Z, 'z'), f(Y, 'y'), w=Z)
}
for (me in .MO_METHODS) test_that(paste('recovers known effects', me), {
    set.seed(42); d <- sim(20000, bxx=.2, bxz=.25)
    p <- .mo_path_table(.mo_fit(d, S3, list(Y=c('X','Z','X:X','X:Z')), me))
    expect_lt(max(abs(p$est - c(.4, .3, .2, .25)) / p$se), 4)
    # latent x observed
    d <- sim(20000, bxz=.25)
    p <- .mo_path_table(.mo_fit(d, S3[c('X','Y')], list(Y=c('X','w','X:w')), me))
    expect_lt(max(abs(p$est - c(.4, .3, .25)) / p$se), 4)
})
test_that('any column name is accepted', {
    set.seed(1); d <- sim(500, bxz=.3); e <- d; names(e) <- paste('Ítem nº', names(d), '(a:b)')
    con <- lapply(S3, function(v) paste('Ítem nº', v, '(a:b)'))
    names(con) <- c('Apoyo social', 'Estrés', 'Y 1')
    a <- .mo_path_table(.mo_fit(d, S3, list(Y=c('X','Z','X:Z'))))
    b <- .mo_path_table(.mo_fit(e, con, list('Y 1'=c('Apoyo social','Estrés','Apoyo social:Estrés'))))
    expect_equal(a$est, b$est); expect_equal(b$term[3], 'Apoyo social:Estrés')
})
test_that('declaration errors are clear', {
    d <- sim(50)
    expect_error(.mo_build(d, S3, list(Y=c('X','X:Z'))), 'no main effect')
    expect_error(.mo_build(d, S3, list(Y=c('X','Z','X:Z','Z:X'))), 'twice')
    expect_error(.mo_build(d, S3, list(Y=c('X','Z','X:Z:Z'))), 'two-way')
    expect_error(.mo_build(d, c(S3, list(Q='nope')), list(Y=c('X','Z','X:Z'))), 'Not found')
})
