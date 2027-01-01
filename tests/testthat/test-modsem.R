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


# Reference tests against modsem. modsem must be installed separately: listing
# it in DESCRIPTION (Suggests included) would bundle it into the .jmo.
skip_if_not_installed('modsem')
TOL <- 1e-4

load_ms <- function(n) { e <- new.env()
    f <- Sys.getenv('MODSEM_DATA')
    if (nzchar(f)) load(file.path(f, paste0(n, '.rda')), e) else data(list=n, package='modsem', envir=e)
    as.data.frame(e[[n]]) }
one <- load_ms('oneInt'); tpb <- load_ms('TPB'); jor <- load_ms('jordan')
hs <- lavaan::HolzingerSwineford1939
S3 <- list(X=paste0('x', 1:3), Z=paste0('z', 1:3), Y=paste0('y', 1:3))
TP <- list(ATT=paste0('att', 1:5), SN=c('sn1','sn2'), PBC=paste0('pbc', 1:3), INT=paste0('int', 1:3), BEH=c('b1','b2'))
JO <- list(ENJ=paste0('enjoy', 1:5), CAREER=paste0('career', 1:4), SC=paste0('academic', 1:6))
HS <- list(visual=paste0('x', 1:3), textual=paste0('x', 4:6), speed=paste0('x', 7:9))

ref <- function(d, con, paths, method, ...) {
    syn <- c(mapply(function(f, v) paste(f, '=~', paste(v, collapse='+')), names(con), con),
             mapply(function(y, x) paste(y, '~', paste(x, collapse='+')), names(paths), paths))
    vars <- intersect(names(d), c(unlist(con), unlist(paths), names(paths)))
    suppressWarnings(modsem::modsem(paste(syn, collapse='\n'), d[vars], method=method, ...))
}

compare <- function(label, d, con, paths, methods=.MO_METHODS[1:4], probe=NULL, tol=TOL, ...) for (me in methods)
    test_that(paste(label, me), {
        r <- ref(d, con, paths, me, ...)
        m <- suppressWarnings(.mo_fit(d, con, paths, me, ...))
        L <- modsem::extract_lavaan(r)
        p <- .mo_path_table(m)
        g <- lavaan::parameterEstimates(L)
        i <- match(paste(p$outcome, gsub(':', '', p$term)), ifelse(g$op == '~', paste(g$lhs, g$rhs), NA))
        expect_false(anyNA(i))
        expect_equal(p$est, g$est[i], tolerance=tol)
        expect_equal(p$se, g$se[i], tolerance=tol)
        fm <- c('chisq', 'df', 'cfi', 'rmsea')
        expect_equal(unclass(lavaan::fitMeasures(m$fit, fm)), unclass(lavaan::fitMeasures(L, fm)), tolerance=tol)
        s <- suppressWarnings(modsem::standardized_estimates(r, correction=TRUE))
        j <- match(paste(p$outcome, gsub(':', '', p$term)), ifelse(s$op == '~', paste(s$lhs, gsub(':', '', s$rhs)), NA))
        expect_equal(p$std, s$est[j], tolerance=tol)
        if ( ! is.null(probe)) {
            q <- suppressMessages(modsem::simple_slopes(x=probe[1], z=probe[2], y=probe[3], model=r, vals_z=-1:1, vals_x=-1:1)[[1]])
            o <- .mo_slopes(m, probe[1], probe[2], probe[3])
            expect_equal(o$slopes$est, q$sig.slopes$slope.predictor, tolerance=tol)
            expect_equal(o$slopes$se, q$sig.slopes$std.error, tolerance=tol)
            expect_equal(o$difference$se, q$sig.diff_min_max$std.error, tolerance=tol)
        }
    })

compare('one interaction', one, S3, list(Y=c('X','Z','X:Z')), probe=c('X','Z','Y'))
compare('Holzinger', hs, HS, list(visual=c('speed','textual','speed:textual')), .MO_METHODS[1:3], c('speed','textual','visual'))
compare('Holzinger', hs, HS, list(visual=c('speed','textual','speed:textual')), 'ca', c('speed','textual','visual'), tol=1e-3)
compare('quadratic', one, S3, list(Y=c('X','Z','X:X')), .MO_METHODS[1:3], c('X','X','Y'))
compare('quadratic + interaction', one, S3, list(Y=c('X','Z','X:X','X:Z')), .MO_METHODS[1:3], c('X','Z','Y'))
compare('three terms', jor, JO, list(CAREER=c('ENJ','SC','ENJ:ENJ','SC:SC','ENJ:SC')), 'dblcent')
compare('endogenous moderator', tpb, TP, list(INT=c('ATT','SN','PBC'), BEH=c('INT','PBC','INT:PBC')), probe=c('INT','PBC','BEH'))
compare('latent x observed', one, S3[c('X','Y')], list(Y=c('X','z1','X:z1')), .MO_METHODS[1:3])
compare('observed x observed', one, list(), list(y1=c('x1','z1','x1:z1')), 'dblcent')
compare('MLR', one, S3, list(Y=c('X','Z','X:Z')), .MO_METHODS[1:4], estimator='MLR')
na <- one; set.seed(1); for (v in names(na)) na[sample(nrow(na), 60), v] <- NA
compare('listwise', na, S3, list(Y=c('X','Z','X:Z')), 'dblcent')
compare('FIML', na, S3, list(Y=c('X','Z','X:Z')), c('dblcent', 'uca'), missing='fiml')

test_that('Johnson-Neyman limits', {
    con <- HS; pa <- list(visual=c('speed','textual','speed:textual'))
    for (k in list(list(one, S3, list(Y=c('X','Z','X:Z')), c('X','Z','Y')),
                   list(tpb, TP, list(INT=c('ATT','SN','PBC'), BEH=c('INT','PBC','INT:PBC')), c('INT','PBC','BEH')),
                   list(hs, con, pa, c('speed','textual','visual')))) {
        r <- ref(k[[1]], k[[2]], k[[3]], 'dblcent')
        m <- .mo_fit(k[[1]], k[[2]], k[[3]], 'dblcent')
        pt <- modsem:::addMissingGroups(modsem:::getMissingLabels(modsem::parameter_estimates(r, label.renamed.prod=TRUE, colon.pi=TRUE)))
        g <- modsem:::getJN_GridDelta(k[[4]][1], k[[4]][2], k[[4]][3], pt, r, -3, 3, .05, .2, 1000, 2, FALSE, NULL, FALSE)
        j <- .mo_jn(m, k[[4]][1], k[[4]][2], k[[4]][3])
        expect_equal(j$limits, g$jn_points, tolerance=TOL)
        sig <- with(g$grid, significant)
        mine <- switch(j$region, always=rep(TRUE, 1000), never=rep(FALSE, 1000),
            outside=g$grid$z < j$limits[1] | g$grid$z > j$limits[2],
            within=g$grid$z > j$limits[1] & g$grid$z < j$limits[2])
        expect_equal(mine, sig)
    }
})
