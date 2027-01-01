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
# Product-indicator engine.
# ES: Motor de indicadores producto.
#
# Description
#   Builds and estimates latent interactions and quadratic effects directly on
#   lavaan with four product-indicator methods: double centering (Lin et al., 2010), residual
#   centering (Little et al., 2006), unconstrained (Marsh et al., 2004) and
#   constrained (Algina & Moulder, 2001). Product pairing and the default
#   residual covariances match the modsem package (MIT, Slupphaug et al.,
#   2025), which is used only as the reference of the tests. Two deliberate
#   differences with modsem 1.0.24: the residual variance of a squared
#   indicator in the constrained method, and residual centering with missing
#   data (validation/README.md).
#
# Workflow
#   1. Give every construct and variable a safe internal name
#   2. Create the product indicators of the chosen method
#   3. Write the lavaan syntax (constraints for UCA and CA)
#   4. Estimate, and read paths, simple slopes and Johnson-Neyman limits
#
# ES: Descripción
#   Construye y estima interacciones latentes y efectos cuadráticos
#   directamente sobre lavaan con cuatro métodos de indicadores producto: doble centrado, centrado
#   residual, no restringido y restringido. El paquete modsem se usa solo como
#   referencia en las pruebas; hay dos diferencias deliberadas con modsem
#   1.0.24 (validation/README.md).
#
# ES: Flujo
#   1. Dar a cada constructo y variable un nombre interno seguro
#   2. Crear los indicadores producto del método elegido
#   3. Escribir la sintaxis de lavaan (restricciones en UCA y CA)
#   4. Estimar, y leer rutas, pendientes simples y límites de Johnson-Neyman
# -----------------------------------------------------------------------------

.MO_METHODS <- c('dblcent', 'rca', 'uca', 'ca', 'sam')

.mo_build <- function(data, constructs, paths, method='dblcent') {

    method <- match.arg(method, .MO_METHODS)
    terms <- unique(unlist(paths, use.names=FALSE))
    prods <- grep(':', terms, value=TRUE, fixed=TRUE)
    elems <- strsplit(prods, ':', fixed=TRUE)
    if (any(lengths(elems) != 2))
        stop('Only two-way interactions are supported')
    key <- vapply(elems, function(e) paste(sort(e), collapse=':'), '')
    if (anyDuplicated(key))
        stop('The same interaction is declared twice')
    for (e in unique(unlist(elems)))
        for (y in names(paths))
            if (any(vapply(elems, function(p) e %in% p, NA) & prods %in% paths[[y]]) && ! e %in% paths[[y]])
                stop(sprintf("'%s' takes part in an interaction on '%s' but has no main effect on it", e, y))

    # internal names, so that any column or construct name is safe in lavaan
    lat <- names(constructs)
    obs <- setdiff(unique(c(setdiff(terms, prods), unlist(elems), names(paths))), lat)
    inds <- unlist(constructs, use.names=FALSE)
    if (anyDuplicated(c(inds, obs)))
        stop('A variable is used more than once in the model')
    miss <- setdiff(c(inds, obs), names(data))
    if (length(miss))
        stop('Not found in the data: ', paste(miss, collapse=', '))
    vn <- stats::setNames(paste0('v', seq_along(c(inds, obs))), c(inds, obs))
    fn <- c(stats::setNames(paste0('F', seq_along(lat)), lat), vn[obs])
    d <- data[names(vn)]
    names(d) <- vn
    meas <- lapply(constructs, function(v) unname(vn[v]))
    names(meas) <- fn[lat]
    indsOf <- function(f) if (is.null(meas[[f]])) f else meas[[f]]
    isLat <- function(f) f %in% names(meas)

    ctr <- function(v) v - mean(v, na.rm=TRUE)

    # SAM (Rosseel et al., 2025): lavaan computes the moments of X:Z from the
    # measurement model, so there are no products. Centred data only change the
    # intercepts, and keep each main effect at the mean of the other component.
    # ES: SAM: lavaan calcula los momentos de X:Z desde el modelo de medida, sin
    # productos. Centrar los datos solo cambia los interceptos.
    if (method == 'sam') {
        if ( ! length(constructs) || any(lengths(constructs) < 3))
            stop('SAM needs at least three indicators per construct')
        tn <- c(fn, vapply(elems, function(e) paste(fn[e], collapse=':'), ''))
        names(tn) <- c(names(fn), prods)
        d[] <- lapply(d, ctr)
        reg <- vapply(names(paths), function(y) { x <- unname(tn[paths[[y]]])
            paste(fn[[y]], '~', paste0(.mo_coef_name(fn[[y]], x), '*', x, collapse=' + ')) }, '')
        syn <- c(mapply(function(f, v) paste(f, '=~', paste(v, collapse=' + ')), names(meas), meas), reg)
        return(list(syntax=paste(unname(syn), collapse='\n'), data=d, method=method, paths=paths,
                    products=list(), names=c(tn, vn[setdiff(names(vn), names(tn))])))
    }
    P <- lapply(elems, function(e) {
        a <- fn[[e[1]]]; b <- fn[[e[2]]]
        ia <- indsOf(a); ib <- indsOf(b)
        if (method == 'ca') {       # matched pairs, recycling the shorter set
            n <- max(length(ia), length(ib))
            pr <- data.frame(a=rep_len(ia, n), b=rep_len(ib, n))
        } else {                    # all products; each square/cross once
            pr <- expand.grid(a=ia, b=ib, stringsAsFactors=FALSE)
            if (a == b)
                pr <- pr[match(pr$a, ia) >= match(pr$b, ib), ]
        }
        pr$p <- paste0(pr$a, 'x', pr$b)
        list(a=a, b=b, pairs=pr, latent=isLat(a) || isLat(b),
             name=if (isLat(a) || isLat(b)) paste0(a, 'x', b) else pr$p)
    })
    names(P) <- prods
    tn <- c(fn, vapply(P, `[[`, '', 'name'))

    # data
    for (p in P) {
        src <- d[unique(c(p$pairs$a, p$pairs$b))]
        cen <- as.data.frame(lapply(src, ctr))
        m <- mapply(function(a, b) cen[[a]] * cen[[b]], p$pairs$a, p$pairs$b)
        m <- matrix(m, nrow=nrow(d), dimnames=list(NULL, p$pairs$p))
        if (method == 'dblcent')
            m <- apply(m, 2, ctr)
        if (method == 'rca') {      # raw and centred products share residuals
            ok <- stats::complete.cases(src)
            r <- stats::lm.fit(cbind(1, as.matrix(src[ok, , drop=FALSE])), m[ok, , drop=FALSE])$residuals
            m[] <- NA
            m[ok, ] <- r
        }
        d <- cbind(d, m)
    }

    # syntax
    constrained <- method == 'ca' && any(vapply(P, `[[`, NA, 'latent'))
    labelled <- constrained || (method == 'uca' && any(vapply(P, `[[`, NA, 'latent')))
    L <- function(v) paste0('l_', v)
    TH <- function(v) paste0('t_', v)
    V <- function(f) paste0('v_', f)
    C <- function(a, b) paste0('c_', paste(sort(c(a, b)), collapse='_'))
    G <- .mo_coef_name
    load <- function(f, v) paste(f, '=~', paste0(if (constrained) paste0(L(v), '*'), v, collapse=' + '))

    syn <- mapply(load, names(meas), meas)
    for (p in P) if (p$latent)
        syn <- c(syn, load(p$name, p$pairs$p))
    reg <- lapply(paths, function(x) unname(tn[x]))
    names(reg) <- fn[names(paths)]
    for (y in names(reg))
        syn <- c(syn, paste(y, '~', paste0(G(y, reg[[y]]), '*', reg[[y]], collapse=' + ')))

    if (method != 'ca') {
        # products sharing an indicator may have correlated residuals, within and
        # across terms; not for latent x observed, where they would not be identified
        u <- do.call(rbind, lapply(P, function(p)
            if (isLat(p$a) && isLat(p$b) && ! .mo_all_share(p$pairs)) p$pairs))
        for (i in seq_len(NROW(u))[-1]) for (j in seq_len(i - 1))
            if (.mo_share(u, i, j))
                syn <- c(syn, paste(u$p[i], '~~', u$p[j]))
    }

    if (labelled) {
        endo <- names(reg)
        exo <- setdiff(unique(c(names(meas), unlist(reg))), endo)
        syn <- c(syn, sprintf('%s ~~ %s*%s', c(exo, endo), V(c(exo, endo)), c(exo, endo)))
        own <- function(a, b) any(vapply(P, function(p)
            p$latent && ((a == p$name && b %in% c(p$a, p$b)) || (b == p$name && a %in% c(p$a, p$b))), NA))
        for (i in seq_along(exo)[-1]) for (j in seq_len(i - 1))
            syn <- c(syn, sprintf('%s ~~ %s*%s', exo[i],
                if (constrained && own(exo[i], exo[j])) '0' else C(exo[i], exo[j]), exo[j]))

        # implied covariance of two structural variables, as an expression
        depth <- function(f, seen=character()) {
            if (f %in% seen) stop('UCA and CA need a recursive model (no feedback loops)')
            if (! f %in% endo) 0 else 1 + max(vapply(reg[[f]], depth, 0, seen=c(seen, f)))
        }
        cv <- function(a, b) {
            if (depth(a) < depth(b)) { t <- a; a <- b; b <- t }
            if (depth(a) == 0)
                return(if (a == b) V(a) else if (constrained && own(a, b)) '0' else C(a, b))
            s <- vapply(reg[[a]], function(x) paste0(G(a, x), '*', cv(x, b)), '')
            if (a == b) s <- c(s, V(a))
            paste0('(', paste(s, collapse=' + '), ')')
        }

        for (p in P) if (p$latent) {
            syn <- c(syn, sprintf('%s ~ m_%s*1', p$name, p$name),
                     sprintf('m_%s == %s', p$name, cv(p$a, p$b)))
            if ( ! constrained) next
            pr <- p$pairs; n <- nrow(pr); quad <- p$a == p$b
            va <- cv(p$a, p$a); vb <- cv(p$b, p$b)
            # an observed element is its own error-free indicator
            la <- if (isLat(p$a)) L(pr$a) else rep('1', n)
            lb <- if (isLat(p$b)) L(pr$b) else rep('1', n)
            ta <- if (isLat(p$a)) TH(pr$a) else rep('0', n)
            tb <- if (isLat(p$b)) TH(pr$b) else rep('0', n)
            tv <- if (quad)     # squared indicators: Var(2*l*F*e + e^2)
                      sprintf('4*%s^2*%s*%s + 2*%s^2', la, va, ta, ta)
                  else
                      sprintf('%s^2*%s*%s + %s^2*%s*%s + %s*%s', la, va, tb, lb, vb, ta, ta, tb)
            syn <- c(syn, sprintf('v_%s == %s*%s + %s^2', p$name, va, vb, cv(p$a, p$b)),
                     sprintf('%s == %s*%s', L(pr$p), la, lb),
                     sprintf('%s ~~ %s*%s', pr$p, TH(pr$p), pr$p),
                     sprintf('%s == %s', TH(pr$p), tv))
            for (i in seq_len(n)[-1]) for (j in seq_len(i - 1)) {
                sa <- pr$a[i] == pr$a[j]; sb <- pr$b[i] == pr$b[j]
                if (quad || ! (sa || sb)) next
                rhs <- if (sa && isLat(p$a)) sprintf('%s*%s*%s*%s', lb[i], lb[j], vb, ta[i])
                       else if (sb && isLat(p$b)) sprintf('%s*%s*%s*%s', la[i], la[j], va, tb[i])
                       else next
                r <- paste0('r_', pr$p[i], '_', pr$p[j])
                syn <- c(syn, sprintf('%s ~~ %s*%s', pr$p[i], r, pr$p[j]), sprintf('%s == %s', r, rhs))
            }
        }
        if (constrained) {
            e <- unique(unlist(lapply(P, function(p) if (p$latent)
                c(if (isLat(p$a)) p$pairs$a, if (isLat(p$b)) p$pairs$b))))
            syn <- c(syn, sprintf('%s ~~ %s*%s', e, TH(e), e))
        }
    }

    pn <- unlist(lapply(P, function(p) stats::setNames(p$pairs$p,
        paste0(names(vn)[match(p$pairs$a, vn)], ':', names(vn)[match(p$pairs$b, vn)]))))
    names(pn) <- unlist(lapply(P, function(p)
        paste0(names(vn)[match(p$pairs$a, vn)], ':', names(vn)[match(p$pairs$b, vn)])))
    list(syntax=paste(unname(unlist(syn)), collapse='\n'), data=d, method=method,
         paths=paths, products=lapply(P, `[[`, 'pairs'), names=c(tn, vn[setdiff(names(vn), names(tn))], pn[! pn %in% tn]))
}

.mo_share <- function(u, i, j) any(c(u$a[i], u$b[i]) %in% c(u$a[j], u$b[j]))

.mo_all_share <- function(u) {
    for (i in seq_len(nrow(u))[-1]) for (j in seq_len(i - 1))
        if ( ! .mo_share(u, i, j)) return(FALSE)
    nrow(u) > 1
}

# Estimate the model. Extra arguments (estimator, missing) go to lavaan and are
# kept, because the test of an interaction refits the same model.
# ES: Estimar el modelo. Los argumentos adicionales van a lavaan y se guardan,
# porque la prueba de una interacción reestima el mismo modelo.
.mo_fit <- function(data, constructs, paths, method='dblcent', ...) {
    m <- .mo_build(data, constructs, paths, method)
    m$args <- list(...)
    m$fit <- .mo_estimate(m, m$syntax)
    # only what is reported: a 0/1 moderator split in halves can leave the
    # variance of the moderator itself without a standard error
    # ES: solo lo que se informa: un moderador 0/1 partido en mitades puede
    # dejar sin error estándar la varianza del propio moderador
    if (method == 'sam' && ! identical(m$args$se, 'none')) {
        pe <- lavaan::parameterEstimates(m$fit)
        if (anyNA(c(pe$se[pe$op == '~'], .mo_loadings(m)$se)))
            stop('SAM gave no standard errors for this model')
    }
    m
}

# lavaan call of each method. SAM has its own estimator and standard errors, so
# the options of sem() do not apply to it; missing values are excluded before.
# ES: Llamada a lavaan de cada método. SAM tiene su propio estimador y errores
# estándar: las opciones de sem() no se le aplican.
.mo_estimate <- function(m, syntax) {
    if (m$method != 'sam')
        return(do.call(lavaan::sem, c(list(model=syntax, data=m$data), m$args)))
    if (anyNA(m$data)) stop('SAM needs complete cases')
    se <- if (identical(m$args$se, 'none')) 'none' else 'local'
    lavaan::sam(syntax, data=m$data, sam.method='local', se=se)
}

# Label of a coefficient in the lavaan syntax.
# ES: Etiqueta de un coeficiente en la sintaxis de lavaan.
.mo_coef_name <- function(y, x) paste0('b_', y, '_', gsub(':', 'x', x, fixed=TRUE))
.mo_coef <- function(m, y, terms) .mo_coef_name(m$names[[y]], m$names[terms])

# Structural coefficients. In the standardized solution the product is scaled
# by sd(X)*sd(Z), not by its own sd.
.mo_path_table <- function(m, level=.95) {
    pe <- lavaan::parameterEstimates(m$fit, level=level)
    pe <- pe[pe$op == '~', ]
    ss <- lavaan::standardizedSolution(m$fit)
    ss <- ss[ss$op == '~', ]
    i <- match(paste(pe$lhs, pe$rhs), paste(ss$lhs, ss$rhs))
    S <- lavaan::lavInspect(m$fit, 'cov.all')
    f <- vapply(pe$rhs, function(x) {
        term <- names(m$names)[match(x, m$names)]
        if ( ! grepl(':', term, fixed=TRUE)) return(1)
        e <- m$names[strsplit(term, ':', fixed=TRUE)[[1]]]
        sqrt(S[e[1], e[1]] * S[e[2], e[2]] / S[x, x])
    }, 0)
    un <- function(v) names(m$names)[match(v, m$names)]
    data.frame(outcome=un(pe$lhs), term=un(pe$rhs), est=pe$est, se=pe$se, z=pe$z,
               p=pe$pvalue, lower=pe$ci.lower, upper=pe$ci.upper,
               std=ss$est.std[i] * f, std.se=ss$se[i] * f, row.names=NULL)
}

# Loadings. lavaan leaves the measurement model out of the SAM estimates unless
# remove.step1 is FALSE.
# ES: Cargas. lavaan omite el modelo de medida en SAM si remove.step1 no es FALSE.
.mo_loadings <- function(m) {
    pe <- lavaan::parameterEstimates(m$fit, standardized=TRUE, remove.step1=FALSE)
    pe[pe$op == '=~', ]
}

# b and its covariance for the slope of x along z: slope(z) = b[1] + k*b[2]*z
.mo_slope_parts <- function(m, x, z, y) {
    t <- intersect(c(paste0(x, ':', z), paste0(z, ':', x)), m$paths[[y]])
    if ( ! length(t)) stop('That interaction is not in the model')
    l <- .mo_coef(m, y, c(x, t[1]))
    k <- if (x == z) 2 else 1
    D <- diag(c(1, k))
    list(b=as.vector(D %*% lavaan::coef(m$fit)[l]),
         V=D %*% unclass(lavaan::vcov(m$fit))[l, l] %*% D,
         sd=sqrt(lavaan::lavInspect(m$fit, 'cov.all')[m$names[[z]], m$names[[z]]]))
}

# at: moderator values in SD units from its mean
.mo_slopes <- function(m, x, z, y, at=c(-1, 0, 1), level=.95) {
    s <- .mo_slope_parts(m, x, z, y)
    v <- at * s$sd
    q <- stats::qnorm(1 - (1 - level) / 2)
    row <- function(est, se) data.frame(est=est, se=se, z=est / se,
        p=2 * stats::pnorm(-abs(est / se)), lower=est - q * se, upper=est + q * se)
    w <- diff(range(v))
    list(slopes=cbind(at=at, value=v, row(s$b[1] + s$b[2] * v,
             sqrt(s$V[1, 1] + v^2 * s$V[2, 2] + 2 * v * s$V[1, 2]))),
         difference=row(w * s$b[2], w * sqrt(s$V[2, 2])))
}

# Johnson-Neyman: 'within' = significant between the limits, 'outside' = beyond
# them, 'above'/'below' = one limit, 'always'/'never' = no limit
.mo_jn <- function(m, x, z, y, level=.95, df=lavaan::nobs(m$fit) - length(lavaan::coef(m$fit))) {
    s <- .mo_slope_parts(m, x, z, y)
    q <- stats::qt(1 - (1 - level) / 2, if (df < 1) Inf else df)
    a <- s$b[2]^2 - q^2 * s$V[2, 2]
    b <- 2 * (s$b[1] * s$b[2] - q^2 * s$V[1, 2])
    c <- s$b[1]^2 - q^2 * s$V[1, 1]
    disc <- b^2 - 4 * a * c
    if (a == 0)
        return(list(limits=if (b != 0) -c / b, region=if (b > 0) 'above' else if (b < 0) 'below'
                    else if (c > 0) 'always' else 'never', sd=s$sd))
    if (disc < 0)
        return(list(limits=numeric(), region=if (a > 0) 'always' else 'never', sd=s$sd))
    list(limits=sort((-b + c(-1, 1) * sqrt(disc)) / (2 * a)),
         region=if (a > 0) 'outside' else 'within', sd=s$sd)
}

