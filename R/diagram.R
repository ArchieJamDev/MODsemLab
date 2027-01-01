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
# Path diagram of the model, in the usual SEM notation.
# ES: Diagrama de rutas del modelo, en la notación habitual de SEM.
#
# Description
#   Ellipses are latent constructs, rectangles are observed variables. A
#   moderation is an arrow from the moderator to the middle of the path it
#   moderates; a quadratic effect, a curved arrow next to its path. Everything
#   is computed in pixels, so nodes keep their size whatever the model.
#
# ES: Descripción
#   Elipses para constructos latentes y rectángulos para variables observadas.
#   Una moderación es una flecha del moderador al centro de la ruta que modera;
#   un efecto cuadrático, una flecha curva junto a su ruta. Todo se calcula en
#   píxeles: los nodos conservan su tamaño en cualquier modelo.
# -----------------------------------------------------------------------------

# Pixels per layout unit, half sizes of the nodes, and height of the caption.
# ES: Píxeles por unidad, medios tamaños de los nodos y alto de la leyenda.
.MO_DRAW <- list(px = c(86, 70), ellipse = c(64, 30), box = c(38, 13), margin = 20, note = 58)

# Column of each construct: one after its last predictor.
# ES: Columna de cada constructo: la siguiente a su último predictor.
.mo_layers <- function(labels, from, to) {
    layer <- stats::setNames(integer(length(labels)), labels)
    repeat {
        new <- layer
        for (i in seq_along(from)) new[to[i]] <- max(new[to[i]], new[from[i]] + 1L)
        if (identical(new, layer)) return(layer)
        layer <- new
    }
}

# Nodes of the diagram, from the options alone, so that .init() can size the
# image before the estimation.
# ES: Nodos del diagrama, solo con las opciones: .init() fija el tamaño de la
# imagen antes de estimar.
.mo_diagram_nodes <- function(model, indicators) {
    labels <- model$labels[model$used]
    vars <- stats::setNames(model$vars[model$used], labels)
    latent <- lengths(vars) > 1
    p <- model$paths
    main <- p[p$kind == "main", , drop = FALSE]
    inter <- p[p$kind == "interaction", , drop = FALSE]
    # indicators get a prefix: one may be called like a construct
    # ES: los indicadores llevan prefijo: uno puede llamarse como un constructo
    ind <- lapply(stats::setNames(labels, labels), function(l)
        if (indicators && latent[[l]]) paste0("i\r", vars[[l]]) else character(0))
    links <- data.frame(from = main$from, to = main$to, weight = rep(1, nrow(main)))
    pull <- data.frame(from = inter$m, to = inter$x, weight = rep(.5, nrow(inter)))
    layer <- .mo_layers(labels, main$from, main$to)
    arr <- .mo_sem_arrange(data.frame(label = labels, layer = unname(layer)), rbind(links, pull), lengths(ind))
    mods <- data.frame(pred = inter$x, mod = inter$m, out = inter$to)
    at <- .mo_sem_tree(arr, links, mods, ind, .MO_TREE)
    d <- .MO_DRAW
    own <- unlist(ind, use.names = FALSE)
    name <- c(labels, own)
    shape <- c(ifelse(latent, "ellipse", "observed"), rep("box", length(own)))
    size <- rbind(ellipse = d$ellipse, observed = c(d$ellipse[1], d$box[2] + 9), box = d$box)
    nodes <- data.frame(name = name, label = c(labels, sub("^i\r", "", own)), shape = shape,
                        owner = c(rep(NA, length(labels)), rep(labels, lengths(ind))),
                        x = unname(at$along[name]) * d$px[1], y = unname(at$across[name]) * d$px[2],
                        rx = unname(size[shape, 1]), ry = unname(size[shape, 2]))
    nodes$x <- nodes$x - min(nodes$x - nodes$rx) + d$margin
    nodes$y <- nodes$y - min(nodes$y - nodes$ry) + d$margin
    # room for the curve of a quadratic effect / sitio para la curva cuadrática
    extra <- if (any(p$kind == "quadratic")) 30 else 0
    nodes$y <- nodes$y + extra
    list(nodes = nodes, width = max(nodes$x + nodes$rx) + d$margin,
         height = max(nodes$y + nodes$ry) + d$margin + extra)
}

# Where the line from the centre of a node towards (x, y) leaves its border.
# ES: Dónde sale del borde de un nodo la línea de su centro hacia (x, y).
.mo_border <- function(node, x, y, gap = 2) {
    dx <- x - node$x; dy <- y - node$y
    len <- sqrt(dx^2 + dy^2)
    if (len == 0) return(c(node$x, node$y))
    ux <- dx / len; uy <- dy / len
    r <- if (node$shape == "ellipse") 1 / sqrt((ux / node$rx)^2 + (uy / node$ry)^2)
         else min(if (ux != 0) node$rx / abs(ux) else Inf, if (uy != 0) node$ry / abs(uy) else Inf)
    c(node$x + ux * (r + gap), node$y + uy * (r + gap))
}

# Points of an arrow; bend moves its middle sideways, in pixels.
# ES: Puntos de una flecha; bend desplaza su centro hacia un lado, en píxeles.
.mo_arrow <- function(a, b, bend = 0) {
    t <- seq(0, 1, length.out = 60)
    d <- b - a
    side <- c(-d[2], d[1]) / max(sqrt(sum(d^2)), 1)
    mid <- (a + b) / 2 + 2 * bend * side
    cbind((1 - t)^2 * a[1] + 2 * t * (1 - t) * mid[1] + t^2 * b[1],
          (1 - t)^2 * a[2] + 2 * t * (1 - t) * mid[2] + t^2 * b[2])
}

# Everything the plot needs. est: model$paths with value and sig; loadings:
# named by indicator; r2: named by construct.
# ES: Todo lo que necesita el gráfico.
.mo_diagram_state <- function(model, drawn, est, loadings, r2, caption, digits = 2) {
    nodes <- drawn$nodes
    node <- function(name) as.list(nodes[match(name, nodes$name), ])
    text <- function(v, sig = FALSE) paste0(sub("^-", "\u2212", formatC(v, format = "f", digits = digits)),
                                            if (isTRUE(sig)) "*")
    join <- function(from, to, bend = 0) {
        a <- node(from); b <- node(to)
        if (!bend) return(.mo_arrow(.mo_border(a, b$x, b$y), .mo_border(b, a$x, a$y)))
        # a curve leaves and arrives beside the straight path
        # ES: una curva sale y llega junto a la ruta recta
        top <- .mo_arrow(c(a$x, a$y), c(b$x, b$y), bend)[30, ]
        .mo_arrow(.mo_border(a, top[1], top[2]), .mo_border(b, top[1], top[2]), bend)
    }
    arrows <- list()
    add <- function(points, kind, label, sig) arrows[[length(arrows) + 1]] <<-
        list(points = points, kind = kind, label = label, sig = sig)
    main <- est[est$kind == "main", ]
    for (i in seq_len(nrow(main))) add(join(main$from[i], main$to[i]), "path", text(main$value[i], main$sig[i]), main$sig[i])
    for (i in which(est$kind == "interaction")) {
        target <- join(est$x[i], est$to[i])[30, ]
        m <- node(est$m[i])
        add(.mo_arrow(.mo_border(m, target[1], target[2]), target), "moderation", text(est$value[i], est$sig[i]), est$sig[i])
    }
    centres <- as.matrix(nodes[is.na(nodes$owner) | nodes$shape != "ellipse", c("x", "y")])
    for (i in which(est$kind == "quadratic")) {
        # the side with more room / el lado con más sitio
        both <- lapply(c(-42, 42), function(b) join(est$x[i], est$to[i], b))
        room <- vapply(both, function(p) min(sqrt((centres[, 1] - p[30, 1])^2 + (centres[, 2] - p[30, 2])^2)), 0)
        add(both[[which.max(room)]], "quadratic", paste0(est$x[i], "\u00b2: ", text(est$value[i], est$sig[i])), est$sig[i])
    }
    boxes <- nodes[nodes$shape == "box", ]
    for (i in seq_len(nrow(boxes)))
        add(join(boxes$owner[i], boxes$name[i]), "loading", text(loadings[[boxes$label[i]]]), TRUE)
    has <- is.na(nodes$owner) & nodes$label %in% names(r2)
    nodes$r2 <- NA_character_
    nodes$r2[has] <- paste("R\u00b2 =", formatC(r2[nodes$label[has]], format = "f", digits = digits))
    list(nodes = nodes, arrows = .mo_place_labels(arrows, nodes), caption = caption, width = drawn$width, height = drawn$height)
}

# Position of each coefficient on its arrow: the point nearest to the middle
# where it covers no other arrow, node or coefficient.
# ES: Posición de cada coeficiente: el punto más cercano al centro de su flecha
# donde no tapa otra flecha, nodo ni coeficiente.
.mo_place_labels <- function(arrows, nodes) {
    taken <- matrix(0, 0, 3)
    first <- c(moderation = 1, quadratic = 2, path = 3, loading = 4)
    for (i in order(first[vapply(arrows, `[[`, "", "kind")])) {
        a <- arrows[[i]]
        half <- 3.4 * nchar(a$label) + 4
        others <- do.call(rbind, lapply(arrows[-i], `[[`, "points"))
        # the first and last stretch stay clear: the arrowhead must be seen
        # ES: los extremos quedan libres: la punta debe verse
        spots <- if (a$kind == "loading") 24:44 else 10:48
        cost <- vapply(spots, function(s) {
            at <- a$points[s, ]
            sum(abs(others[, 1] - at[1]) < half & abs(others[, 2] - at[2]) < 9) +
                100 * sum(abs(taken[, 1] - at[1]) < taken[, 3] + half & abs(taken[, 2] - at[2]) < 16) +
                100 * sum(abs(nodes$x - at[1]) < nodes$rx + half & abs(nodes$y - at[2]) < nodes$ry + 8)
        }, 0)
        best <- spots[order(cost, abs(spots - (if (a$kind == "loading") 36 else 30)))[1]]
        arrows[[i]]$at <- a$points[best, ]
        taken <- rbind(taken, c(a$points[best, ], half))
    }
    arrows
}

# Lines and font size that fit a name in its node.
# ES: Líneas y tamaño de letra con que un nombre cabe en su nodo.
.mo_fit_text <- function(label, width, height, size) {
    for (s in seq(size, 6, by = -.5)) {
        lines <- strwrap(label, max(floor(width / (.56 * s)), 4))
        if (max(nchar(lines)) * .56 * s <= width && length(lines) * 1.15 * s <= height) break
    }
    list(text = paste(lines, collapse = "\n"), size = s)
}

.mo_plot_diagram <- function(state, theme) {
    ink <- theme$color[1]
    nodes <- state$nodes
    pt <- .352778   # millimetres of one pixel at 72 dpi / milímetros por píxel
    # the nonlinear effects are what the module is about: they stand out
    # ES: los efectos no lineales son el tema del módulo: se destacan
    colour <- function(kind) if (kind %in% c("moderation", "quadratic")) theme$color[2] else ink
    p <- ggplot2::ggplot()
    for (a in state$arrows) {
        d <- data.frame(x = a$points[, 1], y = a$points[, 2])
        p <- p + ggplot2::geom_path(ggplot2::aes(x, y), d, colour = colour(a$kind),
            linewidth = switch(a$kind, loading = .35, path = .7, 1),
            linetype = if (isFALSE(a$sig)) "dashed" else "solid",
            arrow = grid::arrow(length = grid::unit(if (a$kind == "loading") 5 else 8, "pt"), type = "closed", angle = 22))
    }
    t <- seq(0, 2 * pi, length.out = 80)
    for (i in seq_len(nrow(nodes))) {
        n <- nodes[i, ]
        d <- if (n$shape == "ellipse") data.frame(x = n$x + n$rx * cos(t), y = n$y + n$ry * sin(t))
             else data.frame(x = n$x + n$rx * c(-1, 1, 1, -1), y = n$y + n$ry * c(-1, -1, 1, 1))
        p <- p + ggplot2::geom_polygon(ggplot2::aes(x, y), d, colour = ink, linewidth = if (n$shape == "box") .4 else .7,
                                       fill = if (n$shape == "box") theme$fill[1] else theme$fill[2])
        r2 <- !is.na(n$r2)
        fit <- .mo_fit_text(n$label, 2 * n$rx * (if (n$shape == "ellipse") .8 else .92),
                            2 * n$ry * (if (n$shape == "ellipse") .74 else .95) - 12 * r2, if (n$shape == "box") 11 else 12.5)
        p <- p + ggplot2::annotate("text", x = n$x, y = n$y + 6 * r2, label = fit$text, size = fit$size * pt,
                                   lineheight = .95, colour = ink, fontface = if (n$shape == "box") "plain" else "bold")
        if (r2) {
            low <- (length(strsplit(fit$text, "\n")[[1]]) * 1.15 * fit$size) / 2
            p <- p + ggplot2::annotate("text", x = n$x, y = n$y - low - 1, label = n$r2, size = 10 * pt, colour = ink)
        }
    }
    for (a in state$arrows) {
        size <- if (a$kind == "loading") 10 else 11.5
        bold <- a$kind %in% c("moderation", "quadratic")
        half <- nchar(a$label) * (if (bold) .31 else .28) * size + 2
        p <- p + ggplot2::annotate("rect", xmin = a$at[1] - half, xmax = a$at[1] + half, ymin = a$at[2] - size * .62,
                                   ymax = a$at[2] + size * .62, fill = theme$fill[1]) +
            ggplot2::annotate("text", x = a$at[1], y = a$at[2], label = a$label, size = size * pt,
                              colour = ink, fontface = if (bold) "bold" else "plain")
    }
    note <- paste(strwrap(state$caption, floor(state$width / 5.6)), collapse = "\n")
    p <- p + ggplot2::annotate("text", x = 12, y = -4, label = note, size = 10.5 * pt, hjust = 0, vjust = 1,
                               colour = ink, lineheight = 1)
    p + ggplot2::coord_fixed(xlim = c(0, state$width), ylim = c(-.MO_DRAW$note, state$height), expand = FALSE) +
        ggplot2::theme_void() +
        ggplot2::theme(plot.background = ggplot2::element_rect(fill = theme$fill[1], colour = NA))
}
