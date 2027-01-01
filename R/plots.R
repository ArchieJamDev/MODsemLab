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
# Plots. Each function receives the state saved by .run() and jamovi's theme.
# ggtheme goes before the scales: it carries its own, which would win.
# ES: Gráficos. Cada función recibe el estado que guardó .run() y el tema.
# -----------------------------------------------------------------------------

.MO_PLOT_COLOURS <- function(theme, n) jmvcore::colorPalette(n, theme$palette, "color")

# A long axis title breaks into lines instead of being cut by the plot.
# ES: Un título de eje largo se parte en líneas en vez de cortarse.
.mo_wrap <- function(text) paste(strwrap(text, 26), collapse = "\n")

# Predicted outcome over the predictor at low, mean and high moderator.
# ES: Resultado predicho según el predictor con moderador bajo, medio y alto.
.mo_plot_slopes <- function(state, ggtheme, theme) {
    d <- state$curve
    p <- if (state$quadratic) {
        ggplot2::ggplot(d, ggplot2::aes(x, y)) +
            ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), fill = theme$fill[2], alpha = .25) +
            ggplot2::geom_line(colour = theme$color[1], linewidth = 1) + ggtheme
    } else {
        d$level <- factor(d$level, levels = state$values, labels = state$levels)
        col <- .MO_PLOT_COLOURS(theme, length(state$levels))
        ggplot2::ggplot(d, ggplot2::aes(x, y, colour = level, fill = level, linetype = level)) +
            ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper), colour = NA, alpha = .15) +
            ggplot2::geom_line(linewidth = 1) +
            ggtheme +
            ggplot2::scale_colour_manual(values = col, name = state$m) +
            ggplot2::scale_fill_manual(values = col, name = state$m) +
            ggplot2::scale_linetype_manual(values = c("dotted", "solid", "dashed"), name = state$m)
    }
    p + ggplot2::labs(x = state$xlab, y = .mo_wrap(state$ylab)) + ggplot2::theme(legend.position = "bottom")
}

# Effect of the predictor along the observed range of the moderator, with the
# distribution of the cases underneath, so nobody reads a region without cases.
# ES: Efecto del predictor en el rango observado del moderador, con la
# distribución de los casos debajo.
.mo_plot_jn <- function(state, ggtheme, theme) {
    d <- state$line
    col <- .MO_PLOT_COLOURS(theme, 2)
    d$part <- factor(ifelse(d$sig, state$labels[1], state$labels[2]), levels = state$labels)
    # each stretch is its own ribbon; otherwise separate regions would join
    # ES: cada tramo es su propia banda; si no, regiones separadas se unirían
    d$run <- cumsum(c(TRUE, d$sig[-1] != d$sig[-nrow(d)]))
    top <- ggplot2::ggplot(d, ggplot2::aes(z, est)) +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lower, ymax = upper, fill = part, group = run), alpha = .3) +
        ggplot2::geom_hline(yintercept = 0, colour = theme$color[1], linetype = "dashed") +
        ggplot2::geom_line(colour = theme$color[1], linewidth = 1) +
        ggtheme +
        ggplot2::scale_fill_manual(values = stats::setNames(col, state$labels), name = NULL, drop = FALSE) +
        ggplot2::labs(x = NULL, y = .mo_wrap(state$ylab)) + ggplot2::theme(legend.position = "top")
    if (length(state$limits))
        top <- top + ggplot2::geom_vline(xintercept = state$limits, colour = theme$color[1], linetype = "dotted")
    low <- ggplot2::ggplot(data.frame(z = state$scores), ggplot2::aes(z)) +
        ggplot2::geom_histogram(bins = 30, fill = theme$fill[2], colour = theme$color[1], linewidth = .2) +
        ggplot2::coord_cartesian(xlim = range(d$z)) +
        ggplot2::labs(x = state$xlab, y = NULL) + ggtheme +
        ggplot2::theme(axis.text.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
    patchwork::wrap_plots(top, low, ncol = 1, heights = c(3, 1))
}

# Estimate and interval of each nonlinear term by method.
# ES: Estimación e intervalo de cada término no lineal por método.
.mo_plot_compare <- function(state, ggtheme, theme) {
    d <- state$rows
    d$method <- factor(d$method, levels = rev(unique(d$method)))
    d$effect <- factor(d$effect, levels = unique(d$effect))
    ggplot2::ggplot(d, ggplot2::aes(est, method)) +
        ggplot2::geom_vline(xintercept = 0, colour = theme$color[1], linetype = "dashed") +
        ggplot2::geom_segment(ggplot2::aes(x = lower, xend = upper, yend = method), colour = theme$color[1]) +
        ggplot2::geom_point(size = 3, shape = 21, fill = theme$fill[2], colour = theme$color[1]) +
        ggplot2::facet_wrap(~effect, ncol = 1, scales = "free_x") +
        ggplot2::labs(x = state$xlab, y = NULL) + ggtheme +
        ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = .08))
}
