#
# Copyright (C) 2013-2025 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

.bpcsPpmFloor <- 1e-6

.bpcsLogPpm <- function(x) log10(pmax(x, .bpcsPpmFloor))

.bpcsFormatPpm <- function(x) {
  format(x, scientific = FALSE, trim = TRUE, big.mark = ",", drop0trailing = TRUE)
}

.bpcsPpmAxisLimits <- function(values) {
  finite <- values[is.finite(values)]
  if (!length(finite)) return(c(log10(.bpcsPpmFloor), 6))
  c(floor(min(finite) - 0.01), ceiling(max(finite) + 0.01))
}

.bpcsPpmAxis <- function(values, limits = NULL, y = FALSE, secAxis = ggplot2::waiver(), compact = FALSE) {
  if (is.null(limits)) {
    limits <- .bpcsPpmAxisLimits(values)
  }
  if (ceiling(limits[1L]) <= floor(limits[2L])) {
    breaks <- seq.int(ceiling(limits[1L]), floor(limits[2L]))
    if (compact) {
      breaks <- breaks[breaks >= log10(.bpcsPpmFloor) & breaks <= 6]
      if (length(breaks) > 5L)
        breaks <- breaks[round(seq(1L, length(breaks), length.out = 5L))]
    }
    ticks <- 10^breaks
  } else {
    ppmLimits <- 10^limits
    ticks <- base::pretty(ppmLimits, n = 4L)
    logTicks <- log10(ticks[ticks > 0])
    inside <- logTicks >= limits[1L] - 1e-12 & logTicks <= limits[2L] + 1e-12
    breaks <- if (sum(inside) >= 2L) pmin(limits[2L], pmax(limits[1L], logTicks[inside])) else limits
    ticks <- 10^breaks
  }
  scale <- if (y) jaspGraphs::scale_y_continuous else jaspGraphs::scale_x_continuous
  scale(limits = limits, breaks = breaks, labels = .bpcsFormatPpm(ticks),
        guide = ggplot2::guide_axis(check.overlap = TRUE), sec.axis = secAxis)
}

.bpcsPpmAtomCaption <- function(atoms) {
  if (!nrow(atoms)) return(NULL)
  floor <- atoms$x == log10(.bpcsPpmFloor)
  percent <- ifelse(atoms$mass < 0.0001, gettext("<0.01"), .bpcsFormatPpm(round(100 * atoms$mass, 2L)))
  paste(ifelse(floor,
    gettextf("%1$s: %2$s%% at or below %3$s PPM",
             atoms$source, percent, .bpcsFormatPpm(.bpcsPpmFloor)),
    gettextf("%1$s: %2$s%% at %3$s PPM",
             atoms$source, percent, .bpcsFormatPpm(10^atoms$x))), collapse = "\n")
}

.bpcsSplitDensityRegions <- function(data, cutoffs, regions) {
  ends <- c(min(data$x), cutoffs, max(data$x))
  densityAt <- stats::approxfun(data$x, data$density, ties = "ordered")
  pieces <- lapply(seq_along(regions), function(i) {
    lower <- max(min(data$x), ends[i])
    upper <- min(max(data$x), ends[i + 1L])
    if (upper <= lower) return(NULL)

    interior <- data$x > lower & data$x < upper
    atLower <- data$density[data$x == lower]
    atUpper <- data$density[data$x == upper]
    # At a step, keep the height from inside the region on each side.
    data.frame(
      x = c(lower, data$x[interior], upper),
      density = c(if (length(atLower)) tail(atLower, 1L) else densityAt(lower),
                  data$density[interior],
                  if (length(atUpper)) atUpper[1L] else densityAt(upper)),
      region = factor(regions[i], levels = regions)
    )
  })
  do.call(rbind, pieces)
}

.bpcsMakePpmDensityPlot <- function(metrics, priorMetrics = NULL, criteria = NULL, caption = NULL,
                                   pointEstimate = "none", ci = "none", ciMass = 0.95,
                                   ciLower = NULL, ciUpper = NULL, axesCustom = NULL,
                                   source = gettext("Posterior"), inference = FALSE) {
  result <- qc::extract_ppm_log_density(metrics, floor = .bpcsPpmFloor)
  data <- result$data
  data$source <- source
  atoms <- result$atoms
  atoms$source <- rep(source, nrow(atoms))
  primary <- data
  if (!is.null(priorMetrics)) {
    prior <- qc::extract_ppm_log_density(priorMetrics, floor = .bpcsPpmFloor)
    prior$data$source <- gettext("Prior")
    prior$atoms$source <- rep(gettext("Prior"), nrow(prior$atoms))
    data <- rbind(data, prior$data)
    atoms <- rbind(atoms, prior$atoms)
  }
  data$source <- factor(data$source, levels = unique(c(source, gettext("Prior"))))
  atoms$source <- factor(atoms$source, levels = levels(data$source))
  if (inference)
    data$metric <- "PPM"
  plot <- ggplot2::ggplot(data, ggplot2::aes(x = .data$x, y = .data$density, linetype = .data$source))
  gridLines <- numeric()
  if (!is.null(criteria)) {
    colors <- .bpcsOverviewRegionColors(criteria)
    gridLines <- .bpcsLogPpm(criteria$values)
    # Keep one visible boundary when several entered bounds lie below the display floor.
    uniqueCut <- !duplicated(gridLines, fromLast = TRUE)
    visibleColors <- colors[c(which(uniqueCut), length(colors))]
    gridLines <- gridLines[uniqueCut]
    regions <- .bpcsSplitDensityRegions(primary, gridLines, names(visibleColors))
    if (!inference)
      colors <- visibleColors
    plot <- plot +
      ggplot2::geom_area(data = regions, ggplot2::aes(x = .data$x, y = .data$density, fill = .data$region),
                         alpha = 0.55, stat = "identity", position = "identity", inherit.aes = FALSE) +
      ggplot2::geom_vline(xintercept = gridLines, linetype = "dotted", colour = "grey50") +
      ggplot2::scale_fill_manual(values = colors, breaks = names(colors),
        labels = stats::setNames(criteria$labels, criteria$keys), name = gettext("Region"))
  }

  densityLine <- if (inference)
    ggplot2::geom_line(colour = "grey50", linewidth = 1, show.legend = c(linetype = TRUE)) else
    ggplot2::geom_line()
  lineTypes <- stats::setNames(c("solid", "dashed")[seq_along(levels(data$source))], levels(data$source))
  plot <- plot + densityLine +
    ggplot2::geom_vline(data = atoms, ggplot2::aes(xintercept = .data$x, linetype = .data$source),
                        colour = if (inference) "grey50" else "grey30", show.legend = FALSE) +
    ggplot2::scale_linetype_manual(values = lineTypes, name = NULL,
      breaks = if (inference) gettext("Prior") else ggplot2::waiver(),
      guide = if (is.null(priorMetrics)) "none" else "legend")
  stats <- qc::extract_capability_statistics(metrics, "PPM", point_estimate = pointEstimate,
    ci = ci, ci_level = ciMass, ci_custom_left = ciLower, ci_custom_right = ciUpper)
  point <- stats$point
  interval <- c(stats$lower, stats$upper)
  annotations <- character()
  if (length(point) && is.finite(point)) {
    label <- switch(pointEstimate, mean = gettext("Mean"), median = gettext("Median"), mode = gettext("Mode"))
    annotations <- gettextf("%1$s = %2$s PPM", label, .bpcsFormatPpm(signif(point, 5L)))
    plot <- plot + ggplot2::annotate("point", x = .bpcsLogPpm(point), y = 0)
  }
  if (length(interval) && all(is.finite(interval))) {
    bounds <- .bpcsFormatPpm(signif(interval, 5L))
    label <- switch(ci,
      custom = gettextf("P(%1$s ≤ PPM ≤ %2$s) = %3$.1f%%", bounds[1L], bounds[2L],
        100 * stats$coverage),
      HPD = gettextf("%1$g%% HPD interval [%2$s, %3$s] PPM", 100 * ciMass, bounds[1L], bounds[2L]),
      gettextf("%1$g%% credible interval [%2$s, %3$s] PPM", 100 * ciMass, bounds[1L], bounds[2L]))
    annotations <- c(annotations, label)
    height <- 1.07 * max(data$density, 0)
    plot <- plot + ggplot2::annotate("segment", x = .bpcsLogPpm(interval[1L]), xend = .bpcsLogPpm(interval[2L]),
                                     y = height, yend = height, linewidth = 0.8)
  }
  limits <- if (!is.null(axesCustom)) .bpcsPpmLimits(axesCustom, c("xmin", "xmax"))
  captionAtoms <- if (inference) atoms[atoms$source == source, , drop = FALSE] else atoms
  plot <- plot + .bpcsPpmAxis(c(data$x, atoms$x, gridLines, .bpcsLogPpm(c(point, interval))), limits,
                            compact = inference && is.null(axesCustom)) +
    (if (!is.null(axesCustom)) jaspGraphs::scale_y_continuous(limits = c(axesCustom$ymin, axesCustom$ymax))) +
    ggplot2::labs(x = if (inference) gettext("Value") else "PPM",
                  y = gettext("Density per log10 unit"), subtitle = paste(annotations, collapse = "\n"),
                  caption = paste(c(caption, .bpcsPpmAtomCaption(captionAtoms)), collapse = "\n")) +
    jaspGraphs::geom_rangeframe() + jaspGraphs::themeJaspRaw(legend.position = "right") + .bpcsLegendOrder()
  if (inference)
    plot <- .bpcsCapabilityLegends(plot + ggplot2::facet_wrap(~ metric) +
                                   ggplot2::theme(plot.margin = ggplot2::margin(5.5, 14, 5.5, 5.5)), criteria,
                                   showPrior = !is.null(priorMetrics))
  plot
}

.bpcsPpmLimits <- function(axesCustom, bounds) {
  limits <- unlist(axesCustom[bounds], use.names = FALSE)
  if (any(!is.finite(limits) | limits <= 0) || diff(limits) <= 0)
    stop(gettext("The custom PPM axis requires positive and increasing limits."), call. = FALSE)
  log10(limits)
}
