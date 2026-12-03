# Charts ------------------------------------------------------------------

.col_dec <- c(Retain = "#0aac23", Revise = "#f2a600", Eliminate = "#dc3c3d")
.col_r4 <- c("#d2550f", "#f6b18c", "#84b9f3", "#1b64be")
.col_r3 <- c("#d2550f", "#c3c8cf", "#1b64be")
.accent <- "#1b64be"

.theme <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   plot.subtitle = ggplot2::element_text(colour = "grey35"),
                   panel.grid.minor = ggplot2::element_blank(),
                   legend.position = "top", legend.justification = "left",
                   plot.title.position = "plot")
}

#' Charts for CVI, FVI and CVR results
#'
#' @param x A result from [cvi()], [fvi()] or [cvr()].
#' @param type Which chart:
#'   * `"items"` (default) - each item's index with the cut-off line;
#'   * `"donut"` - circle chart of items retained / to revise / to eliminate;
#'   * `"raters"` - share of items each rater rated positively;
#'   * `"distribution"` - how many raters chose each scale point per item;
#'   * `"all"` - draw all four, one after another.
#' @param ... Not used.
#' @return A ggplot object (a list of them for `"all"`). You can save one with
#'   `ggplot2::ggsave()`, or save all four at once with [save_plots()].
#' @examples
#' res <- cvi(cvi_example)
#' plot(res)
#' plot(res, "donut")
#' @export
plot.validity_index <- function(x, type = c("items", "donut", "raters", "distribution", "all"), ...) {
  type <- match.arg(type)
  if (type == "all") {
    out <- lapply(c("items", "donut", "raters", "distribution"), function(t) plot.validity_index(x, t))
    names(out) <- c("items", "donut", "raters", "distribution")
    for (g in out) print(g)
    return(invisible(out))
  }
  switch(type, items = .plot_items(x), donut = .plot_donut(x),
         raters = .plot_raters(x), distribution = .plot_dist(x))
}

.plot_items <- function(x) {
  L <- .labels(x$type); it <- x$items
  val <- if (x$type == "cvr") it$CVR else it[[4]]
  hasci <- !is.null(it$Lower)
  d <- data.frame(item = factor(it$Item, levels = rev(unique(it$Item))), value = val,
                  decision = factor(it$Decision, levels = names(.col_dec)),
                  lab = .f2(val), hj = ifelse(val < 0, 1.2, -0.2))
  # value labels sit just beyond the bar, or beyond the CI whisker when intervals are shown
  d$labx <- val
  if (hasci) { d$lo <- it$Lower; d$hi <- it$Upper; d$labx <- ifelse(val < 0, d$lo, d$hi) }
  cut <- if (x$type == "cvr") x$critical$cvr_critical else x$cutoff
  lims <- if (x$type == "cvr") c(-1.2, 1.2) else c(0, if (hasci) 1.18 else 1.12)
  g <- ggplot2::ggplot(d, ggplot2::aes(x = value, y = item, fill = decision)) +
    ggplot2::geom_col(width = 0.62)
  if (hasci) g <- g + ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = 0.3,
                                             colour = "grey25", orientation = "y")
  g <- g +
    ggplot2::geom_text(ggplot2::aes(x = labx, label = lab, hjust = hj), size = 3.4, fontface = "bold") +
    ggplot2::scale_fill_manual(values = .col_dec, drop = FALSE, name = NULL) +
    ggplot2::scale_x_continuous(limits = lims, breaks = if (x$type == "cvr") seq(-1, 1, .5) else seq(0, 1, .2)) +
    ggplot2::labs(title = paste0(L$I, " by item"), x = L$I, y = NULL,
                  subtitle = paste0("N = ", x$N, " ", L$raters,
                                    if (!is.na(cut)) paste0("; dashed line = ",
                                      if (x$type == "cvr") "critical CVR " else "cut-off ",
                                      if (x$type == "cvr") .f3(cut) else .f2(cut)) else "",
                                    if (hasci) "; whiskers = confidence interval" else "")) +
    .theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
  if (x$type == "cvr") g <- g + ggplot2::geom_vline(xintercept = 0, colour = "grey55")
  if (!is.na(cut)) g <- g + ggplot2::geom_vline(xintercept = cut, linetype = "dashed", linewidth = 0.7)
  g
}

.plot_donut <- function(x) {
  L <- .labels(x$type)
  n <- table(factor(x$items$Decision, levels = names(.col_dec)))
  d <- data.frame(decision = factor(names(n), levels = names(.col_dec)), n = as.numeric(n))
  d <- d[d$n > 0, ]
  d$pct <- d$n / sum(d$n)
  d$lab <- paste0(d$n, " (", formatC(100 * d$pct, format = "f", digits = 2), "%)")
  # angle of each slice's middle: stacking starts with the last level at 12 o'clock and runs anticlockwise
  ord <- rev(seq_len(nrow(d)))
  mid <- numeric(nrow(d)); acc <- 0
  for (k in ord) { mid[k] <- acc + d$pct[k] / 2; acc <- acc + d$pct[k] }
  side <- sin(2 * pi * mid)            # > 0: left half of the circle
  d$hj <- ifelse(side > 0.2, 1, ifelse(side < -0.2, 0, 0.5))
  key <- if (x$type == "cvr") c(Retain = "Retain (significant CVR)", Revise = "Revise (0 < CVR < critical)",
                                Eliminate = "Eliminate (CVR \u2264 0)") else
    c(Retain = paste0("Retain (\u2265 ", .f2(x$cutoff), ")"), Revise = "Revise (0.70 to cut-off)",
      Eliminate = "Eliminate (< 0.70)")
  ggplot2::ggplot(d, ggplot2::aes(x = 2, y = n, fill = decision)) +
    ggplot2::geom_col(width = 1, colour = "white", linewidth = 1.2) +
    ggplot2::geom_text(ggplot2::aes(x = 2.75, label = lab, hjust = hj), position = ggplot2::position_stack(vjust = 0.5),
                       size = 3.8, fontface = "bold") +
    ggplot2::annotate("text", x = 0.5, y = 0, label = paste0(x$K, "\nitems"), size = 5, fontface = "bold",
                      lineheight = 0.9) +
    ggplot2::coord_polar(theta = "y", direction = -1, clip = "off") +
    ggplot2::scale_x_continuous(limits = c(0.5, 2.9)) +
    ggplot2::scale_fill_manual(values = .col_dec, labels = key, drop = FALSE, name = NULL) +
    ggplot2::labs(title = "Items by decision", subtitle = paste0(L$I, ", N = ", x$N, " ", L$raters)) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   plot.subtitle = ggplot2::element_text(colour = "grey35"),
                   legend.position = "left", legend.box.spacing = ggplot2::unit(70, "pt"),
                   plot.margin = ggplot2::margin(10, 80, 10, 10))
}

.plot_raters <- function(x) {
  L <- .labels(x$type)
  d <- data.frame(rater = factor(names(x$rater_prop), levels = names(x$rater_prop)), p = x$rater_prop)
  mn <- mean(d$p)
  g <- ggplot2::ggplot(d, ggplot2::aes(x = rater, y = p)) +
    ggplot2::geom_col(fill = .accent, width = 0.62) +
    ggplot2::geom_hline(yintercept = mn, linetype = "dashed", linewidth = 0.7) +
    ggplot2::scale_y_continuous(limits = c(0, 1.08), breaks = seq(0, 1, .25)) +
    ggplot2::labs(title = paste0("Rater profile"), x = NULL,
                  y = if (x$type == "cvr") "Proportion rated essential" else "Proportion rated 3 or 4",
                  subtitle = paste0("Share of the ", x$K, " items each ", L$rater, " rated positively; dashed line = mean ", .f2(mn))) +
    .theme() + ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
  if (x$N <= 25) g <- g + ggplot2::geom_text(ggplot2::aes(label = .f2(p)), vjust = -0.4, size = 3)
  if (x$N > 6) g <- g + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = if (x$N > 20) 90 else 45,
                                                                              hjust = 1, vjust = if (x$N > 20) 0.5 else 1))
  g
}

.plot_dist <- function(x) {
  m <- x$ratings
  sc <- if (x$type == "cvr") c("1 = Not necessary", "2 = Useful, not essential", "3 = Essential") else
    if (x$type == "cvi") c("1 = Not relevant", "2 = Somewhat relevant", "3 = Quite relevant", "4 = Highly relevant") else
      c("1 = Not clear", "2 = Somewhat clear", "3 = Quite clear", "4 = Highly clear")
  cols <- if (x$type == "cvr") .col_r3 else .col_r4
  names(cols) <- sc
  d <- do.call(rbind, lapply(seq_len(nrow(m)), function(i) {
    data.frame(item = rownames(m)[i], rating = factor(sc[seq_along(sc)], levels = sc),
               n = vapply(seq_along(sc), function(k) sum(m[i, ] == k), numeric(1)))
  }))
  d$item <- factor(d$item, levels = rev(unique(rownames(m))))
  d <- d[d$n > 0, ]
  dark <- sc[c(1, length(sc))]
  d$ink <- d$rating %in% dark
  ggplot2::ggplot(d, ggplot2::aes(x = n, y = item, fill = rating, group = rating)) +
    ggplot2::geom_col(position = ggplot2::position_stack(reverse = TRUE), width = 0.65, colour = "white", linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = n, colour = ink),
                       position = ggplot2::position_stack(vjust = 0.5, reverse = TRUE), size = 3.2, fontface = "bold",
                       show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey10"), guide = "none") +
    ggplot2::scale_fill_manual(values = cols, drop = FALSE, name = NULL) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.03)),
                                breaks = function(l) unique(round(pretty(l)))) +
    ggplot2::labs(title = "Rating distribution", subtitle = paste0("Number of ", .labels(x$type)$raters,
                                                                  " choosing each scale point"),
                  x = paste0("Number of ", .labels(x$type)$raters), y = NULL) +
    .theme() + ggplot2::theme(panel.grid.major.y = ggplot2::element_blank()) +
    ggplot2::guides(fill = ggplot2::guide_legend(nrow = if (length(sc) == 4) 2 else 1))
}

utils::globalVariables(c("value", "item", "decision", "lab", "hj", "n", "rater", "p", "rating", "ink", "lo", "hi", "labx"))
