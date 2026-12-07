# ==============================================================================
# explore.R: Exploratory visualizations, statistical tests, and case comparison
# ==============================================================================
# Produces:
#   figures/run-distributions.png - Full-run ticket price & occupancy by outcome
#   figures/opening-weeks.png     - First 8 weeks trajectory (medians + IQR)
#   figures/opening-landscape.png - 8-week occupancy vs real price scatter (labeled)
#   figures/paired-openings.png   - Beautiful vs Bonnie & Clyde opening 8 weeks
#   results/eda_summary.csv       - Group medians for full runs and opening weeks
#   results/eda_tests.csv         - Wilcoxon rank-sum tests comparing long vs short

local({
  library(ggplot2)

  r <- read.csv("results/runs.csv", stringsAsFactors = FALSE)
  w <- read.csv("results/weeks.csv", stringsAsFactors = FALSE)
  e <- read.csv("results/eligible.csv", stringsAsFactors = FALSE)

  make_group <- function(x) {
    factor(ifelse(x == 1, "Reached week 52", "Ended before week 52"),
           levels = c("Ended before week 52", "Reached week 52"))
  }
  r$outcome <- make_group(r$long_run)
  e$outcome <- make_group(e$long_run)

  cols <- c("Ended before week 52" = "#B45F32", "Reached week 52" = "#147D79")
  navy <- "#18394A"

  base_theme <- theme_minimal(base_size = 13) +
    theme(
      text = element_text(colour = navy),
      plot.background = element_rect(fill = "white", colour = NA),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      strip.text = element_text(face = "bold", colour = navy, size = 12),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.margin = margin(12, 16, 8, 8),
      legend.key.width = grid::unit(1.45, "lines")
    )

  to_long <- function(dat, fields) {
    do.call(rbind, lapply(names(fields), function(nm) {
      d <- dat
      d$measure <- unname(fields[nm])
      d$value   <- d[[nm]]
      d
    }))
  }

  # ----------------------------------------------------------------------------
  # Figure 1: Full-run distributions (228 of 229 runs with valid sales records)
  # ----------------------------------------------------------------------------
  a <- to_long(r, c(run_occ = "Seats filled (%)", run_price = "Average ticket (Jan 2020 US$)"))
  a <- a[is.finite(a$value), ]

  p1 <- ggplot(a, aes(outcome, value, colour = outcome)) +
    geom_point(position = position_jitter(width = 0.17, height = 0, seed = 719),
               alpha = 0.30, size = 1.65) +
    geom_boxplot(width = 0.32, fill = "white", alpha = 0.75, linewidth = 0.65, outlier.shape = NA) +
    facet_wrap(~measure, scales = "free_y") +
    scale_colour_manual(values = cols) +
    labs(x = NULL, y = NULL) +
    base_theme +
    theme(legend.position = "none", axis.text.x = element_text(size = 10.5))
  ggsave("figures/run-distributions.png", p1, width = 9.2, height = 4.2, dpi = 155, bg = "white")

  # Two-sample Wilcoxon rank-sum tests (robust to skewed box-office distributions)
  test_vars <- list(
    list(name = "Full-run mean occupancy (%)",  x = r$run_occ,    y = r$long_run),
    list(name = "Full-run real ticket ($)",     x = r$run_price,  y = r$long_run),
    list(name = "Week-1 occupancy (%)",         x = e$opening_occ, y = e$long_run),
    list(name = "8-week mean occupancy (%)",    x = e$mean_occ,   y = e$long_run),
    list(name = "8-week real ticket ($)",       x = e$mean_price, y = e$long_run),
    list(name = "8-week occupancy change (pp)", x = e$trend_occ,  y = e$long_run),
    list(name = "8-week ticket change ($)",     x = e$trend_price, y = e$long_run)
  )
  eda_tests <- do.call(rbind, lapply(test_vars, function(item) {
    ok <- is.finite(item$x)
    x0 <- item$x[ok & item$y == 0]
    x1 <- item$x[ok & item$y == 1]
    wt <- wilcox.test(x1, x0)
    data.frame(
      metric       = item$name,
      median_short = median(x0),
      median_long  = median(x1),
      diff_median  = median(x1) - median(x0),
      p_value      = wt$p.value,
      stringsAsFactors = FALSE
    )
  }))
  write.csv(eda_tests, "results/eda_tests.csv", row.names = FALSE)

  # ----------------------------------------------------------------------------
  # Figure 2: First 8 weeks trajectory (201 eligible runs)
  # ----------------------------------------------------------------------------
  b <- w[w$run_id %in% e$run_id & w$week <= 8 & w$valid, ]
  b$outcome <- make_group(b$long_run)
  b <- to_long(b, c(occ = "Seats filled (%)", price = "Average ticket (Jan 2020 US$)"))

  traj <- do.call(rbind, lapply(split(b, list(b$week, b$outcome, b$measure), drop = TRUE), function(z) {
    data.frame(
      week = z$week[1], outcome = z$outcome[1], measure = z$measure[1], n = nrow(z),
      median = median(z$value),
      lo = unname(quantile(z$value, 0.25)),
      hi = unname(quantile(z$value, 0.75)),
      stringsAsFactors = FALSE
    )
  }))
  write.csv(traj, "results/early_trajectories.csv", row.names = FALSE)

  p2 <- ggplot(traj, aes(week, median, colour = outcome, fill = outcome)) +
    geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.13, colour = NA) +
    geom_line(aes(linetype = outcome), linewidth = 1.05) +
    geom_point(aes(shape = outcome), size = 2.3) +
    facet_wrap(~measure, scales = "free_y") +
    scale_x_continuous(breaks = 1:8) +
    scale_colour_manual(values = cols) +
    scale_fill_manual(values = cols) +
    labs(x = "Week since first reported performances", y = NULL) +
    base_theme
  ggsave("figures/opening-weeks.png", p2, width = 9.2, height = 4.35, dpi = 155, bg = "white")

  # Summary table for inline text
  eda_summary <- do.call(rbind, lapply(split(r, r$outcome), function(z) {
    el <- z[z$eligible, ]
    data.frame(
      outcome         = as.character(z$outcome[1]),
      runs            = nrow(z),
      eligible        = nrow(el),
      occupancy       = median(z$run_occ, na.rm = TRUE),
      real_ticket     = median(z$run_price, na.rm = TRUE),
      first_occ       = median(el$opening_occ),
      early_avg_occ   = median(el$mean_occ),
      early_avg_price = median(el$mean_price),
      trend_pp        = median(el$trend_occ),
      stringsAsFactors = FALSE
    )
  }))
  write.csv(eda_summary, "results/eda_summary.csv", row.names = FALSE)

  # ----------------------------------------------------------------------------
  # Figure 3: Opening landscape (8-week mean occupancy vs mean real ticket price)
  # Replaces PCA/K-means with a direct, interpretable map of real metrics.
  # ----------------------------------------------------------------------------
  med_occ   <- median(e$mean_occ)
  med_price <- median(e$mean_price)

  # Select 6 iconic productions and key case examples with generous spacing
  spot_shows <- data.frame(
    show = c("Hamilton", "Evita", "The Book of Mormon",
             "Beautiful: The Carole King Musical",
             "On the Twentieth Century", "Bonnie & Clyde"),
    label = c("Hamilton", "Evita (46 wks)", "The Book of Mormon",
              "Beautiful", "On the Twentieth Century (23 wks)",
              "Bonnie & Clyde"),
    dx = c(-11, -15, -22, -20, -12, -14),
    dy = c( 11,  10,  11,  15, -42, -15),
    stringsAsFactors = FALSE
  )
  # Match the most recent run if a title had multiple revivals (e.g., Evita 2012)
  spot_idx <- vapply(spot_shows$show, function(nm) {
    hits <- which(e$show == nm)
    hits[which.max(e$start_year[hits])]
  }, integer(1))
  spots <- cbind(e[spot_idx, c("mean_occ", "mean_price", "outcome")], spot_shows[, c("label", "dx", "dy")])

  p3 <- ggplot(e, aes(mean_occ, mean_price, colour = outcome, shape = outcome)) +
    geom_vline(xintercept = med_occ, linetype = "dashed", colour = "#9AA8AC", linewidth = 0.45) +
    geom_hline(yintercept = med_price, linetype = "dashed", colour = "#9AA8AC", linewidth = 0.45) +
    geom_point(size = 2.6, alpha = 0.68) +
    geom_point(data = spots, size = 3.2, stroke = 1.0, show.legend = FALSE) +
    geom_segment(data = spots,
                 aes(x = mean_occ, y = mean_price, xend = mean_occ + dx * 0.78, yend = mean_price + dy * 0.78),
                 colour = "#6E7F84", linewidth = 0.35, inherit.aes = FALSE) +
    geom_text(data = spots, aes(x = mean_occ + dx, y = mean_price + dy, label = label),
              colour = navy, size = 3.25, fontface = "bold", inherit.aes = FALSE) +
    scale_colour_manual(values = cols) +
    scale_x_continuous(limits = c(22, 108), breaks = seq(30, 100, 10)) +
    scale_y_continuous(limits = c(32, 175), breaks = seq(40, 160, 20),
                       labels = function(x) paste0("$", x)) +
    labs(x = "Eight-week mean seats filled (%)",
         y = "Eight-week mean ticket price (Jan 2020 US$)") +
    base_theme +
    theme(panel.grid.major.x = element_line(colour = "#E6ECEA", linewidth = 0.35))
  ggsave("figures/opening-landscape.png", p3, width = 9.2, height = 5.0, dpi = 155, bg = "white")

  # ----------------------------------------------------------------------------
  # Figure 5: Paired case study (Beautiful vs Bonnie & Clyde)
  # ----------------------------------------------------------------------------
  pair_shows <- c("Beautiful: The Carole King Musical", "Bonnie & Clyde")
  pair <- w[w$show %in% pair_shows & w$week %in% 1:8, ]
  stopifnot(nrow(pair) == 16, all(pair$valid))
  pair$show <- factor(pair$show, levels = pair_shows)
  measures <- c(occ = "Seats filled (%)", price = "Average ticket (Jan 2020 US$)")
  pair <- to_long(pair, measures)
  pair$measure <- factor(pair$measure, levels = unname(measures))

  ann_occ <- subset(pair, week == 1 & measure == measures["occ"])[1, ]
  ann_occ$label <- sprintf("Both start at %.2f%%", ann_occ$value)

  ann_price <- subset(pair, show == pair_shows[1] & week == 8 & measure == measures["price"])[1, ]
  ann_price$label <- "Opening-night week\n(Jan 12, $89)"

  p5 <- ggplot(pair, aes(week, value, colour = show, linetype = show, shape = show)) +
    geom_line(linewidth = 0.95) +
    geom_point(size = 2.8, stroke = 1.15) +
    geom_text(data = ann_occ, aes(x = week, y = value, label = label),
              inherit.aes = FALSE, hjust = 0, nudge_y = 13, size = 3.5, colour = navy) +
    geom_text(data = ann_price, aes(x = week, y = value, label = label),
              inherit.aes = FALSE, hjust = 1, nudge_x = -0.70, nudge_y = 4,
              size = 3.3, colour = "#147D79", lineheight = 0.95) +
    facet_wrap(~measure, scales = "free_y") +
    scale_x_continuous(breaks = 1:8) +
    scale_colour_manual(values = c("#147D79", "#B45F32")) +
    scale_linetype_manual(values = c("solid", "longdash")) +
    scale_shape_manual(values = c(1, 4)) +
    labs(x = "Week since first reported performances", y = NULL) +
    base_theme
  ggsave("figures/paired-openings.png", p5, width = 9.2, height = 4.2, dpi = 155, bg = "white")
})
