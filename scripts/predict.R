# ==============================================================================
# predict.R: Temporal train/test modeling, logistic inference, and random forest
# ==============================================================================
# Uses eligible runs (n_weeks >= 9 and valid weeks 1-8):
#   - Training: 2000-2009 openings (excluding titles that also appear in test)
#   - Buffer:   2010 openings (ensures all training 52-week outcomes are observed)
#   - Test:     2011-2015 openings
# Outputs:
#   results/prediction_split.csv      - Train/buffer/test counts
#   results/prediction_metrics.csv    - Held-out AUC, accuracy, sensitivity, specificity
#   results/prediction_scores.csv     - Show-level test predictions
#   results/logistic_coefs.csv        - Standardized logistic regression coefficients & p-values
#   results/prediction_importance.csv - Random forest permutation importance (AUC drop)
#   figures/model-signals.png         - Side-by-side logistic effects & RF importance

local({
  library(ggplot2)

  d     <- read.csv("results/eligible.csv", stringsAsFactors = FALSE)
  test  <- d[d$start_year >= 2011, ]
  older <- d[d$start_year <= 2009, ]
  train <- older[!older$show %in% test$show, ]

  stopifnot(
    max(as.Date(train$start_date) + 357) < min(as.Date(test$start_date)),
    !any(train$show %in% test$show)
  )

  # Clean, non-redundant week-8 feature sets (opening_occ is used only for the week-1 baseline)
  basic <- c("mean_occ", "mean_price", "trend_price", "theatre_size")
  full  <- c(basic, "trend_occ")

  split_counts <- data.frame(
    part = c("Training (2000-2009)", "Excluded earlier revivals of test titles",
             "2010 observation buffer", "Held-out test (2011-2015)"),
    n    = c(nrow(train), nrow(older) - nrow(train), sum(d$start_year == 2010), nrow(test)),
    long = c(sum(train$long_run), sum(older$long_run) - sum(train$long_run),
             sum(d$long_run[d$start_year == 2010]), sum(test$long_run)),
    stringsAsFactors = FALSE
  )
  write.csv(split_counts, "results/prediction_split.csv", row.names = FALSE)

  # ----------------------------------------------------------------------------
  # 1. Logistic Regression (interpretable primary model)
  # ----------------------------------------------------------------------------
  fit_logistic <- function(vars) {
    fit <- glm(reformulate(vars, "long_run"), data = train, family = binomial())
    as.numeric(predict(fit, newdata = test, type = "response"))
  }

  # Standardized logistic regression on the 5 week-8 features for interpretable
  # effect sizes (change in log-odds / odds ratio per 1 SD increase) and p-values.
  train_z <- train
  train_z[full] <- scale(train[full])
  glm_std <- glm(reformulate(full, "long_run"), data = train_z, family = binomial())
  coef_mat <- summary(glm_std)$coefficients
  coef_df <- data.frame(
    feature    = rownames(coef_mat)[-1],
    estimate   = coef_mat[-1, "Estimate"],
    std_error  = coef_mat[-1, "Std. Error"],
    z_value    = coef_mat[-1, "z value"],
    p_value    = coef_mat[-1, "Pr(>|z|)"],
    odds_ratio = exp(coef_mat[-1, "Estimate"]),
    ci_low     = coef_mat[-1, "Estimate"] - 1.96 * coef_mat[-1, "Std. Error"],
    ci_high    = coef_mat[-1, "Estimate"] + 1.96 * coef_mat[-1, "Std. Error"],
    stringsAsFactors = FALSE
  )
  write.csv(coef_df, "results/logistic_coefs.csv", row.names = FALSE)

  # ----------------------------------------------------------------------------
  # 2. Probability Random Forest (self-contained base-R implementation)
  # ----------------------------------------------------------------------------
  grow_tree <- function(x, y, rows, depth = 0L) {
    n <- length(rows)
    positives <- sum(y[rows])
    leaf <- positives / n
    if (depth >= 9L || n < 10L || positives == 0L || positives == n) return(leaf)
    best_gain <- 1e-10
    best_col  <- NA_integer_
    for (j in sample.int(ncol(x), 2L)) {
      ordered <- rows[order(x[rows, j])]
      values  <- x[ordered, j]
      cut <- 5L:(n - 5L)
      cut <- cut[values[cut] < values[cut + 1L]]
      if (!length(cut)) next
      left_pos <- cumsum(y[ordered])[cut]
      gain <- left_pos^2 / cut + (positives - left_pos)^2 / (n - cut) - positives^2 / n
      best <- which.max(gain)
      if (gain[best] > best_gain) {
        best_gain <- gain[best]
        best_col  <- j
        at        <- cut[best]
        threshold <- (values[at] + values[at + 1L]) / 2
      }
    }
    if (is.na(best_col)) return(leaf)
    left <- x[rows, best_col] <= threshold
    list(j = best_col, threshold = threshold,
         left  = grow_tree(x, y, rows[left], depth + 1L),
         right = grow_tree(x, y, rows[!left], depth + 1L))
  }

  fit_forest <- function(vars) {
    x <- as.matrix(train[vars])
    set.seed(2501)
    draws <- replicate(400L, sample.int(nrow(x), replace = TRUE), simplify = FALSE)
    lapply(draws, function(rows) grow_tree(x, train$long_run, rows))
  }

  score_tree <- function(node, x, rows) {
    if (is.numeric(node)) return(rep(node, length(rows)))
    left <- x[rows, node$j] <= node$threshold
    scores <- numeric(length(rows))
    if (any(left))  scores[left]  <- score_tree(node$left, x, rows[left])
    if (any(!left)) scores[!left] <- score_tree(node$right, x, rows[!left])
    scores
  }

  score_forest <- function(forest, newdata) {
    x <- as.matrix(newdata)
    rows <- seq_len(nrow(x))
    rowMeans(vapply(forest, score_tree, numeric(nrow(x)), x = x, rows = rows))
  }

  rf_basic_fit <- fit_forest(basic)
  rf_full_fit  <- fit_forest(full)

  # ----------------------------------------------------------------------------
  # 3. Held-out evaluation (AUC, Accuracy, Sensitivity, Specificity at 0.50)
  # ----------------------------------------------------------------------------
  scores <- data.frame(
    prior     = rep(mean(train$long_run), nrow(test)),
    opening   = fit_logistic("opening_occ"),
    log_basic = fit_logistic(basic),
    log_full  = fit_logistic(full),
    rf_basic  = score_forest(rf_basic_fit, test[basic]),
    rf_full   = score_forest(rf_full_fit, test[full])
  )

  cases <- cbind(
    test[c("run_id", "show", "start_date", "start_month", "n_weeks", "long_run", "opening_occ", full)],
    scores
  )
  write.csv(cases, "results/prediction_scores.csv", row.names = FALSE)

  calc_auc <- function(y, p) {
    n1 <- sum(y == 1); n0 <- sum(y == 0)
    (sum(rank(p)[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  }

  eval_model <- function(y, p) {
    pred <- p >= 0.5
    tp <- sum(pred & y == 1); tn <- sum(!pred & y == 0)
    fp <- sum(pred & y == 0); fn <- sum(!pred & y == 1)
    c(auc = calc_auc(y, p), accuracy = (tp + tn) / length(y),
      sensitivity = tp / (tp + fn), specificity = tn / (tn + fp),
      tp = tp, tn = tn, fp = fp, fn = fn)
  }

  y <- test$long_run
  m <- t(vapply(scores, function(p) eval_model(y, p), numeric(8)))
  metrics_df <- data.frame(model = rownames(m), m, row.names = NULL)
  write.csv(metrics_df, "results/prediction_metrics.csv", row.names = FALSE)

  # ----------------------------------------------------------------------------
  # 4. Random Forest Permutation Importance (40 test-set shuffles per feature)
  # ----------------------------------------------------------------------------
  set.seed(2520)
  orders <- replicate(40L, sample.int(nrow(test)), simplify = FALSE)
  perm_imp <- do.call(rbind, lapply(full, function(feat) {
    shuffled <- do.call(rbind, lapply(orders, function(o) {
      x <- test[full]; x[[feat]] <- x[[feat]][o]; x
    }))
    p <- matrix(score_forest(rf_full_fit, shuffled), nrow = nrow(test))
    loss <- calc_auc(y, scores$rf_full) - apply(p, 2, function(s) calc_auc(y, s))
    data.frame(feature = feat, auc_loss = mean(loss), stringsAsFactors = FALSE)
  }))
  write.csv(perm_imp, "results/prediction_importance.csv", row.names = FALSE)

  # ----------------------------------------------------------------------------
  # Figure 4: Side-by-side Logistic Regression Effects & RF Permutation Importance
  # ----------------------------------------------------------------------------
  labels <- c(
    mean_occ     = "8-week mean occupancy",
    trend_occ    = "Occupancy change (wk 5-8 vs 1-4)",
    mean_price   = "8-week mean ticket price",
    trend_price  = "Ticket price change (wk 5-8 vs 1-4)",
    theatre_size = "Theatre size (seats)"
  )
  # Order both panels identically by RF importance so they align horizontally
  feat_order <- perm_imp$feature[order(perm_imp$auc_loss)]
  label_order <- unname(labels[feat_order])

  coef_df$signal <- factor(unname(labels[coef_df$feature]), levels = label_order)
  coef_df$sig    <- ifelse(coef_df$p_value < 0.05, "p < 0.05", "p >= 0.05")
  perm_imp$signal <- factor(unname(labels[perm_imp$feature]), levels = label_order)

  navy <- "#18394A"
  panel_theme <- theme_minimal(base_size = 12) +
    theme(
      text = element_text(colour = navy),
      plot.background = element_rect(fill = "white", colour = NA),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", size = 12.5, colour = navy),
      axis.title.x = element_text(size = 10.5),
      plot.margin = margin(10, 14, 10, 8)
    )

  p_log <- ggplot(coef_df, aes(estimate, signal, colour = sig)) +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "#89989C", linewidth = 0.5) +
    geom_errorbar(aes(xmin = ci_low, xmax = ci_high), width = 0.18, linewidth = 0.85, orientation = "y") +
    geom_point(size = 3.2) +
    scale_colour_manual(values = c("p < 0.05" = "#147D79", "p >= 0.05" = "#8C9DA1")) +
    labs(title = "Logistic regression (log-odds)",
         x = "Effect per +1 SD (95% CI)", y = NULL, colour = NULL) +
    panel_theme +
    theme(legend.position = "bottom", legend.margin = margin(t = -4))

  p_rf <- ggplot(perm_imp, aes(auc_loss, signal)) +
    geom_vline(xintercept = 0, colour = "#89989C", linewidth = 0.45) +
    geom_segment(aes(x = 0, xend = auc_loss, yend = signal), linewidth = 1.25, colour = "#97BCB8") +
    geom_point(colour = "#147D79", size = 3.3) +
    labs(title = "Random forest (AUC drop)",
         x = "Mean drop in held-out AUC when shuffled", y = NULL) +
    panel_theme +
    theme(axis.text.y = element_blank(), plot.margin = margin(10, 14, 34, 6))

  png("figures/model-signals.png", width = 1600, height = 650, res = 155, type = "cairo")
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(1, 2, widths = grid::unit(c(0.58, 0.42), "null"))))
  print(p_log, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(p_rf,  vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 2))
  grDevices::dev.off()

  print(split_counts)
  print(metrics_df)
  print(coef_df[, c("feature", "estimate", "odds_ratio", "p_value")])
  print(perm_imp)
})
