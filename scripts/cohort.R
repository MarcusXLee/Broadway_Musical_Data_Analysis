# ==============================================================================
# cohort.R: Match datasets, define Broadway musical runs, and build early features
# ==============================================================================
# Reads three local files from data/:
#   1. grosses.csv        - Playbill weekly Broadway box-office records (1985-2020)
#   2. broadway_types.csv - CORGIS show-type labels used to identify musicals
#   3. cpi.csv            - Monthly US CPI series to adjust prices to Jan 2020 USD
# Outputs:
#   results/runs.csv      - All matched 2000-2015 musical runs
#   results/eligible.csv  - Runs with 8 complete opening weeks that continued past week 8
#   results/weeks.csv     - Weekly panel for all matched runs

dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

gross  <- read.csv("data/grosses.csv", stringsAsFactors = FALSE)
labels <- read.csv("data/broadway_types.csv", stringsAsFactors = FALSE)
cpi    <- read.csv("data/cpi.csv", stringsAsFactors = FALSE)

gross$week_ending  <- as.Date(gross$week_ending)
labels$week_ending <- as.Date(labels$Date.Full, "%m/%d/%Y")
gross <- gross[order(gross$show, gross$week_ending), ]

# ------------------------------------------------------------------------------
# 1. Link Playbill records to CORGIS musical labels (handling spelling aliases)
# ------------------------------------------------------------------------------
make_sig <- function(date, attendance, revenue) {
  paste(date, attendance, round(revenue), sep = "|")
}
is_unique <- function(x) !duplicated(x) & !duplicated(x, fromLast = TRUE)

label_sig <- make_sig(labels$week_ending, labels$Statistics.Attendance, labels$Statistics.Gross)
gross_sig <- make_sig(gross$week_ending, gross$seats_sold, gross$weekly_gross)

usable_label <- is_unique(label_sig) & labels$Statistics.Attendance > 0 & labels$Statistics.Gross > 0
usable_gross <- is_unique(gross_sig) & gross$seats_sold > 0 & gross$weekly_gross > 0

week_match <- match(gross_sig, label_sig[usable_label])
week_match[!usable_gross] <- NA_integer_
gross$type_week <- labels$Show.Type[usable_label][week_match]

# Fallback: normalized title matching when a title maps uniquely to one show type
title_key <- function(title) {
  gsub("[^a-z0-9]", "", tolower(iconv(title, to = "ASCII//TRANSLIT")))
}
name_types <- unique(data.frame(key = title_key(labels$Show.Name), type = labels$Show.Type))
name_types <- name_types[is_unique(name_types$key), ]
gross$type_name <- name_types$type[match(title_key(gross$show), name_types$key)]

# ------------------------------------------------------------------------------
# 2. Inflation adjustment (Jan 2020 USD) and weekly data quality flags
# ------------------------------------------------------------------------------
base_cpi <- cpi$cpi[cpi$year_month == "2020-01-01"]
month_idx <- match(format(gross$week_ending, "%Y-%m"), substr(cpi$year_month, 1, 7))
gross$cpi <- cpi$cpi[month_idx]
stopifnot(length(base_cpi) == 1, !anyNA(gross$cpi))

# A valid measurement week has positive performances/previews, sales, price, and capacity
gross$valid <- with(gross,
  performances + previews > 0 & seats_sold > 0 & avg_ticket_price > 0 &
    weekly_gross > 0 & seats_in_theatre > 0 & pct_capacity > 0
)
gross$occ   <- ifelse(gross$valid, 100 * gross$pct_capacity, NA_real_)
gross$price <- ifelse(gross$valid, gross$avg_ticket_price * base_cpi / gross$cpi, NA_real_)

# Any week with recorded performances or revenue counts toward establishing run length
gross$active_week <- with(gross, performances + previews > 0 | (seats_sold > 0 & weekly_gross > 0))

# ------------------------------------------------------------------------------
# 3. Separate runs (90-day gap rule) and keep 2000-2015 musicals
# ------------------------------------------------------------------------------
match_musical_run <- function(run) {
  start <- run$week_ending[1]
  # Keep 2000-2015 openings so every show has a full 52-week observation window
  if (start < as.Date("2000-01-01") || start >= as.Date("2016-01-01")) return(NULL)

  votes <- table(run$type_week)
  title_type <- run$type_name[1]
  is_musical <- FALSE

  if (length(votes) > 0 && max(votes) >= 2) {
    winner <- names(votes)[which.max(votes)]
    if (winner == "Musical" && max(votes) / sum(votes) >= 0.90) is_musical <- TRUE
  } else if (!is.na(title_type) && title_type == "Musical" &&
             (length(votes) == 0 || all(names(votes) == "Musical"))) {
    is_musical <- TRUE
  }

  if (!is_musical) return(NULL)
  stopifnot(!anyDuplicated(run$week_ending))

  run$week   <- as.integer(run$week_ending - start) %/% 7L + 1L
  run$run_id <- paste0(run$show[1], " | ", as.character(start))
  run
}

active <- gross[gross$active_week & !is.na(gross$show), ]
active <- active[order(active$show, active$week_ending), ]

# Start a new production whenever the show title changes or a gap exceeds 90 days
title_changed <- active$show[-1] != active$show[-nrow(active)]
gap_exceeded  <- as.integer(diff(active$week_ending)) > 90L
active$grp    <- cumsum(c(TRUE, title_changed | gap_exceeded))

segments <- Filter(Negate(is.null), lapply(split(active, active$grp), match_musical_run))

# ------------------------------------------------------------------------------
# 4. Build run-level summary and week-8 forecasting features
# ------------------------------------------------------------------------------
# Change is defined as mean(weeks 5-8) minus mean(weeks 1-4)
block_change <- function(v) mean(v[5:8]) - mean(v[1:4])

summarize_run <- function(run) {
  rows <- match(1:8, run$week)
  early <- run[rows, , drop = FALSE]
  last_week <- max(run$week)
  last_date <- tail(run$week_ending, 1)

  # Eligible for week-8 forecasting: complete valid data in weeks 1-8 AND still
  # running beyond week 8 (n_weeks >= 9), so the forecast is genuinely forward-looking.
  has_8_valid <- all(!is.na(rows)) && all(early$valid)
  eligible    <- has_8_valid && (last_week >= 9L)

  data.frame(
    run_id       = run$run_id[1],
    show         = run$show[1],
    start_date   = run$week_ending[1],
    start_year   = as.integer(format(run$week_ending[1], "%Y")),
    start_month  = as.integer(format(run$week_ending[1], "%m")),
    last_date    = last_date,
    n_weeks      = last_week,
    long_run     = as.integer(last_week >= 52L),
    has_8_valid  = has_8_valid,
    eligible     = eligible,
    opening_occ  = if (has_8_valid) early$occ[1] else NA_real_,
    mean_occ     = if (has_8_valid) mean(early$occ) else NA_real_,
    trend_occ    = if (has_8_valid) block_change(early$occ) else NA_real_,
    mean_price   = if (has_8_valid) mean(early$price) else NA_real_,
    trend_price  = if (has_8_valid) block_change(early$price) else NA_real_,
    theatre_size = if (has_8_valid) median(early$seats_in_theatre) else NA_real_,
    run_occ      = if (any(run$valid)) mean(run$occ, na.rm = TRUE) else NA_real_,
    run_price    = if (any(run$valid)) mean(run$price, na.rm = TRUE) else NA_real_,
    stringsAsFactors = FALSE
  )
}

runs     <- do.call(rbind, lapply(segments, summarize_run))
rownames(runs) <- NULL
eligible <- runs[runs$eligible, ]

weeks <- merge(
  do.call(rbind, segments),
  runs[c("run_id", "long_run", "eligible")],
  by = "run_id", sort = FALSE
)
keep_cols <- c("run_id", "show", "theatre", "week_ending", "week", "valid", "occ",
               "price", "seats_sold", "seats_in_theatre", "avg_ticket_price",
               "performances", "previews", "weekly_gross", "long_run", "eligible")
weeks <- weeks[order(weeks$run_id, weeks$week), keep_cols]

# Basic integrity checks
stopifnot(
  !anyDuplicated(runs$run_id),
  !anyDuplicated(weeks[c("run_id", "week")]),
  all(eligible$start_date + 357 <= max(gross$week_ending))
)

write.csv(runs, "results/runs.csv", row.names = FALSE)
write.csv(eligible, "results/eligible.csv", row.names = FALSE)
write.csv(weeks, "results/weeks.csv", row.names = FALSE)

cat(sprintf("Total 2000-2015 musical runs: %d (%d reached week 52)\n", nrow(runs), sum(runs$long_run)))
cat(sprintf("Eligible for week-8 forecast (n_weeks >= 9 & valid 1-8): %d (%d reached week 52)\n",
            nrow(eligible), sum(eligible$long_run)))
