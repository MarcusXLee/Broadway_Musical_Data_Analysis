![What makes a Broadway musical last?](assets/broadway-banner.png)

# 🎭 What Makes a Broadway Musical Last?

This project analyzes **229 Broadway musicals** that opened between 2000 and 2015 to understand how shows that run for at least a full year (52 weeks) differ from those that close earlier, and how accurately a musical's first **eight weeks** of box-office performance predict a one-year run.

For a video introduction of the project analysis results, please look at https://youtu.be/EqTXt8h6H-A?si=f-xjcm0xsIjb28Jp

---

## 🎯 Project overview

Two musicals—*Bonnie & Clyde* and *Beautiful: The Carole King Musical*—both filled **84.97%** of their seats in week 1. One closed after 9 weeks; the other ran for nearly 6 years. Rather than relying on whole-run averages (which only become visible in hindsight), this project asks:

1. **Box-office patterns:** How do theatre occupancy and inflation-adjusted ticket prices differ between musicals that reach week 52 and those that close earlier, both over the full run and across the first eight weeks?
2. **Early prediction:** Using only a show's first eight weeks of box-office data, how well can we predict whether it will last a full year, which early signals carry the most weight, and what do the models' mistakes reveal?

**Why 52 weeks and week 8?** Reaching 52 weeks tests sustained demand across every season of the Broadway calendar (holiday peak, winter lull, summer tourism) rather than opening-week buzz, and splits the cohort cleanly (`85/229`, or `37.1%`, reached a year). Week 8 is early enough to matter operationally while covering the preview period plus roughly three weeks of post-review sales (the median show officially opens in week 5).

---

## 🔍 Key findings

- **The occupancy gap widens rapidly in the first eight weeks.** Eventual long runs already lead in week 1 by **8.6 percentage points** in median seats filled (`93.6%` vs. `85.0%`, *p* < 0.001). By week 8, that gap more than doubles to **20.3 points** (`94.4%` vs. `74.2%`), as long runs hold their audience while shorter runs fade after opening night.
- **Eight weeks of box-office data predict one-year runs well.** On 67 held-out musicals that opened in 2011–2015, both a standardized logistic regression and a 400-tree base-R random forest correctly classified **55 of 67 shows (82.1%)**, substantially outperforming a majority-class baseline (`58.2%`) and a week-1-only model (`77.6%`).

| Model (evaluated on 67 openings, 2011–2015) | Test AUC | Accuracy | Long runs caught | Short runs caught |
|---|---|---|---|---|
| Baseline · always guess "closes early" | 0.500 | 58.2% (39/67) | 0/28 | 39/39 |
| Logistic · week-1 occupancy only | 0.811 | 77.6% (52/67) | 20/28 | 32/39 |
| Logistic · 8 weeks, without occupancy change | 0.890 | 82.1% (55/67) | 27/28 | 28/39 |
| **Logistic · 8 weeks, all five features** | **0.915** | **82.1% (55/67)** | **27/28** | **28/39** |
| Random forest · 8 weeks, without occupancy change | 0.903 | 71.6% (48/67) | 27/28 | 21/39 |
| **Random forest · 8 weeks, all five features** | **0.932** | **82.1% (55/67)** | **26/28** | **29/39** |

- **Average occupancy is the strongest signal.** Both models rank eight-week average occupancy first: a +1 SD increase is associated with **4.05×** the odds of reaching a year in logistic regression (*p* < 0.001) and causes the largest permutation AUC drop (`+0.164`) in the random forest. Rising occupancy (OR `1.82×`, *p* = 0.021) and rising ticket prices (OR `2.03×`, *p* = 0.006) add further signal once occupancy level is accounted for, while theatre size contributes little (*p* = 0.547).
- **Error analysis highlights calendar and business context.** Most misclassifications stem from treating weeks 1–8 identically across shows: *Beautiful* stayed in previews until week 8 (delaying its post-opening price rise and making it the logistic model's only missed long run), *Elf* was a planned 9-week holiday engagement whose weeks 5–8 hit peak Christmas pricing, *On the Twentieth Century* was a planned limited run, and *Evita* closed at week 46 when its three leads departed.

---

## 🧪 Methodology at a glance

- **Cohort construction (`229` runs → `201` eligible for modelling):** Playbill weekly grosses are matched to CORGIS musical labels (using weekly attendance-and-gross signatures first and normalized titles as fallback), split into separate productions via Alex Cookson's 90-day dark-gap rule, and inflation-adjusted to January 2020 US dollars using BLS CPI. The 201-run modelling cohort (`80` long, `121` shorter) excludes 21 shows that already closed by week 8 and 7 shows with missing/dark weeks in weeks 1–8.
- **Leakage-free temporal split:** Models train on **2000–2009** openings (`115` runs, excluding `5` earlier productions whose titles return in the test period), skip **2010** (`14` runs) as a one-year observation buffer so every training outcome is resolved before the test period starts, and evaluate on **2011–2015** openings (`67` runs: `28` long, `39` shorter).
- **Five week-8 features:** 8-week average occupancy, occupancy change (weeks 5–8 minus weeks 1–4), 8-week average real ticket price, ticket-price change (weeks 5–8 minus weeks 1–4), and theatre size (seats).

---

## ▶ Quick start

| I want to… | Do this |
|---|---|
| **Read the report** | Open `Report.html` in any web browser. It works offline, with all figures embedded. |
| **Reproduce everything** | Open `Report.Rmd` in RStudio and click **Knit**, or run `rmarkdown::render("Report.Rmd")` with the project folder as the working directory. |

Knitting reruns the whole pipeline from the raw files in `data/`: it rebuilds every table in `results/`, every figure in `figures/`, and `Report.html`. It takes about a minute.

**Requirements:** R (≥ 4.0), Pandoc (bundled with RStudio), and the R packages `rmarkdown`, `knitr`, and `ggplot2`. The random forest is written in base R, so no machine-learning packages are needed.

> **Note on reproducibility.** Runs are sorted alphabetically, and R's alphabetical order depends on the system language setting. The random forest's random draws depend on that order, so its numbers can differ slightly on a computer set to a non-English locale. Every number in the report text is filled in from the result tables, so the report always stays consistent with itself. The included results were produced with an English (`en_US`) locale.

---

## 📁 Repository structure

```
Broadway-Musical-Report/
├── Report.Rmd · Report.html · report.css · README.md
├── assets/    README banner illustration (broadway-banner.png)
├── data/      raw inputs (3 files)
├── scripts/   analysis pipeline (3 R scripts, run in order)
├── figures/   generated plots (5)
└── results/   generated tables (11)
```

### Root files

| File | What it is |
|---|---|
| `Report.Rmd` | R Markdown source of the report. Runs the three scripts and writes the report text around their results. |
| `Report.html` | The finished, self-contained report knitted from `Report.Rmd`. |
| `report.css` | Stylesheet used when knitting `Report.html`. |
| `README.md` | This guide. |

### `data/`: raw inputs

| File | What it is |
|---|---|
| `grosses.csv` | Playbill weekly Broadway box-office records via TidyTuesday: 47,524 show-weeks, June 1985 to March 2020 (seats sold, % of seats filled, average ticket price, theatre size, performances, previews). |
| `broadway_types.csv` | CORGIS Broadway dataset. Its show-type labels separate musicals from plays and specials; its weekly attendance and gross figures are used to match shows between the two sources. |
| `cpi.csv` | Monthly US consumer price index (Bureau of Labor Statistics), 1985–2020, used to express every ticket price in January 2020 dollars. |

### `scripts/`: the pipeline (in run order)

| Script | What it does | Writes |
|---|---|---|
| `cohort.R` | Matches Playbill weeks to CORGIS musical labels (weekly attendance-and-gross signature first, normalized title as fallback); splits productions with the 90-day gap rule; converts prices to January 2020 dollars; keeps 2000–2015 openings; builds the eight-week features. | `runs.csv`, `eligible.csv`, `weeks.csv` |
| `explore.R` | Wilcoxon rank-sum tests comparing long and short runs, group summaries, and Figures 1, 2, 3, and 5. | `eda_summary.csv`, `eda_tests.csv`, `early_trajectories.csv`, four figures |
| `predict.R` | Time-based split (train 2000–2009, 2010 buffer, test 2011–2015); standardized logistic regression; 400-tree random forest; test-set metrics; permutation importance (40 shuffles); Figure 4. | four `prediction_*.csv` tables, `logistic_coefs.csv`, one figure |

### `figures/`: generated plots

| File | Shows |
|---|---|
| `run-distributions.png` | **Fig. 1** · Whole-run average occupancy and real ticket price, long vs. shorter runs |
| `opening-weeks.png` | **Fig. 2** · Weeks 1–8: median occupancy and real ticket price with middle-50% bands |
| `opening-landscape.png` | **Fig. 3** · Eight-week average occupancy vs. ticket price for all 201 eligible openings |
| `model-signals.png` | **Fig. 4** · Logistic regression effects (95% CI) beside random-forest permutation importance |
| `paired-openings.png` | **Fig. 5** · First eight weeks of *Beautiful* vs. *Bonnie & Clyde* |

### `results/`: generated tables

| File | Contents |
|---|---|
| `runs.csv` | One row per matched musical run opening 2000–2015 (229 runs): dates, length, outcome, early features, whole-run averages |
| `eligible.csv` | The 201-run modelling cohort: still running in week 9, with complete data for weeks 1–8 |
| `weeks.csv` | Cleaned week-by-week panel for all 229 runs |
| `eda_summary.csv` | Group medians for runs that reached week 52 vs. shorter runs |
| `eda_tests.csv` | Wilcoxon test results for whole-run and early-week measures |
| `early_trajectories.csv` | Weekly medians and quartiles for weeks 1–8 (data behind Fig. 2) |
| `prediction_split.csv` | Show counts in training, excluded earlier productions, 2010 buffer, and test set |
| `prediction_metrics.csv` | Test AUC, accuracy, sensitivity, specificity, and confusion counts for all six models |
| `logistic_coefs.csv` | Standardized log-odds, standard errors, z, p-values, odds ratios, and 95% CIs (log-odds scale) |
| `prediction_importance.csv` | Random-forest permutation importance: mean drop in test AUC over 40 shuffles |
| `prediction_scores.csv` | Features and every model's predicted score for the 67 test productions |

---

## 📚 Data sources

- Playbill weekly grosses and CPI, compiled by Alex Cookson for [TidyTuesday (2020-04-28)](https://github.com/rfordatascience/tidytuesday/blob/main/data/2020/2020-04-28/readme.md); 90-day run rule from [Cookson's analysis](https://www.alexcookson.com/post/most-successful-broadway-show-of-all-time/)
- [CORGIS Broadway dataset](https://corgis-edu.github.io/corgis/csv/broadway/)
