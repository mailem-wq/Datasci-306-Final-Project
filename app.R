# ==============================================================================
# FINAL PROJECT STARTER SHINY APP (3-TAB TEMPLATE - app.R)
# ==============================================================================
# How to run this app:
#   0. Prerequisites: Make sure R (>= 4.1.0, recommended 4.4.x or 4.5.x) and
#      RStudio Desktop are installed on your computer first, along with the
#      required packages (run once inside the R Console):
#        install.packages(c("shiny", "shinydashboard", "tidyverse", "scales", "broom"))
#   1. Download the BLS CSVs into `data/` (run once in Terminal):
#        Rscript fetch_bls_data.R
#   2. Do NOT rename this file - leave it named `app.R` right next to the `data/`
#      folder so RStudio's green "Run App" button and `shiny::runApp()` find it.
#   3. Launch the app using either method:
#      (a) RStudio (easiest): Open `app.R` and click the green "Run App" button
#          at the top-right of the script editor.
#      (b) R Console (the `>` prompt - NOT bash/Terminal!):
#          - In RStudio: click the "Console" tab (bottom-left pane with the `>`
#            prompt), set your working directory (Session -> Set Working
#            Directory -> To Source File Location), then type:
#              shiny::runApp()
#          - From a system Terminal (macOS / Linux / Windows): first `cd` into
#            your project folder, type `R` and press Enter to open the
#            interactive R Console (`>`), then type:
#              shiny::runApp()
#            (Type `q()` to exit the R Console when finished. Do NOT type
#            `shiny::runApp()` directly into bash/Terminal.)
#      To stop the app, click the red Stop icon in RStudio (or press Ctrl+C).
#   4. Fill in your R code at each clearly marked `# TODO (STEP 1..7)` section.
#
# All responsive CSS (side-by-side KPI cards, smooth right-pane scrolling,
# mobile/narrow sidebar overlay, and auto-resizing plots) is ALREADY built in -
# you do NOT need to write any CSS! (You are welcome to customize the styling
# or design a different dashboard layout if you like, but it is not required.)
# ==============================================================================

library(shiny)
library(shinydashboard)
library(tidyverse)
library(lubridate)
library(scales)
library(broom)

# Shared colorblind-safe ggplot2 theme (feel free to customize)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title       = element_text(face = "bold", size = base_size + 1.5, margin = margin(b = 4)),
      plot.subtitle    = element_text(color = "#4a5568", size = base_size - 0.8, margin = margin(b = 8)),
      plot.caption     = element_text(color = "#718096", size = base_size - 2.5, hjust = 0, margin = margin(t = 8)),
      panel.grid.minor = element_blank(),
      strip.text       = element_text(face = "bold", size = base_size - 0.8),
      legend.position  = "top",
      plot.margin      = margin(10, 18, 10, 10)
    )
}

# Helper placeholder plot so the starter app runs cleanly before you add charts
placeholder_plot <- function(msg) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = msg, size = 4.5, color = "#718096", fontface = "italic") +
    theme_void()
}

# Ready-to-use lookup table: 2-digit State FIPS -> postal abbreviation & U.S. Census Region
# Use with QCEW via: mutate(state_fips = str_sub(area_fips, 1, 2)) |> left_join(state_lookup, by = "state_fips")
state_lookup <- tibble(
  state_fips = c(
    "01","02","04","05","06","08","09","10","11","12","13","15","16","17","18",
    "19","20","21","22","23","24","25","26","27","28","29","30","31","32","33",
    "34","35","36","37","38","39","40","41","42","44","45","46","47","48","49",
    "50","51","53","54","55","56"
  ),
  state_abbr = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","DC","FL","GA","HI","ID","IL","IN",
    "IA","KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH",
    "NJ","NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT",
    "VT","VA","WA","WV","WI","WY"
  ),
  region = c(
    "South","West","West","South","West","West","Northeast","South","South","South","South","West","West","Midwest","Midwest",
    "Midwest","Midwest","South","South","Northeast","South","Northeast","Midwest","Midwest","South","Midwest","West","Midwest","West","Northeast",
    "Northeast","West","Northeast","South","Midwest","Midwest","South","West","Northeast","Northeast","South","Midwest","South","South","West",
    "Northeast","South","West","South","Midwest","West"
  )
)

# ==============================================================================
# TODO (STEP 1): LOAD & CLEAN YOUR BLS DATASETS (AT THE TOP OF app.R)
# ==============================================================================
# Put your data-loading, auditing, cleaning, and feature-engineering R code
# right here in the TOP section of app.R (above `ui <-` and `server <-`).
# No separate .Rmd or extra script is needed! Code up here runs ONCE when the
# app starts, and every object you create is automatically available inside
# `server()` below.
#
# Choose at least 2 BLS datasets from `data/` that match your Task 1 lens.
# IMPORTANT: Never call install.packages() or live BLS APIs inside app.R!
#
# 1a. Uncomment and load the CSVs you plan to use from `data/`:

# --- YOUR CODE HERE (STEP 1a: Load CSVs from data/) --------------------------
qcew_raw <- read_csv(
   "data/bls_qcew_county.csv",
   col_types = cols(area_fips = col_character(), industry_code = col_character(), .default = col_guess()),
   show_col_types = FALSE
 )
# ts_raw   <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)
# oews_nat <- read_csv(
#   "data/bls_oews_national.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
# oews_msa <- read_csv(
#   "data/bls_oews_msa.csv",
#   col_types = cols(area = col_character(), occ_code = col_character(), .default = col_guess()),
#   show_col_types = FALSE
# )
ts_raw <- read_csv("data/bls_timeseries.csv", show_col_types = FALSE)

# --- END STEP 1a -------------------------------------------------------------

# 1b. TODO (Task 2): Write your data audit, cleaning, and feature-engineering code here!
#   - Audit missing values (e.g., 2025-10-01 time-series gaps, OEWS hourly/top-coded NAs)
#   - Filter non-county rows ending in 000/999 and territories (> "56") in QCEW
#   - Filter to ONE o_group level in OEWS (e.g., "detailed" or "major") because OEWS
#     stacks nested summary levels (total/major/minor/broad/detailed) in one table,
#     so summing without filtering o_group double-counts the same workers up to 5x!
#   - Guard against zero/non-positive values and apply employment floors where needed
#   - Engineer derived features for your chosen focus area (e.g., Real_Wage,
#     quits_to_layoffs, workers_per_estab, spread_ratio, pay_skew, Metro Pay Premium)
# --- YOUR CODE HERE (STEP 1b: Clean, Audit & Engineer Features) --------------

fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)

# ---- A. TIME SERIES (bls_timeseries.csv) ------------------------------------
# Complete metric x month grid so the missing 2025-10 month stays as an NA row;
# every month then sits exactly 12 rows apart and lag(x, 12) is a true YoY.
ts_grid <- ts_raw |>
  mutate(date = as.Date(date)) |>
  select(metric, date, value, footnotes) |>
  complete(metric, date = seq(min(date), max(date), by = "month")) |>
  arrange(metric, date)

ts_gaps <- ts_grid |>
  filter(is.na(value)) |>
  group_by(date) |>
  summarise(n_metrics = n(), metrics = paste(metric, collapse = ", "), .groups = "drop")

ts_wide <- ts_grid |>
  select(-footnotes) |>
  pivot_wider(names_from = metric, values_from = value) |>
  arrange(date)

# Real-dollar base = latest month that has a CPI value
cpi_base_date <- ts_wide |> filter(!is.na(CPI_All_Items)) |> slice_max(date, n = 1) |> pull(date)
cpi_base      <- ts_wide$CPI_All_Items[ts_wide$date == cpi_base_date]
yoy <- function(x) 100 * (x / lag(x, 12) - 1)

ts_wide <- ts_wide |>
  mutate(
    year      = year(date),
    month_lbl = month(date, label = TRUE, abbr = TRUE),             # ordered Jan < ... < Dec
    era = case_when(
      year <= 2019 ~ "2015-2019",
      year == 2020 ~ "2020",
      year <= 2023 ~ "2021-2023",
      TRUE         ~ "2024-2025"
    ),
    era         = factor(era, levels = c("2015-2019", "2020", "2021-2023", "2024-2025")),
    post_covid  = if_else(date >= as.Date("2020-03-01"), 1L, 0L),   # COVID flag for Q4.1 / models
    covid_label = factor(post_covid, levels = c(0, 1), labels = c("Before Mar 2020", "Mar 2020 onward")),
    
    # wages
    Real_Wage         = Avg_Hourly_Earnings_Private * (cpi_base / CPI_All_Items),
    wage_yoy_pct      = yoy(Avg_Hourly_Earnings_Private),
    real_wage_yoy_pct = yoy(Real_Wage),
    
    # inflation (YoY %)
    cpi_yoy_pct     = yoy(CPI_All_Items),
    core_yoy_pct    = yoy(CPI_Core_Ex_Food_Energy),
    shelter_yoy_pct = yoy(CPI_Shelter),
    food_yoy_pct    = yoy(CPI_Food),
    energy_yoy_pct  = yoy(CPI_Energy),
    
    # did wages keep pace? (positive = wages grew faster than that price category)
    wage_minus_shelter = wage_yoy_pct - shelter_yoy_pct,
    wage_minus_food    = wage_yoy_pct - food_yoy_pct,
    wage_minus_energy  = wage_yoy_pct - energy_yoy_pct,
    
    # turnover
    quits_to_layoffs = if_else(JOLTS_Layoffs_Discharges_k > 0,
                               JOLTS_Quits_k / JOLTS_Layoffs_Discharges_k, NA_real_),
    hires_rate   = 100 * JOLTS_Hires_k / Total_Nonfarm_Payrolls_k,              # per 100 jobs
    quits_rate   = 100 * JOLTS_Quits_k / Total_Nonfarm_Payrolls_k,
    layoffs_rate = 100 * JOLTS_Layoffs_Discharges_k / Total_Nonfarm_Payrolls_k,
    layoffs_yoy_pct = yoy(JOLTS_Layoffs_Discharges_k)
  )

# ---- B. QCEW COUNTY WAGES (bls_qcew_county.csv) -----------------------------
qcew_step0 <- qcew_raw |>
  mutate(area_fips = str_pad(as.character(area_fips), 5, pad = "0"),
         qtr       = as.character(qtr))                                 # qtr = "A" (annual): keep as text
qcew_step1 <- qcew_step0 |> filter(!str_detect(area_fips, "(000|999)$"))  # statewide / unknown-county rows
qcew_step2 <- qcew_step1 |> filter(str_sub(area_fips, 1, 2) >= "01", str_sub(area_fips, 1, 2) <= "56")  # 50 states + DC
qcew_step3 <- qcew_step2 |>
  filter(!is.na(annual_avg_emplvl), !is.na(annual_avg_estabs), !is.na(annual_avg_wkly_wage),
         annual_avg_emplvl > 0, annual_avg_estabs > 0, annual_avg_wkly_wage > 0)   # guard ratios & logs

qcew_all <- qcew_step3 |>
  mutate(state_fips = str_sub(area_fips, 1, 2)) |>
  left_join(state_lookup, by = "state_fips") |>
  mutate(
    industry_clean    = str_squish(str_replace_all(industry_label, "_", " ")),
    workers_per_estab = annual_avg_emplvl / annual_avg_estabs,
    log_wkly_wage     = log(annual_avg_wkly_wage),
    region            = factor(region, levels = c("Northeast", "Midwest", "South", "West"))
  )

qcew_total <- qcew_all |> filter(industry_label == "Total_All_Industries")   # all-ownership slice, kept separate
qcew_clean <- qcew_all |>
  filter(industry_label != "Total_All_Industries") |>
  group_by(industry_clean) |>
  mutate(high_wage = if_else(annual_avg_wkly_wage > median(annual_avg_wkly_wage), "Above industry median", "At/below industry median")) |>
  ungroup()

counties_by_industry <- qcew_all |> count(industry_clean, name = "Counties") |> arrange(desc(Counties))

# Check the identity behind the weighted average: total wages ~ 52 x jobs x weekly wage
payroll_identity_share <- mean(
  abs(qcew_clean$total_annual_wages / (52 * qcew_clean$annual_avg_emplvl * qcew_clean$annual_avg_wkly_wage) - 1) < 0.02,
  na.rm = TRUE
)

# ---- C. TASK 3: typical county (unweighted) vs. typical worker (weighted) ----
task3_tbl <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(
    counties          = n(),
    unweighted_median = median(annual_avg_wkly_wage),
    weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
    gap_pct           = 100 * (weighted_avg / unweighted_median - 1),
    .groups = "drop"
  ) |>
  arrange(desc(gap_pct))
head(task3_tbl, 10)
tail(task3_tbl, 5)


# Weighted vs. unweighted wages by state

task3_tbl2 <- qcew_clean |>
  group_by(state_abbr) |>
  summarise(
    counties          = n(),
    unweighted_median = median(annual_avg_wkly_wage),
    weighted_avg      = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)),
    gap_pct           = 100 * (weighted_avg / unweighted_median - 1),
    .groups = "drop"
  ) |>
  arrange(desc(gap_pct))

head(task3_tbl, 10)
tail(task3_tbl, 5)

# Match industry names with industry codes
industry_lookup <- qcew_clean |>
  distinct(industry_code, industry_clean)

# Task 3, Part 2: Compare calculated weighted wages against official BLS wages
task3_verification <- task3_tbl |>
  left_join(industry_lookup, by = "industry_clean") |>
  left_join(bls_national, by = "industry_code") |>
  mutate(
    difference_dollars = weighted_avg - official_wage,
    difference_pct = 100 *
      (weighted_avg - official_wage) / official_wage
  ) |>
  select(
    industry_clean,
    weighted_avg,
    official_wage,
    difference_dollars,
    difference_pct
  )

# ---- D. AUDIT & FEATURE TABLES (shown on Tab 1) ------------------------------
audit_tbl <- tribble(
  ~Dataset, ~`Audit Check`, ~Result,
  "Time series", "Raw long rows -> metric x month grid rows",
  paste0(fmt_n(nrow(ts_raw)), " -> ", fmt_n(nrow(ts_grid))),
  "Time series", "Months with NA values (2025 appropriations lapse)",
  if (nrow(ts_gaps) == 0) "none" else paste0(format(ts_gaps$date[1], "%Y-%m"), ": ", ts_gaps$n_metrics[1], " of ", n_distinct(ts_grid$metric), " metrics NA"),
  "Time series", "Handling of the NA month",
  "Kept as an NA row (not imputed or dropped) so lag(x, 12) stays aligned; annotated on charts",
  "Time series", "NA values in wage_yoy_pct / cpi_yoy_pct",
  paste0(sum(is.na(ts_wide$wage_yoy_pct)), " / ", sum(is.na(ts_wide$cpi_yoy_pct)), " (first 12 months + the gap month)"),
  "Time series", "Real-dollar base month (CPI_base)", format(cpi_base_date, "%b %Y"),
  "Time series", "Mixed units in `value` (dollars, %, thousands, index)",
  "Never plotted raw: index = 100, YoY %, rates, or free-scale facets",
  "QCEW", "Raw rows -> drop statewide / unknown-county (000|999)",
  paste0(fmt_n(nrow(qcew_step0)), " -> ", fmt_n(nrow(qcew_step1)), " (", fmt_n(nrow(qcew_step0) - nrow(qcew_step1)), " dropped)"),
  "QCEW", "Drop territories (FIPS > 56: PR, VI)",
  paste0(fmt_n(nrow(qcew_step1)), " -> ", fmt_n(nrow(qcew_step2))),
  "QCEW", "Drop NA / non-positive employment, establishments, wage",
  paste0(fmt_n(nrow(qcew_step2)), " -> ", fmt_n(nrow(qcew_step3))),
  "QCEW", "Final sector rows (Total All Industries held separately)", fmt_n(nrow(qcew_clean)),
  "QCEW", "Counties reported per industry (disclosure suppression)",
  paste(paste0(counties_by_industry$industry_clean, ": ", fmt_n(counties_by_industry$Counties)), collapse = "; "),
  "QCEW", "Rows where total wages = 52 x jobs x weekly wage (within 2%)",
  paste0(round(100 * payroll_identity_share, 1), "%"),
  "QCEW", "Year / qtr columns", "2024 / \"A\" only: no time trend, qtr kept as text"
)

features_tbl <- tribble(
  ~Feature, ~Dataset, ~Meaning,
  "Real_Wage", "Time series", paste0("Hourly pay in constant ", format(cpi_base_date, "%b %Y"), " dollars: earnings x (CPI_base / CPI_All_Items)"),
  "wage_yoy_pct, real_wage_yoy_pct", "Time series", "100 x (x / lag(x, 12) - 1): growth vs. same month last year",
  "cpi / core / shelter / food / energy _yoy_pct", "Time series", "YoY inflation by CPI category",
  "wage_minus_shelter / food / energy", "Time series", "Wage YoY minus category YoY (> 0 = pay outpaced that price)",
  "quits_to_layoffs", "Time series", "JOLTS quits / layoffs: worker bargaining power (> 1 = quitting outpaces layoffs)",
  "hires_rate, quits_rate, layoffs_rate", "Time series", "JOLTS counts per 100 nonfarm jobs (comparable over time)",
  "era, post_covid, covid_label", "Time series", "Eras (2015-19 / 2020 / 2021-23 / 2024-25) and a Mar-2020 COVID flag",
  "month_lbl", "Time series", "Ordered month label (Jan-Dec) for the calendar heatmap",
  "workers_per_estab", "QCEW", "annual_avg_emplvl / annual_avg_estabs: average workplace size",
  "log_wkly_wage", "QCEW", "log of weekly wage (positives only) for skewed tests / models",
  "high_wage", "QCEW", "County wage above its industry's median (for the chi-squared test)",
  "state_abbr, region", "QCEW", "Joined from state_lookup via 2-digit state FIPS",
  "weighted_avg, gap_pct", "QCEW", "Employment-weighted wage and 100 x (weighted / median - 1) per industry"
)

kpi_counties <- n_distinct(qcew_clean$area_fips)
kpi_months   <- sum(!is.na(ts_wide$Avg_Hourly_Earnings_Private))



# --- END STEP 1b -------------------------------------------------------------

# TODO: Replace with real dropdown choices from your cleaned dataset (e.g., sort(unique(qcew_clean$industry_clean)))
filter_choices <- sort(unique(qcew_clean$industry_clean))

# ==============================================================================
# TODO (STEP 2): RUN YOUR STATISTICAL HYPOTHESIS TEST (Task 5A)
# ==============================================================================
# Run your Module 18 statistical hypothesis test here (t.test, aov, chisq.test,
# or cor.test). Note: Linear regression model building (lm()) goes LAST in
# STEP 7 at the bottom of server(), after your EDA charts!
#
# Pattern:
#   my_test <- aov(your_outcome ~ your_group, data = your_clean_df)  # or t.test / chisq.test / cor.test
#   my_test_summary <- broom::tidy(my_test)
# --- YOUR CODE HERE (STEP 2: Statistical Hypothesis Test) --------------------

fmt_p <- function(p) if (is.na(p)) "p = NA" else if (p < 0.001) "p < 0.001" else paste0("p = ", formatC(p, digits = 3, format = "f"))
decide <- function(p, alpha = 0.05) if (!is.na(p) && p < alpha) "Reject H0" else "Fail to reject H0"

# ---- Test 1 (Q4.1: was COVID a turning point?) Welch two-sample t-test --------
# Compares mean Real_Wage (constant dollars of the CPI base month) in 2015-2019 vs. 2021-2025.
# 2020 is left out of both groups because it is the shock itself.
rw_df <- ts_wide |>
  filter(!is.na(Real_Wage), era != "2020") |>
  mutate(period = if_else(era == "2015-2019", "2015-2019", "2021-2025"))
rw_pre  <- rw_df$Real_Wage[rw_df$period == "2015-2019"]
rw_post <- rw_df$Real_Wage[rw_df$period == "2021-2025"]

wage_ttest  <- t.test(rw_post, rw_pre)                         # Welch (unequal variances) by default
wage_wilcox <- wilcox.test(rw_post, rw_pre, exact = FALSE)     # non-parametric robustness check
rw_diff     <- unname(wage_ttest$estimate[1] - wage_ttest$estimate[2])

# ---- Test 2 (Q3: do county wages differ by industry?) One-way ANOVA -----------
# log(weekly wage) because county wages are right-skewed. One row per county-industry.
wage_aov      <- aov(log_wkly_wage ~ industry_clean, data = qcew_clean)
wage_aov_tidy <- broom::tidy(wage_aov)
wage_tukey    <- TukeyHSD(wage_aov)                            # which pairs differ
aov_F  <- wage_aov_tidy$statistic[1]
aov_p  <- wage_aov_tidy$p.value[1]
aov_df <- wage_aov_tidy$df
industry_medians <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(median_wage = median(annual_avg_wkly_wage), .groups = "drop") |>
  arrange(desc(median_wage))

# ---- Results table shown on Tab 3 -------------------------------------------
hyp_tbl <- tibble(
  Test = c(
    "Welch two-sample t-test: Real_Wage, 2015-2019 vs. 2021-2025",
    "One-way ANOVA: log(weekly wage) across industries"
  ),
  `H0 vs. H1` = c(
    "H0: average real hourly pay is the same in 2015-2019 and 2021-2025. H1: the averages differ.",
    paste0("H0: counties pay the same average weekly wage in every industry (", paste(industry_medians$industry_clean, collapse = ", "),
           "). H1: at least one industry's average differs.")
  ),
  `Statistic & p-value` = c(
    sprintf("t = %.2f, df = %.0f, %s | n = %d vs. %d months | Wilcoxon check: %s | %s",
            wage_ttest$statistic, wage_ttest$parameter, fmt_p(wage_ttest$p.value),
            length(rw_post), length(rw_pre), fmt_p(wage_wilcox$p.value), decide(wage_ttest$p.value)),
    sprintf("F(%d, %d) = %.1f, %s | n = %s county-industry rows | %s",
            aov_df[1], aov_df[2], aov_F, fmt_p(aov_p), format(nrow(qcew_clean), big.mark = ","), decide(aov_p))
  ),
  `Plain-English Conclusion` = c(
    sprintf("After adjusting for inflation into %s dollars, average hourly pay was $%.2f/hr %s in 2021-2025 than in 2015-2019 (%s, %s). Caveat: monthly values are autocorrelated, so the p-value is optimistic; the size of the gap matters more than the p-value.",
            format(cpi_base_date, "%b %Y"), abs(rw_diff), if (rw_diff >= 0) "higher" else "lower",
            fmt_p(wage_ttest$p.value), tolower(decide(wage_ttest$p.value))),
    sprintf("%s. The highest-paying industry by median county wage is %s ($%s/wk) and the lowest is %s ($%s/wk). Counties are not fully independent (neighbors share labor markets), so treat the p-value as a guide; Tukey pairwise comparisons show which industries differ.",
            if (aov_p < 0.05) "Industry matters: average county wages are not the same across industries" else "No significant wage difference across industries was found",
            industry_medians$industry_clean[1], format(round(industry_medians$median_wage[1]), big.mark = ","),
            industry_medians$industry_clean[nrow(industry_medians)], format(round(industry_medians$median_wage[nrow(industry_medians)]), big.mark = ","))
  )
)

lm_df <- qcew_clean |>
  mutate(log_estabs = log(annual_avg_estabs),
         log_wpe    = log(workers_per_estab))

wage_lm      <- lm(log_wkly_wage ~ industry_clean + log_estabs + log_wpe, data = lm_df)
wage_glance  <- broom::glance(wage_lm)
wage_tidy    <- broom::tidy(wage_lm)
wage_aug     <- broom::augment(wage_lm, data = lm_df)

# Slider ranges taken from the data (1st-99th percentile) so users can't extrapolate wildly
estab_rng <- quantile(lm_df$annual_avg_estabs, c(.01, .99)) |> round()
wpe_rng   <- quantile(lm_df$workers_per_estab, c(.01, .99)) |> round(1)
#lm code


# --- END STEP 2 --------------------------------------------------------------


# ==============================================================================
# 3. USER INTERFACE (UI) - 3-TAB LAYOUT WITH ALL CSS PRE-BUILT
# ==============================================================================
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(title = "BLS Final Project", titleWidth = 260),

  dashboardSidebar(
    width = 260,
    div(class = "sidebar-section-label", "Navigation"),
    sidebarMenu(
      id = "tabs",
      menuItem("Overview & Data Audit",  tabName = "overview", icon = icon("info-circle")),
      menuItem("Data Story & Charts",    tabName = "charts",   icon = icon("chart-bar")),
      menuItem("Test, lm() & Predictor", tabName = "model",    icon = icon("calculator"))
    ),

    # --- Sidebar Filters for Tab 2 (Charts) ---
    # TODO (STEP 4A): Customize these inputs to match your chosen focus area & charts
    conditionalPanel(
      condition = "input.tabs == 'charts'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("sliders-h"), " Chart Filters"),
        selectInput("selected_industry", "Category / Sector Filter", choices = filter_choices),
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50)
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), " Task 5 Model Summary"),
        p("After exploring the EDA charts, inspect your hypothesis test, fit lm() in STEP 7, review diagnostics, and test live predictions on this tab.",
          style = "font-size: 12px; color: #475569; margin-bottom: 0;")
      )
    ),

    div(
      class = "sidebar-footer-note",
      "Source: U.S. Bureau of Labor Statistics (BLS)."
    )
  ),

  dashboardBody(
    # --------------------------------------------------------------------------
    # PRE-BUILT RESPONSIVE CSS & JS (OPTIONAL TO EDIT)
    # You are welcome to customize or build a different dashboard layout,
    # but it is not required. Fixes: (1) Side-by-side equal-height KPI cards,
    # (2) Smooth scrolling when sidebar opens, (3) Overlay sidebar on narrow
    # screens so plots never clip, and (4) Auto-resize plots on sidebar toggle.
    # --------------------------------------------------------------------------
    tags$head(
      tags$style(HTML("
        /* Modern clean header & light pill-based sidebar navigation */
        .skin-blue .main-header .logo {
          background-color: #1e3a5f;
          font-weight: 700;
          letter-spacing: -0.01em;
          border-right: 1px solid rgba(255, 255, 255, 0.08);
        }
        .skin-blue .main-header .logo:hover { background-color: #172e4d; }
        .skin-blue .main-header .navbar {
          background-color: #1e3a5f;
          box-shadow: 0 1px 4px rgba(15, 23, 42, 0.12);
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: #172e4d; }

        .skin-blue .main-sidebar,
        .skin-blue .left-side {
          background-color: #ffffff !important;
          border-right: 1px solid #e2e8f0;
          color: #334155;
        }
        .sidebar-section-label {
          padding: 16px 18px 6px 18px;
          font-size: 11px;
          font-weight: 700;
          letter-spacing: 0.08em;
          text-transform: uppercase;
          color: #94a3b8;
        }
        .skin-blue .sidebar-menu { padding: 0 10px; }
        .skin-blue .sidebar-menu > li { margin-bottom: 4px; }
        .skin-blue .sidebar-menu > li > a {
          color: #334155;
          font-size: 13.5px;
          font-weight: 500;
          border-left: none !important;
          border-radius: 8px;
          padding: 10px 12px;
          transition: background-color 0.15s ease, color 0.15s ease;
        }
        .skin-blue .sidebar-menu > li > a .fa,
        .skin-blue .sidebar-menu > li > a .fas,
        .skin-blue .sidebar-menu > li > a .far {
          width: 20px;
          color: #64748b;
          margin-right: 6px;
        }
        .skin-blue .sidebar-menu > li:hover > a {
          background-color: #f1f5f9 !important;
          color: #0f172a !important;
        }
        .skin-blue .sidebar-menu > li.active > a {
          background-color: #eff6ff !important;
          color: #1d4ed8 !important;
          font-weight: 600;
          box-shadow: inset 3px 0 0 #2563eb;
        }
        .skin-blue .sidebar-menu > li.active > a .fa,
        .skin-blue .sidebar-menu > li.active > a .fas,
        .skin-blue .sidebar-menu > li.active > a .far {
          color: #2563eb;
        }
        .sidebar-filter-card {
          background-color: #f8fafc;
          border: 1px solid #e2e8f0;
          border-radius: 10px;
          margin: 14px 12px 10px 12px;
          padding: 12px 12px 6px 12px;
          color: #1e293b;
        }
        .sidebar-card-title {
          font-size: 11.5px;
          font-weight: 700;
          text-transform: uppercase;
          letter-spacing: 0.06em;
          color: #475569;
          margin-bottom: 10px;
          padding-bottom: 6px;
          border-bottom: 1px solid #e2e8f0;
        }
        .sidebar-filter-card .shiny-input-container {
          padding: 0 !important;
          margin-bottom: 12px !important;
          width: 100% !important;
        }
        .sidebar-filter-card label,
        .sidebar-filter-card .control-label {
          color: #334155 !important;
          font-size: 12.5px;
          font-weight: 600;
        }
        .sidebar-filter-card .radio label,
        .sidebar-filter-card .checkbox label {
          font-weight: 400;
          color: #334155 !important;
        }
        .sidebar-footer-note {
          margin: 14px 14px 20px 14px;
          padding-top: 12px;
          border-top: 1px solid #e2e8f0;
          font-size: 11.5px;
          line-height: 1.45;
          color: #64748b;
        }

        .kpi-row {
          display: flex;
          flex-wrap: nowrap;
          gap: 14px;
          margin: 0 0 18px 0;
          align-items: stretch;
        }
        .kpi-row > div {
          flex: 1 1 0;
          min-width: 0;
          width: auto !important;
          float: none !important;
          padding: 0 !important;
          display: flex;
        }
        .kpi-row .shiny-html-output > div {
          width: 100% !important;
          float: none !important;
          padding: 0 !important;
        }
        .kpi-row .small-box {
          width: 100%;
          margin-bottom: 0 !important;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .kpi-row .small-box .inner { padding: 12px 14px; }
        .kpi-row .small-box h3 {
          font-size: clamp(18px, 2vw, 28px);
          margin: 0 0 6px 0;
          white-space: nowrap;
          overflow: hidden;
          text-overflow: ellipsis;
        }
        .kpi-row .small-box p { font-size: 13px; margin: 0; line-height: 1.3; }
        @media (max-width: 680px) {
          .kpi-row { flex-wrap: wrap; }
          .kpi-row > div { flex: 1 1 46%; }
        }

        html, body {
          height: auto !important;
          min-height: 100%;
          overflow-y: auto !important;
          overflow-x: hidden;
        }
        .wrapper {
          height: auto !important;
          min-height: 100vh;
          overflow: visible !important;
        }
        .main-header { position: fixed; top: 0; left: 0; right: 0; z-index: 1050; }
        .main-sidebar {
          position: fixed !important;
          top: 0; bottom: 0;
          overflow-y: auto !important;
          z-index: 1040;
        }
        .content-wrapper, .right-side {
          padding-top: 50px;
          min-height: 100vh !important;
          height: auto !important;
          overflow-x: auto !important;
          overflow-y: visible !important;
          box-sizing: border-box;
        }
        @media (min-width: 768px) {
          .content-wrapper, .right-side { margin-left: 260px; }
          .sidebar-collapse .content-wrapper,
          .sidebar-collapse .right-side { margin-left: 0 !important; }
        }
        @media (max-width: 767px) {
          body.sidebar-open { overflow-y: auto !important; }
          .sidebar-open .content-wrapper,
          .sidebar-open .right-side {
            -webkit-transform: none !important;
            transform: none !important;
            margin-left: 0 !important;
          }
          .sidebar-open .main-sidebar { box-shadow: 4px 0 18px rgba(0, 0, 0, 0.35); }
          .content-wrapper, .right-side { padding-top: 100px; }
        }

        .box-body {
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output {
          width: 100% !important;
          max-width: 100% !important;
          overflow-x: auto !important;
          -webkit-overflow-scrolling: touch;
        }
        .shiny-plot-output img {
          min-width: 480px;
          width: 100%;
          height: auto !important;
          display: block;
        }
      ")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      "))
    ),

    tabItems(
      # =======================================================================
      # TAB 1: OVERVIEW & DATA AUDIT (Task 1 & Task 2)
      # TODO (STEP 3): Replace the title, lens, and research questions below
      # =======================================================================
      tabItem(
        tabName = "overview",
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("TODO: Your Project Title Here (BLS Labor Market Data Story)", style = "margin-top: 0; font-weight: 600;"),
            p("TODO: Briefly state your Task 1 Focus Area (e.g., Wages/Inflation/Turnover, Industry Spotlight, Geographic Divide, or Career Earnings) and which 2+ BLS datasets you are analyzing.",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("TODO: Research Question 1..."),
              tags$li("TODO: Research Question 2..."),
              tags$li("TODO: Research Question 3...")
            )
          )
        ),

        # Side-by-side KPI cards (always use width = NULL inside .kpi-row)
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_overview_1", width = NULL),
          valueBoxOutput("kpi_overview_2", width = NULL),
          valueBoxOutput("kpi_overview_3", width = NULL)
        ),

        fluidRow(
          box(
            title = "Data Cleaning & Audit Summary (Task 2)",
            status = "warning", solidHeader = TRUE, width = 6,
            p("TODO: Summarize how you handled missing values (e.g., 2025-10-01 NAs or OEWS suppression), non-county 000/999 rows, territories, and o_group filtering."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary (Task 2)",
            status = "success", solidHeader = TRUE, width = 6,
            p("TODO: List the derived features you created (e.g., Real_Wage, workers_per_estab, spread_ratio, Metro Pay Premium)."),
            tableOutput("features_table")
          )
        )
      ),

      # =======================================================================
      # TAB 2: INTERACTIVE DATA STORY & CHARTS (Task 3 + Task 4: 6+ Chart Types)
      # TODO (STEP 4B): Wire your 6+ distinct ggplot2 charts & written insights
      # =======================================================================
      tabItem(
        tabName = "charts",
        # Task 3 Weighted vs. Unweighted KPIs
        div(
          class = "kpi-row",
          valueBoxOutput("kpi_total_emp", width = NULL),
          valueBoxOutput("kpi_weighted_avg", width = NULL),
          valueBoxOutput("kpi_unweighted_med", width = NULL)
        ),

        # Chart 1 + Task 3 Summary Table
        fluidRow(
          box(
            title = "Chart 1 (Task 3 - Weighted vs. Unweighted): e.g., Violin + Boxplot + Weighted Mean",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 340),
            p(tags$b("Insight: "), "TODO: Explain what Chart 1 reveals and note your BLS US000 verification check.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Task 3 Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(
            title = "Chart 2: TODO (e.g., Indexed Line or Histogram + Density)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_2", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 2.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 3: TODO (e.g., Calendar Heatmap or Faceted Small Multiples)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_3", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 3.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Charts 4 & 5
        fluidRow(
          box(
            title = "Chart 4: TODO (e.g., Dumbbell Range Plot or Horizontal Bar Chart)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_4", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 4.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Chart 5: TODO (e.g., Scatter / Bubble Plot or State Density)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("chart_5", height = 330),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 5.", style = "margin-top: 8px; color: #4a5568;")
          )
        ),

        # Chart 6
        fluidRow(
          box(
            title = "Chart 6: TODO (e.g., Choropleth Map, Treemap, or Beeswarm Plot)",
            status = "primary", solidHeader = TRUE, width = 12,
            plotOutput("chart_6", height = 340),
            p(tags$b("Insight: "), "TODO: Write your plain-English insight for Chart 6.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      ),

      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Task 5A: Statistical Hypothesis Test (t.test, aov, chisq.test, or cor.test)",
            status = "warning", solidHeader = TRUE, width = 12,
            p("TODO: State your H0 and H1 in plain English, show your test result, and explain what it means in everyday terms."),
            tableOutput("hypothesis_test_table")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Task 5B: Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            p("Model: log(weekly wage) ~ industry + log(establishments) + log(workers per establishment). ",
              "Wages are right-skewed, so the log scale makes the linear fit more appropriate, and a coefficient ",
              "on a logged predictor reads as a percent change.", style = "color: #4a5568;"),
            uiOutput("lm_equation")
          )
        ),

        div(
          class = "kpi-row",
          valueBoxOutput("kpi_r2", width = NULL),
          valueBoxOutput("kpi_n", width = NULL),
          valueBoxOutput("kpi_fstat", width = NULL)
        ),

        # Live Prediction Inputs + Benchmark Plot
        fluidRow(
          box(
            title = "Enter Values for Live Prediction (predict())",
            status = "primary", solidHeader = TRUE, width = 4,
            selectInput("pred_industry", "Industry", choices = filter_choices),
            numericInput("pred_estabs", "Number of Establishments in the County",
                         value = round(median(lm_df$annual_avg_estabs)),
                         min = estab_rng[[1]], max = estab_rng[[2]]),
            sliderInput("pred_wpe", "Workers per Establishment",
                        min = wpe_rng[[1]], max = wpe_rng[[2]],
                        value = round(median(lm_df$workers_per_estab), 1), step = 0.5)
          ),
          box(
            title = "Live Prediction & Benchmark Comparison",
            status = "primary", solidHeader = TRUE, width = 8,
            plotOutput("pred_plot", height = 290),
            tableOutput("pred_table")
          )
        ),

        # Coefficient Table + Trend & Residual Diagnostics
        fluidRow(
          box(
            title = "OLS Coefficient Table (broom::tidy)",
            status = "info", solidHeader = TRUE, width = 12,
            tableOutput("lm_coef_table")
          )
        ),

        fluidRow(
          box(
            title = "Linear Trend Plot (geom_smooth(method = 'lm'))",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_trend_plot", height = 330),
            p(tags$b("Insight: "), "TODO: Interpret the direction and strength of your linear relationship.", style = "margin-top: 8px; color: #4a5568;")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            p(tags$b("Diagnostics & Limitations: "), "TODO: Comment on linearity, spread, outliers, and omitted variables.", style = "margin-top: 8px; color: #4a5568;")
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT) - (This section is pretty much done - We just need to confirm what variables we want in each plot)
# ==============================================================================
server <- function(input, output, session) {

  # --- TAB 1 OUTPUTS (Overview & Data Audit) ---------------------------------
  output$kpi_overview_1 <- renderValueBox({
    valueBox(comma(nrow(qcew_clean)), "QCEW county-industry rows (clean)", color = "light-blue", width = NULL)
  })
  output$kpi_overview_2 <- renderValueBox({
    valueBox(comma(kpi_counties), "U.S. counties covered (QCEW 2024)", color = "teal", width = NULL)
  })
  output$kpi_overview_3 <- renderValueBox({
    valueBox(paste0(kpi_months, " mo."), "Monthly time series (2015-2025)", color = "purple", width = NULL)
  })

  output$audit_table    <- renderTable({ audit_tbl },    striped = TRUE, width = "100%")
  output$features_table <- renderTable({ features_tbl }, striped = TRUE, width = "100%")
  
  # --- TAB 2 OUTPUTS (Interactive Explorer, Task 3 & 6+ Charts) --------------
  # TODO: Create a reactive() that filters your cleaned dataset using input$selected_industry / input$min_emp
  
filtered_data <- reactive({qcew_clean |>
    filter(
      industry_clean == input$selected_industry,
      annual_avg_emplvl >= input$min_emp
    )})

  
  # TODO (Done - Need to check variables) : Compute a dynamic summary KPI from your reactive filtered dataset
  output$kpi_total_emp <- renderValueBox({
    total_emp <- sum(filtered_data()$annual_avg_emplvl)
    valueBox(comma(total_emp), "Total Employment", color = "light-blue", width = NULL)
  })
  
  
  # TODO (Done - need to check variables: Task 3): Compute your weighted average here (e.g., employment-weighted wage or workplace size)
  output$kpi_weighted_avg <- renderValueBox({
    
    df <- filtered_data()
    weighted_avg <- if(sum(df$annual_avg_emplvl) > 0) {
      sum(df$total_annual_wages) /
        (52 * sum(df$annual_avg_emplvl))
    } else{
      NA_real_
    }
    valueBox(ifelse(is.na(weighted_avg), "N/A", dollar(weighted_avg)), "Employment-Weighted Weekly Wage", color = "teal", width = NULL)
  })
  

  # TODO (Task 3): Compute your unweighted geographic median here
  output$kpi_unweighted_med <- renderValueBox({
    unweighted_med <- median(
      filtered_data()$annual_avg_wkly_wage
    )
    valueBox(ifelse(is.na(unweighted_med), "N/A", dollar(unweighted_med)), "Median County Weekly Wage", color = "purple", width = NULL)
  })
  

  output$task3_table <- renderTable({
    # TODO (Task 3): Group by industry/category and compute unweighted median, weighted average, and % gap
    
    ## AI says that the calculations were already completed in Section C and assigned to task3_tbl
    task3_tbl
  }, striped = TRUE, width = "100%")
  
  


  # TODO: Replace each placeholder_plot(...) below with your real ggplot2 charts!
  output$chart_1 <- renderPlot({ggplot(task3_tbl2, aes(unweighted_median, weighted_avg)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
  geom_point(aes(size = counties), alpha = 0.7) +
  geom_text(data = slice_max(task3_tbl2, abs(gap_pct), n = 8),
            aes(label = state_abbr), vjust = -0.8, size = 2) +
  labs(x = "Unweighted median county weekly wage",
       y = "Employment-weighted average weekly wage",
       size = "Counties",
       title = "Typical county vs. where workers actually are") +
  theme_minimal()} , res = 96)
  
  
 # TODO: Add Chart 2 (e.g., Indexed Line or Histogram + Density (DONE - The variables we're using need to be finalized)
  
  output$chart_2 <- renderPlot({indexed_data <- ts_wide |>
    select(
      date,
      Avg_Hourly_Earnings_Private,
      CPI_All_Items,
      CPI_Shelter,
      CPI_Food,
      CPI_Energy
    ) |>
    pivot_longer(
      cols = -date,
      names_to = "metric",
      values_to = "value"
    ) |>
    arrange(date) |>
    group_by(metric) |>
    mutate(index = 100 * value / first(value[!is.na(value)])) |>
    ungroup()
  
  ggplot(indexed_data, aes(x = date, y = index, color = metric)) +
    geom_line(linewidth = 0.9) +
    geom_hline(yintercept = 100, linetype = "dashed") +
    scale_color_discrete(
      breaks = c(
        "Avg_Hourly_Earnings_Private",
        "CPI_All_Items",
        "CPI_Shelter",
        "CPI_Food",
        "CPI_Energy"
      ),
      labels = c(
        "Hourly Wages",
        "Overall Inflation",
        "Shelter",
        "Food",
        "Energy"
      )
    ) +
    labs(
      title = "Have Wages Kept Pace with Inflation?",
      subtitle = "Growth relative to the beginning of the dataset",
      x = "Year",
      y = "Index (Base = 100)",
      color = NULL,
      caption = "Source: U.S. Bureau of Labor Statistics"
    ) +
    theme_bls()}, res = 96)
  
  
  
  # TODO: Add Chart 3 (e.g., Calendar Heatmap or Faceted Small Multiples
  output$chart_3 <- renderPlot({ggplot(ts_wide, aes(
    x = month_lbl,
    y = factor(year),
    fill = Unemployment_Rate_Pct
  )) +
      geom_tile(color = "white") +
      scale_fill_viridis_c(
        option = "magma",
        na.value = "grey80"
      ) +
      labs(
        title = "U.S. Unemployment Over Time",
        subtitle = "Monthly unemployment rates, 2015–2025",
        x = "Month",
        y = "Year",
        fill = "Unemployment (%)",
        caption = "Source: U.S. Bureau of Labor Statistics. Grey indicates missing data."
      ) +
      theme_bls() +
      theme(legend.position = "right")}, res = 96)
  
  
  
  # TODO: Add Chart 4 (e.g., Dumbbell Range or Horizontal Bar Chart
  output$chart_4 <- renderPlot({turnover_data <- ts_wide |>
    group_by(year) |>
    summarise(
      Hires = mean(JOLTS_Hires_k, na.rm = TRUE),
      Quits = mean(JOLTS_Quits_k, na.rm = TRUE),
      Layoffs = mean(JOLTS_Layoffs_Discharges_k, na.rm = TRUE),
      .groups = "drop"
    ) |>
    pivot_longer(
      cols = c(Hires, Quits, Layoffs),
      names_to = "metric",
      values_to = "value"
    )
  
  ggplot(turnover_data, aes(x = factor(year), y = value, fill = metric)) +
    geom_col(position = "dodge") +
    labs(
      title = "Hiring, Quits, and Layoffs Over Time",
      subtitle = "Average monthly job turnover by year",
      x = "Year",
      y = "Workers (thousands)",
      fill = "Turnover Type",
      caption = "Source: U.S. Bureau of Labor Statistics"
    ) +
    theme_bls()}, res = 96)
  
  
  
  # TODO: Add Chart 5 (e.g., Scatter / Bubble Plot or State Density
  output$chart_5 <- renderPlot({wage_data <- qcew_clean |>
    filter(annual_avg_emplvl >= input$min_emp)
  
  ggplot(wage_data, aes(
    x = industry_clean,
    y = annual_avg_wkly_wage,
    fill = industry_clean
  )) +
    geom_violin(trim = TRUE, alpha = 0.6) +
    geom_boxplot(width = 0.12, fill = "white",
                 outlier.shape = NA) +
    coord_flip() +
    scale_y_continuous(labels = dollar) +
    labs(
      title = "County Wage Distributions by Industry",
      subtitle = paste("Minimum county employment:", input$min_emp),
      x = "Industry",
      y = "Average Weekly Wage ($)",
      caption = "Source: U.S. Bureau of Labor Statistics, 2024 QCEW"
    ) +
    theme_bls() +
    theme(legend.position = "none")}, res = 96)
  
  
  
  #TODO: Add Chart 6 (e.g., Choropleth Map, Treemap, or Beeswarm Plot)
  
  output$chart_6 <- renderPlot({
    
  workplace_data <- filtered_data()
  
  validate(
    need(nrow(workplace_data) >= 2,
         "Not enough observations. Lower the employment threshold.")
  )
  ggplot(workplace_data, aes(x = workers_per_estab)) +
    geom_histogram(
      aes(y = after_stat(density)),
      bins = 30,
      fill = "steelblue",
      color = "white",
      alpha = 0.6
    ) +
    geom_density(color = "darkblue", linewidth = 1) +
    geom_vline(
      xintercept = median(workplace_data$workers_per_estab),
      linetype = "dashed",
      color = "red"
    ) +
    labs(
      title = "Distribution of Workplace Size",
      subtitle = paste("Selected industry:", input$selected_industry),
      x = "Average Workers per Establishment",
      y = "Density",
      caption = "Source: U.S. Bureau of Labor Statistics, 2024 QCEW. Dashed line represents the county median."
    ) +
    theme_bls()}, res = 96)
  
  

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({ hyp_tbl }, striped = TRUE, width = "100%") #formatted earlier

  # ============================================================================
  # TODO (STEP 7 - LAST, AFTER EDA): MODEL BUILDING (lm()), DIAGNOSTICS & PREDICT
  # ============================================================================
  # Fit your linear regression model (lm()) right here OUTSIDE any reactive(),
  # so it runs once per session (after your EDA and hypothesis test) rather than
  # refitting on every slider change. Only put predict() inside a reactive().
  #
  # Pattern:
  #   my_lm        <- lm(your_y ~ your_x1 + your_x2, data = your_clean_df)
  #   my_lm_glance <- broom::glance(my_lm)
  #   my_lm_tidy   <- broom::tidy(my_lm)
  #   my_lm_aug    <- broom::augment(my_lm, data = your_clean_df)
  # --- YOUR CODE HERE (STEP 7: Fit lm() Model) --------------------------------

  #model fitting earlier in code, this is the display of the chart 
  output$lm_equation <- renderUI({
    b <- coef(wage_lm)
    p(tags$code(sprintf("log(wage) = %.2f + industry effect + %.3f·log(estabs) + %.3f·log(workers/estab)",
                        b[1], b["log_estabs"], b["log_wpe"])))
  })
  
  pred_res <- reactive({
    nd <- tibble(industry_clean = input$pred_industry,
                 log_estabs = log(input$pred_estabs),
                 log_wpe    = log(input$pred_wpe))
    predict(wage_lm, nd, interval = "confidence") |> exp()   # back to dollars/week
  })
  # --- END STEP 7 -------------------------------------------------------------
  
  

  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f", wage_glance$adj.r.squared), "Adjusted R²", color = "light-blue", width = NULL)
  })
  output$kpi_n <- renderValueBox({
    valueBox(comma(wage_glance$nobs), "Model Sample Size (N)", color = "teal", width = NULL)
  })
  output$kpi_fstat <- renderValueBox({
    valueBox(sprintf("F = %.0f", wage_glance$statistic), paste("F-test,", fmt_p(wage_glance$p.value)),
             color = "green", width = NULL)
  })
  output$lm_coef_table <- renderTable({
    ref <- sort(unique(lm_df$industry_clean))[1]   # the baseline industry lm() drops
    wage_tidy |>
      mutate(
        Term = str_remove(term, "industry_clean"),
        Estimate = round(estimate, 3),
        `p-value` = vapply(p.value, fmt_p, character(1)),
        `Plain-English Meaning` = case_when(
          term == "(Intercept)" ~ paste0("Baseline log wage for ", ref, " when the logged predictors equal 0"),
          term == "log_estabs"  ~ sprintf("10%% more establishments: about %.1f%% change in weekly wage", 100 * (1.1^estimate - 1)),
          term == "log_wpe"     ~ sprintf("10%% larger workplaces: about %.1f%% change in weekly wage", 100 * (1.1^estimate - 1)),
          TRUE ~ sprintf("About %.0f%% %s weekly wage than %s", abs(100 * (exp(estimate) - 1)),
                         if_else(estimate >= 0, "higher", "lower"), ref)
        )
      ) |>
      select(Term, Estimate, `p-value`, `Plain-English Meaning`)
  }, striped = TRUE, width = "100%")
  output$pred_table <- renderTable({
    p <- pred_res()
    bench <- industry_medians$median_wage[industry_medians$industry_clean == input$pred_industry]
    tibble(
      Metric = c("Predicted Weekly Wage", "95% Confidence Interval", "Benchmark Comparison"),
      Value  = c(dollar(p[1, "fit"]),
                 paste(dollar(p[1, "lwr"]), "to", dollar(p[1, "upr"])),
                 sprintf("%+.0f%% vs. the %s median county wage (%s)",
                         100 * (p[1, "fit"] / bench - 1), input$pred_industry, dollar(bench)))
    )
  }, striped = TRUE, width = "100%")
  
  output$pred_plot <- renderPlot({
    p <- pred_res()
    qcew_clean |>
      filter(industry_clean == input$pred_industry) |>
      ggplot(aes(annual_avg_wkly_wage)) +
      geom_histogram(bins = 40, fill = "#93c5fd", color = "white") +
      geom_vline(xintercept = p[1, "fit"], color = "#dc2626", linewidth = 1.2) +
      scale_x_continuous(labels = dollar) +
      labs(x = "County weekly wage", y = "Counties",
           title = paste("Predicted wage vs.", input$pred_industry, "counties"),
           subtitle = "Red line = model prediction") +
      theme_bls()
  }, res = 96)
  output$lm_trend_plot <- renderPlot({
    ggplot(lm_df, aes(log_wpe, log_wkly_wage)) +
      geom_point(alpha = 0.15) +
      geom_smooth(method = "lm", color = "#dc2626") +
      labs(x = "log(workers per establishment)", y = "log(weekly wage)",
           title = "Wage vs. workplace size (all industries pooled)") +
      theme_bls()
  }, res = 96)
  
  output$lm_resid_plot <- renderPlot({
    ggplot(wage_aug, aes(.fitted, .resid)) +
      geom_point(alpha = 0.15) +
      geom_hline(yintercept = 0, color = "#dc2626") +
      geom_smooth(se = FALSE, color = "#2563eb") +
      labs(x = "Fitted log wage", y = "Residual", title = "Residuals vs. fitted") +
      theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)





