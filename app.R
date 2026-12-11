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
# ---- Shared color system (colorblind-safe, WCAG-minded) ---------------------
pal <- list(
  primary  = "#1d4ed8",   # your existing blue; ~6.7:1 on white
  neutral  = "#6b7280",   # reference lines, de-emphasized data (~4.8:1)
  text     = "#374151",
  grid     = "#e5e7eb",
  pos      = "#0072B2",   # above / increase (blue)
  neg      = "#D55E00",   # below / decrease (vermillion)
  mid      = "#f7f7f7"
)

# Categorical: Okabe-Ito, ordered for contrast; yellow omitted (fails on white)
cat_pal <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#56B4E9", "#CC79A7", "#4b5563")

scale_color_cat <- function(...) scale_color_manual(values = cat_pal, ...)
scale_fill_cat  <- function(...) scale_fill_manual(values = cat_pal, ...)

# Sequential (heatmaps, ridges filled by value): viridis is perceptually uniform + CVD-safe
scale_fill_seq  <- function(...) scale_fill_viridis_c(option = "viridis", end = 0.95, ...)

# Diverging (gaps, % change): blue <-> vermillion through a light neutral
scale_fill_div  <- function(...) scale_fill_gradient2(low = pal$neg, mid = pal$mid, high = pal$pos, midpoint = 0, ...)
theme_bls <- function(base_size = 12) {
  theme_minimal(base_size = base_size) +
    theme(
      text             = element_text(color = pal$text),
      plot.title       = element_text(face = "bold", color = "#111827"),
      plot.subtitle    = element_text(color = pal$text),
      plot.caption     = element_text(color = pal$neutral, size = base_size - 3),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = pal$grid),
      legend.position  = "bottom"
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

upper_tail <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(
    p99_wage   = quantile(annual_avg_wkly_wage, 0.99),
    max_wage   = max(annual_avg_wkly_wage),
    n_outliers = sum(annual_avg_wkly_wage > quantile(annual_avg_wkly_wage, 0.75) +
                       1.5 * IQR(annual_avg_wkly_wage)),
    .groups = "drop"
  )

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

# # Official BLS national weekly wage (US000, private sector, 2024 annual) - edited by Mary: we might need to take the section out, there is a problem with US000
# us000_file <- "data/bls_us000.csv"
# bls_national <- if (file.exists(us000_file)) {
#   read_csv(us000_file, col_types = cols(industry_code = col_character(), official_wage = col_double()))
# } else {
#   tibble(industry_code = character(), official_wage = double())
# }
# bls_national <- mutate(bls_national, industry_code = str_replace(industry_code, "-", "_"))
# industry_lookup <- mutate(industry_lookup, industry_code = str_replace(industry_code, "-", "_"))
# 
# task3_verification <- task3_tbl |>
#   left_join(industry_lookup, by = "industry_clean") |>
#   left_join(bls_national, by = "industry_code") |>
#   mutate(difference_dollars = weighted_avg - official_wage,
#          difference_pct = 100 * (weighted_avg - official_wage) / official_wage)


# ---- TASK 3 PART 2: Official BLS National Verification ----

# Match industry names with industry codes
industry_lookup <- qcew_clean |>
  distinct(industry_code, industry_clean) |>
  mutate(industry_code = str_replace(industry_code, "-", "_"))

# Official national average weekly wages
# Source: https://www.bls.gov/cew/data-viewer.htm
# Year: 2024, Annual, Private sector, United States (US000)

bls_national <- tibble(
  industry_code = c("44_45", "51", "62"),
  official_wage = c(809, 3355, 1243)
)

# Compare calculated wages against official BLS figures
task3_verification <- task3_tbl |>
  left_join(industry_lookup, by = "industry_clean") |>
  left_join(bls_national, by = "industry_code") |>
  mutate(
    difference_dollars = weighted_avg - official_wage,
    difference_pct = 100 * (weighted_avg - official_wage) /
      official_wage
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
  "QCEW", "Small-area employment cutoff",
  "An adjustable minimum employment threshold of 50 jobs by default allows users to exclude small county-industry observations that may produce extreme wage values.",
  "QCEW", "Year / qtr columns", "QCEW", "Upper-tail wage outliers (> Q3 + 1.5 x IQR), retained",
  paste(paste0(upper_tail$industry_clean, ": ", upper_tail$n_outliers), collapse = "; "), "2024 / \"A\" only: no time trend, qtr kept as text"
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



lm_df <- qcew_clean |>
  mutate(log_estabs = log(annual_avg_estabs),
         log_wpe    = log(workers_per_estab))

industry_medians <- qcew_clean |>
  group_by(industry_clean) |>
  summarise(median_wage = median(annual_avg_wkly_wage), .groups = "drop")

t_pairs <- tribble(
  ~Question,                 ~var,                  ~Label,
  "Q4: wages vs. shelter",   "wage_minus_shelter",  "Wage growth minus shelter inflation (percentage points)",
  "Q4: wages vs. food",      "wage_minus_food",     "Wage growth minus food inflation (percentage points)",
  "Q4: wages vs. energy",    "wage_minus_energy",   "Wage growth minus energy inflation (percentage points)"
)

hyp_tbl <- t_pairs |>
  mutate(res = map(var, \(v) {
    d  <- ts_wide |> select(covid_label, value = all_of(v)) |> drop_na()
    tt <- t.test(value ~ covid_label, data = d)   # Welch two-sample t-test
    tibble(mean_before = unname(tt$estimate[1]),
           mean_after  = unname(tt$estimate[2]),
           t = unname(tt$statistic), p = tt$p.value, n = nrow(d))
  })) |>
  unnest(res) |>
  mutate(
    Comparison = Label,
    `Mean before / after Mar 2020` = sprintf("%+.2f / %+.2f percentage points", mean_before, mean_after),
    Result = sprintf("t = %.2f, n = %d, %s | %s", t, n,
                     vapply(p, fmt_p, character(1)), vapply(p, decide, character(1))),
    Interpretation = sprintf(
      "Wages %s relative to this price category before March 2020 (%+.2f percentage points) than after (%+.2f percentage points). %s",
      if_else(mean_before > mean_after, "grew better", "grew worse"),
      mean_before, mean_after,
      if_else(p < 0.05,
              "The difference is statistically significant, so COVID likely had some effect.",
              "The difference is not statistically significant, so there is no clear evidence COVID had an effect.")
    )
  ) |>
  select(Question, Comparison, `Mean before / after Mar 2020`, Result, Interpretation)

# Slider ranges taken from the data (1st-99th percentile) so users can't extrapolate wildly
estab_rng <- quantile(lm_df$annual_avg_estabs, c(.01, .99)) |> round()
wpe_rng   <- quantile(lm_df$workers_per_estab, c(.01, .99)) |> round(1)
#lm code


# --- END STEP 2 --------------------------------------------------------------
# ==============================================================================
# CHART HELPERS (Task 4): data prep, plot and insight text for Charts 2-6
# Plain functions so the server stays short and each chart is easy to explain.
# ==============================================================================

cor_pairs <- tribble(
  ~Question,                          ~x,                      ~y,             ~Pair,                                              ~pos_text,                                                      ~neg_text,                                                                                                               
  "Q1: wages vs. turnover",           "quits_to_layoffs",      "wage_yoy_pct", "Quits-to-layoffs ratio vs. wage growth (YoY %)",   "When workers quit at a higher rate then they are laid off, wage growth is higher.", "When workers quit at a higher rate then they are laid off, wage growth is lower.",
  "Q2: inflation vs. layoffs",        "cpi_yoy_pct",           "layoffs_rate", "Inflation (CPI YoY %) vs. layoffs rate",           "Higher inflation is correlated with higher layoff rates.",                              "Higher inflation is correlated with lower layoff rates, and lower inflation with higher layoffs.",
  "Q5: unemployment vs. inflation",   "Unemployment_Rate_Pct", "cpi_yoy_pct",  "Unemployment rate vs. inflation (CPI YoY %)",      "Higher unemployment is correlated with higher inflation.",                  "Higher unemployment is correlated with lower inflation."
)

cor_tbl <- cor_pairs |>
  mutate(res = map2(x, y, \(xv, yv) {
    d  <- ts_wide |> select(all_of(c(xv, yv))) |> drop_na()
    ct <- cor.test(d[[1]], d[[2]])
    tibble(r = unname(ct$estimate), p = ct$p.value, n = nrow(d))
  })) |>
  unnest(res) |>
  mutate(
    Strength  = case_when(abs(r) >= 0.7 ~ "strong", abs(r) >= 0.4 ~ "moderate", abs(r) >= 0.2 ~ "weak", TRUE ~ "very weak/none"),
    Direction = if_else(r >= 0, "positive", "negative"),
    Result = sprintf("r = %+.2f (%s, %s), n = %d, %s | %s", r, Strength, Direction, n,
                     vapply(p, fmt_p, character(1)), vapply(p, decide, character(1))),
    Interpretation = sprintf(
      "%s The relationship is %s and explains about %.0f%% of the variation. %s",
      if_else(r >= 0, pos_text, neg_text),
      Strength,
      100 * r^2,
      if_else(p < 0.05, "It is statistically significant, but significance does not mean the link is strong.",
              "It is not statistically significant, so there is no clear evidence of a relationship.")
    
    )
  ) |>
  select(Question, Pair, Result, Interpretation)

src_cap <- "Source: U.S. Bureau of Labor Statistics."
wr_t <- function(x) str_wrap(x, 42)   # wrap titles
wr_s <- function(x) str_wrap(x, 54)   # wrap subtitles
wr_c <- function(x) str_wrap(x, 68)   # wrap captions
mon_yr  <- function(d) format(d, "%b %Y")
listing <- function(x) if (length(x) == 0) "none" else paste(x, collapse = ", ")
covid_start <- as.Date("2020-03-01")
gap_month   <- as.Date("2025-10-01")

# ---- Chart 2: Indexed multi-series line (wages vs. price categories) ---------
series_labels <- c(
  Avg_Hourly_Earnings_Private = "Hourly earnings",
  CPI_All_Items = "All-items prices", CPI_Shelter = "Shelter prices",
  CPI_Food = "Food prices", CPI_Energy = "Energy prices"
)

indexed_df <- function(date_range, series) {
  
  keep <- c("Avg_Hourly_Earnings_Private", series)
  
  d <- ts_wide |>
    filter(date >= date_range[1], date <= date_range[2]) |>
    select(date, all_of(keep)) |>
    arrange(date)
  
  # Identify months with data for all selected series
  common_dates <- d |>
    filter(if_all(all_of(keep), ~ !is.na(.x)))
  
  # Ensure all series have the same starting and ending months
  if (nrow(common_dates) == 0) {
    d <- slice_head(d, n = 0)
  } else {
    d <- d |>
      filter(date >= min(common_dates$date),
             date <= max(common_dates$date))
  }
  
  d |>
    pivot_longer(-date, names_to = "metric", values_to = "value") |>
    group_by(metric) |>
    mutate(index = 100 * value / first(value)) |>
    ungroup() |>
    mutate(metric = factor(unname(series_labels[metric]),
                           levels = unname(series_labels)))
}

chart_indexed <- function(date_range, series) {
  d <- indexed_df(date_range, series)
  
  validate(need(n_distinct(d$date) >= 12,
                "Pick a comparable date window of at least 12 months."))
  
  cols <- c("Hourly earnings" = "#111827",
            "All-items prices" = "#6b7280",
            "Shelter prices" = "#d95f02",
            "Food prices" = "#1b9e77",
            "Energy prices" = "#7570b3")
  
  p <- ggplot(d, aes(date, index, color = metric,
                     linewidth = metric == "Hourly earnings")) +
    geom_hline(yintercept = 100, color = "grey70",
               linetype = "dotted") +
    geom_line(na.rm = TRUE) +
    scale_linewidth_manual(
      values = c(`TRUE` = 1.3, `FALSE` = 0.8),
      guide = "none") +
    scale_color_manual(values = cols, name = NULL) +
    guides(color = guide_legend(nrow = 2)) +
    labs(
      title = wr_t("Did paychecks keep pace with prices?"),
      subtitle = wr_s("All series start at 100 in the first common month; higher values indicate greater cumulative growth."),
      x = NULL,
      y = "Index (base = 100)",
      caption = wr_c("Source: U.S. Bureau of Labor Statistics. Missing observations are not imputed.")
    ) +
    theme_bls()
  
  if (any(d$date == gap_month & is.na(d$value))) {
    p <- p +
      geom_vline(xintercept = gap_month,
                 linetype = "dashed", color = "grey50") +
      labs(caption = wr_c(
        "Source: U.S. Bureau of Labor Statistics.
      Dashed line: October 2025 data gaps due to the federal funding lapse."
      ))
  }
  
  p
}

insight_indexed <- function(date_range, series) {
  d <- indexed_df(date_range, series)
  
  if (n_distinct(d$date) < 12) {
    return("Pick a comparable date window of at least 12 months.")
  }
  
  ends <- d |>
    group_by(metric) |>
    summarise(end = last(index), .groups = "drop")
  
  w <- ends$end[ends$metric == "Hourly earnings"]
  
  o <- ends |>
    filter(metric != "Hourly earnings") |>
    mutate(diff = round(w - end, 1)) |>
    arrange(diff)
  
  if (nrow(o) == 0) {
    return("Select at least one price series to compare with wages.")
  }
  
  items <- function(x) {
    if (nrow(x) == 0) {
      "none"
    } else {
      paste0(x$metric, " (",
             sprintf("%+.1f%%", x$end - 100),
             ")", collapse = ", ")
    }
  }
  
  top <- o[1, ]
  
  closing <- if (top$diff < 0) {
    sprintf(
      "%s outpaced paychecks the most, increasing %.1f percentage points more than wages.",
      top$metric, -top$diff
    )
  } else {
    "No selected price category outpaced paychecks by a measurable margin at the displayed precision."
  }
  
  sprintf(
    paste0(
      "Between %s and %s, nominal hourly earnings changed by %+.1f%%. ",
      "Wages ran ahead of: %s. ",
      "Wages fell behind: %s. ",
      "Wages approximately kept pace with: %s. %s"
    ),
    mon_yr(min(d$date)),
    mon_yr(max(d$date)),
    w - 100,
    items(filter(o, diff > 0)),
    items(filter(o, diff < 0)),
    items(filter(o, diff == 0)),
    closing
  )
}

# ---- Chart 3: Calendar heatmap (year x month) --------------------------------
heat_choices <- c(
  "Unemployment rate (%)" = "Unemployment_Rate_Pct",
  "Inflation: CPI year-over-year (%)" = "cpi_yoy_pct",
  "Wage growth: year-over-year (%)" = "wage_yoy_pct"
)

heat_df <- function(col, date_range) {
  ts_wide |>
    filter(date >= date_range[1], date <= date_range[2]) |>
    transmute(date, year, month_lbl, value = .data[[col]])
}

chart_heatmap <- function(col, date_range) {
  
  lab <- names(heat_choices)[match(col, heat_choices)]
  d <- heat_df(col, date_range)
  
  ggplot(d, aes(month_lbl, factor(year), fill = value)) +
    geom_tile(color = "white", linewidth = 0.4) +
    geom_text(
      data = filter(d, date == gap_month, is.na(value)),
      aes(label = "n/a"), size = 3, color = "grey30"
    ) +
    scale_fill_viridis_c(
      option = "C", na.value = "grey88", name = NULL
    ) +
    scale_y_discrete(limits = rev) +
    labs(
      title = wr_t(paste0(lab, " by month")),
      subtitle = wr_s("Each cell is one month; gray = no data"),
      x = NULL,
      y = NULL,
      caption = wr_c("Source: U.S. Bureau of Labor Statistics. Gray cells indicate unavailable observations.")
    ) +
    theme_bls() +
    theme(
      legend.position = "right",
      panel.grid = element_blank()
    )
}

insight_heatmap <- function(col, date_range) {
  
  all_data <- heat_df(col, date_range)
  
  lab <- names(heat_choices)[match(col, heat_choices)]
  
  d <- all_data |> filter(!is.na(value))
  
  if (nrow(d) == 0) {
    return("No observations are available for the selected period.")
  }
  
  hi <- d |> slice_max(value, n = 1, with_ties = FALSE)
  lo <- d |> slice_min(value, n = 1, with_ties = FALSE)
  
  missing_text <- c()
  
  if (any(is.na(all_data$value[all_data$date == gap_month]))) {
    missing_text <- c(
      missing_text,
      "October 2025 (the 2025 funding lapse)"
    )
  }
  
  if (col != "Unemployment_Rate_Pct" &&
      any(is.na(all_data$value[all_data$year == 2015]))) {
    missing_text <- c(
      missing_text,
      "months in 2015 with no prior year to compare with"
    )
  }
  
  sprintf(
    "%s was highest in %s (%.1f) and lowest in %s (%.1f). The brightest cells indicate the highest values. %s",
    lab, mon_yr(hi$date), hi$value,
    mon_yr(lo$date), lo$value,
    if (length(missing_text) > 0) {
      paste0(
        "Gray cells mean no data: ",
        paste(missing_text, collapse = " and "), "."
      )
    } else if (any(is.na(all_data$value))) {
      "Gray cells indicate unavailable observations."
    } else {
      ""
    }
  )
}

# ---- Chart 4: Dumbbell (faceted lines) --------------------------------
facet_df <- function(view, date_range) {
  d <- ts_wide |> mutate(openings_rate = 100 * JOLTS_Job_Openings_k / Total_Nonfarm_Payrolls_k)
  spec <- if (view == "turnover") {
    c("Job openings" = "openings_rate", "Hires" = "hires_rate", "Quits" = "quits_rate", "Layoffs & discharges" = "layoffs_rate")
  } else {
    c("Unemployment rate (%)" = "Unemployment_Rate_Pct", "Inflation: CPI YoY (%)" = "cpi_yoy_pct",
      "Core inflation YoY (%)" = "core_yoy_pct", "Wage growth YoY (%)" = "wage_yoy_pct")
  }
  d |>
    filter(date >= date_range[1], date <= date_range[2]) |>
    select(date, all_of(unname(spec))) |>
    pivot_longer(-date, names_to = "col", values_to = "value") |>
    mutate(panel = factor(names(spec)[match(col, spec)], levels = names(spec)))
}

chart_facets <- function(view, date_range) {
  d <- facet_df(view, date_range) |> filter(!is.na(value))
  validate(need(nrow(d) > 12, "Pick a date window of at least a year."))
  
  summ <- d |>
    group_by(panel) |>
    summarise(pre    = if (any(date < covid_start)) mean(value[date < covid_start]) else NA_real_,
              peak   = max(value),
              latest = value[which.max(date)],
              .groups = "drop")
  
  long <- summ |>
    pivot_longer(c(pre, peak, latest), names_to = "stat", values_to = "value") |>
    mutate(stat = factor(stat, levels = c("pre", "peak", "latest"),
                         labels = c("Avg. before Mar 2020", "Peak in window", "Latest")))
  
  rng <- long |> group_by(panel) |>
    summarise(lo = min(value, na.rm = TRUE), hi = max(value, na.rm = TRUE), .groups = "drop")
  
  unit <- if (view == "turnover") "per 100 jobs" else "percent"
  
  ggplot(long, aes(value, panel)) +
    geom_segment(data = rng, aes(x = lo, xend = hi, y = panel, yend = panel),
                 color = pal$grid, linewidth = 3, lineend = "round", inherit.aes = FALSE) +
    geom_point(aes(color = stat, shape = stat), size = 4, na.rm = TRUE) +
    geom_text(aes(label = sprintf("%.1f", value)), vjust = -1.1, size = 3.4,
              color = pal$text, check_overlap = TRUE, na.rm = TRUE) +
    scale_color_manual(values = c("Avg. before Mar 2020" = pal$neutral,
                                  "Peak in window"       = pal$neg,
                                  "Latest"               = pal$pos)) +
    scale_shape_manual(values = c("Avg. before Mar 2020" = 15,   # square
                                  "Peak in window"       = 17,   # triangle
                                  "Latest"               = 16))+  # circle
   scale_y_discrete(limits = rev) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.08))) +
    expand_limits(x = 0) +
    labs(title = wr_t(if (view == "turnover") "Job turnover: before COVID, 2015-2025 peak and now" else "Unemployment, inflation and wages: before, at peak and now"),
         subtitle = wr_s(paste0("All series share one axis (", unit, ") starting at 0. Gray bar = range between the three markers.")),
         x = if (view == "turnover") "Per 100 jobs" else "Percent", y = NULL,
         color = NULL, shape = NULL,
         caption = wr_c("Source: U.S. Bureau of Labor Statistics. Oct 2025 is missing (2025 funding lapse).")) +
    theme_bls() +
    theme(panel.grid.major.y = element_blank())
}

insight_facets <- function(view, date_range) {
  d <- facet_df(view, date_range) |> filter(!is.na(value))
  
  s <- d |>
    group_by(panel) |>
    summarise(pre         = if (any(date < covid_start)) mean(value[date < covid_start]) else NA_real_,
              peak        = max(value),
              peak_date   = date[which.max(value)],
              latest      = value[which.max(date)],
              latest_date = max(date),
              .groups = "drop") |>
    mutate(change = latest - pre)
  
  describe <- function(panel, pre, peak, peak_date, latest, latest_date, change) {
    panel <- as.character(panel)
    txt <- if (peak_date == latest_date) {
      sprintf("%s is at its highest point in the window, %.1f in %s",
              panel, peak, mon_yr(peak_date))
    } else {
      sprintf("%s peaked at %.1f in %s and stood at %.1f in %s",
              panel, peak, mon_yr(peak_date), latest, mon_yr(latest_date))
    }
    if (!is.na(pre)) {
      rel <- if (abs(change) < 0.05) "about level with"
      else sprintf("%.1f %s", abs(change), if (change > 0) "above" else "below")
      txt <- paste0(txt, sprintf(", which is %s its pre-pandemic average of %.1f", rel, pre))
    }
    paste0(txt, ".")
  }
  
  lines <- mapply(describe, s$panel, s$pre, s$peak, s$peak_date,
                  s$latest, s$latest_date, s$change,
                  USE.NAMES = FALSE)
  
  unit <- if (view == "turnover") "per 100 jobs" else "percent"
  intro <- sprintf("All series share one axis (%s) starting at 0. ", unit)
  
  big <- s |> filter(!is.na(change)) |> slice_max(abs(change), n = 1, with_ties = FALSE)
  closing <- if (nrow(big) == 0) {
    " Widen the date window to start before March 2020 to see the pre-pandemic baseline."
  } else {
    sprintf(" The biggest gap between today and the pre-pandemic baseline is in %s (%s%.1f).",
            big$panel, if (big$change > 0) "+" else "\u2212", abs(big$change))
  }
  
  paste0(intro, paste(lines, collapse = " "), closing)
}

# ---- Chart 5: Grouped bar (annual job turnover) -------------------------------
annual_turnover_df <- function(date_range) {
  ts_wide |>
    filter(date >= date_range[1], date <= date_range[2]) |>
    group_by(year) |>
    summarise(Hires = mean(hires_rate, na.rm = TRUE), Quits = mean(quits_rate, na.rm = TRUE),
              `Layoffs & discharges` = mean(layoffs_rate, na.rm = TRUE), .groups = "drop") |>
    pivot_longer(-year, names_to = "type", values_to = "rate") |>
    mutate(type = factor(type, levels = c("Hires", "Quits", "Layoffs & discharges")), year = factor(year))
}

chart_bars <- function(date_range) {
  d <- annual_turnover_df(date_range)
  validate(need(nrow(d) > 0, "Pick a date window."))
  ggplot(d, aes(year, rate, fill = type)) +
    geom_col(position = "dodge", width = 0.8) +
    scale_fill_manual(values = c("Hires" = "#1b9e77", "Quits" = "#d95f02", "Layoffs & discharges" = "#7570b3"), name = NULL) +
    labs(title = wr_t("Hiring, quitting and layoffs by year"),
         subtitle = wr_s("Average monthly rate per 100 nonfarm jobs (partial years use the months in the window)"),
         x = NULL, y = "Average per 100 jobs", caption = wr_c("Source: U.S. Bureau of Labor Statistics (JOLTS)")) +
    theme_bls() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
}

insight_bars <- function(date_range) {
  d <- annual_turnover_df(date_range)
  top <- d |> group_by(type) |> slice_max(rate, n = 1, with_ties = FALSE) |> ungroup()
  sprintf("Highest annual averages: %s. Comparing the bars within a year shows whether workers were choosing to leave (quits) or being pushed out (layoffs) at that time.",
          paste0(top$type, " in ", top$year, " (", sprintf("%.1f", top$rate), ")", collapse = "; "))
}

# ---- Chart 6: Ridgeline (county wage distributions by region) ----------------
ridge_df <- function(industry, min_emp) {
  qcew_clean |> filter(industry_clean == industry, annual_avg_emplvl >= min_emp, !is.na(region))
}

chart_ridges <- function(industry, min_emp) {
  d <- ridge_df(industry, min_emp)
  validate(need(nrow(d) > 20, "Too few counties: lower the minimum employment filter."))
  ggplot(d, aes(annual_avg_wkly_wage, fct_rev(region), fill = region)) +
    ggridges::geom_density_ridges(alpha = 0.8, scale = 1.1, quantile_lines = TRUE, quantiles = 2, color = "grey25") +
    scale_x_log10(labels = label_dollar(accuracy = 1)) +
    scale_fill_manual(values = c(Northeast = "#1b9e77", Midwest = "#d95f02", South = "#7570b3", West = "#e7298a"), guide = "none") +
    labs(title = wr_t(paste0("County weekly wages by region: ", industry)),
         subtitle = wr_s("Each ridge = distribution of county average weekly wages (log scale); line = regional median"),
         x = "Average weekly wage ($, log scale)", y = NULL,
         caption = wr_c("Source: U.S. Bureau of Labor Statistics, QCEW 2024 annual averages (private sector)")) +
    theme_bls()
}

insight_ridges <- function(industry, min_emp) {
  d <- ridge_df(industry, min_emp)
  if (nrow(d) <= 20) return("Too few counties meet the minimum employment filter: lower it to see the regional comparison.")
  m <- d |> group_by(region) |> summarise(med = median(annual_avg_wkly_wage), n = n(), .groups = "drop") |> arrange(desc(med))
  sprintf("For %s, the region with the highest median county wage is the %s ($%s/wk) and the lowest is the %s ($%s/wk), a gap of %.0f%%. Wider ridges mean wages vary more from county to county; a long right tail means a few very high-wage counties. (%s counties shown.)",
          industry, m$region[1], format(round(m$med[1]), big.mark = ","), m$region[nrow(m)],
          format(round(m$med[nrow(m)]), big.mark = ","), 100 * (m$med[1] / m$med[nrow(m)] - 1), format(nrow(d), big.mark = ","))
}
# ==============================================================================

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
        sliderInput("min_emp", "Minimum County Employment", min = 0, max = 5000, value = 50, step = 50),
        sliderInput("date_range", "Date window (Charts 2-5)", min = min(ts_wide$date), max = max(ts_wide$date),
                    value = c(min(ts_wide$date), max(ts_wide$date)), timeFormat = "%b %Y"),
        checkboxGroupInput("price_series", "Price series vs. wages (Chart 2)",
                           choices = c("Shelter" = "CPI_Shelter", "Food" = "CPI_Food", "Energy" = "CPI_Energy", "All items" = "CPI_All_Items"),
                           selected = c("CPI_Shelter", "CPI_Food", "CPI_Energy")),
        selectInput("heat_metric", "Heatmap metric (Chart 3)", choices = heat_choices),
        radioButtons("facet_view", "Dumbbell chart (Chart 4)",
                     choices = c("Job turnover" = "turnover", "Unemployment & inflation" = "macro"))
      )
    ),

    # --- Sidebar Note for Tab 3 (Model) ---
    conditionalPanel(
      condition = "input.tabs == 'model'",
      div(
        class = "sidebar-filter-card",
        div(class = "sidebar-card-title", icon("chart-line"), "Model Summary"),
        p("Hypothesis tests, the linear model, its diagnostics and a live wage predictor.",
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
      tags$style(HTML("
  /* ---- Base text: larger, more open ---- */
  body { font-size: 15px; line-height: 1.55; }
  .content-wrapper p, .content-wrapper li { font-size: 15px; line-height: 1.6; }
  .content-wrapper p { max-width: 80ch; }          /* shorter lines are easier to read */
  .box-title { font-size: 16px; font-weight: 600; }

  /* ---- KPI cards: stop truncating the numbers, make labels legible ---- */
  .kpi-row .small-box h3 {
    white-space: normal; overflow: visible; text-overflow: clip;
    font-size: clamp(22px, 2.4vw, 32px); font-weight: 700; line-height: 1.15;
  }
  .kpi-row .small-box p { font-size: 14px; font-weight: 500; line-height: 1.35; }
  .small-box .icon { display: none; }              /* decorative icons add clutter behind the text */

  /* ---- Insight callouts ---- */
  .box-body .shiny-html-output > p {
    font-size: 14.5px; line-height: 1.65; color: #1f2937 !important; background: #f1f7fb;
  }

  /* ---- Tables ---- */
  .table { font-size: 14px; }
  .table > thead > tr > th { font-size: 13px; }
  .table > tbody > tr > td, .table > thead > tr > th { padding: 8px 10px; }
  .table-striped > tbody > tr:nth-of-type(odd) { background-color: #f8fafc; }

  /* ---- Sidebar ---- */
  .skin-blue .sidebar-menu > li > a { font-size: 14.5px; color: #1f2937; }
  .sidebar-filter-card label, .sidebar-filter-card .control-label { font-size: 13.5px; color: #1f2937 !important; }
  .sidebar-filter-card .radio label, .sidebar-filter-card .checkbox label { font-size: 13.5px; }
  .sidebar-footer-note { font-size: 12.5px; color: #475569; }
  .sidebar-section-label { color: #475569; }

  /* ---- Box headers: make sure titles are always readable ---- */
  .box.box-solid > .box-header .box-title { color: #fff; }
  .box.box-solid.box-warning > .box-header .box-title { color: #1f2937; }

  /* ---- Plots: don't force a minimum width that shrinks text on small screens ---- */
  .shiny-plot-output img { min-width: 0; }
")),
      tags$script(HTML("
        $(document).on('click', '.sidebar-toggle', function() {
          setTimeout(function() { $(window).trigger('resize'); }, 350);
        });
      ")),
      # --- Palette -> CSS variables (single source of truth with the charts) ----------
      tags$style(HTML(sprintf("
  :root {
    --blue:      %s;   /* pal$pos: primary / positive */
    --vermil:    %s;   /* pal$neg: negative */
    --text:      %s;
    --grid:      %s;
    --neutral:   %s;
    /* Darker fills so white text passes 4.5:1 */
    --vermil-bg: #b34700;
    --green-bg:  #007a5a;
    --amber-bg:  #e69f00;  /* paired with dark text */
    --slate-bg:  #4b5563;
    --navy:      #00395a;
    --navy-dark: #002b45;
    --tint:      #eaf3f9;
    --page:      #f5f7fa;
  }
", pal$pos, pal$neg, pal$text, pal$grid, pal$neutral))),
      
      tags$style(HTML("
  body, .content-wrapper, .right-side {
    font-family: -apple-system, 'Segoe UI', Roboto, 'Helvetica Neue', Arial, sans-serif;
    background-color: var(--page) !important;
    color: var(--text);
  }
  h3, h4, h5 { color: #111827; letter-spacing: -0.01em; }

  /* ---- Header ---- */
  .skin-blue .main-header .logo,
  .skin-blue .main-header .navbar { background-color: var(--navy); }
  .skin-blue .main-header .logo:hover,
  .skin-blue .main-header .navbar .sidebar-toggle:hover { background-color: var(--navy-dark); }

  /* ---- Sidebar ---- */
  .sidebar-section-label { color: #64748b; }            /* was 2.6:1, now 4.8:1 */
  .skin-blue .sidebar-menu > li:hover > a {
    background-color: var(--page) !important; color: #111827 !important;
  }
  .skin-blue .sidebar-menu > li.active > a {
    background-color: var(--tint) !important;
    color: #005a8c !important;
    box-shadow: inset 3px 0 0 var(--blue);
  }
  .skin-blue .sidebar-menu > li.active > a .fa,
  .skin-blue .sidebar-menu > li.active > a .fas,
  .skin-blue .sidebar-menu > li.active > a .far { color: var(--blue); }
  .sidebar-filter-card { background-color: var(--page); border-color: var(--grid); }
  .sidebar-card-title  { color: var(--text); border-bottom-color: var(--grid); }

  /* ---- Slider, checkbox, radio ---- */
  .irs--shiny .irs-bar { background: var(--blue); border-color: var(--blue); }
  .irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single { background: var(--blue); }
  .irs--shiny .irs-handle { border-color: var(--blue); }
  input[type='checkbox'], input[type='radio'] { accent-color: var(--blue); }

  /* ---- Boxes: softer cards ---- */
  .box {
    border-radius: 10px; border: 1px solid var(--grid);
    box-shadow: 0 1px 3px rgba(17, 24, 39, 0.06);
    overflow: hidden;
  }
  .box.box-solid > .box-header { border-radius: 0; padding: 10px 14px; }
  .box-title { font-size: 15px; font-weight: 600; }
  .box-body  { padding: 14px 16px; }

  /* Recolor shinydashboard statuses (solidHeader = TRUE) */
  .box.box-solid.box-primary { border-color: var(--blue); }
  .box.box-solid.box-primary > .box-header { background: var(--blue); color: #fff; }

  .box.box-solid.box-info { border-color: var(--slate-bg); }
  .box.box-solid.box-info > .box-header { background: var(--slate-bg); color: #fff; }

  .box.box-solid.box-success { border-color: var(--green-bg); }
  .box.box-solid.box-success > .box-header { background: var(--green-bg); color: #fff; }

  .box.box-solid.box-warning { border-color: var(--amber-bg); }
  .box.box-solid.box-warning > .box-header { background: var(--amber-bg); color: #1f2937; }
  .box.box-solid.box-warning > .box-header .box-title { color: #1f2937; }

  /* Unfilled boxes (e.g., the plain status = 'primary' cards) */
  .box.box-primary { border-top: 3px solid var(--blue); }
  .box.box-info    { border-top: 3px solid var(--slate-bg); }
  .box.box-success { border-top: 3px solid var(--green-bg); }
  .box.box-warning { border-top: 3px solid var(--amber-bg); }

  /* ---- KPI value boxes ---- */
  .small-box { border-radius: 10px; box-shadow: 0 1px 3px rgba(17, 24, 39, 0.10); }
  .small-box .icon { opacity: 0.18; }
  .small-box.bg-blue, .small-box.bg-light-blue, .small-box.bg-aqua,
  .small-box.bg-teal, .small-box.bg-navy   { background-color: var(--blue)      !important; color: #fff !important; }
  .small-box.bg-green                      { background-color: var(--green-bg)  !important; color: #fff !important; }
  .small-box.bg-red, .small-box.bg-orange,
  .small-box.bg-maroon                     { background-color: var(--vermil-bg) !important; color: #fff !important; }
  .small-box.bg-yellow                     { background-color: var(--amber-bg)  !important; color: #1f2937 !important; }
  .small-box.bg-purple, .small-box.bg-black { background-color: var(--slate-bg) !important; color: #fff !important; }
  .small-box h3, .small-box p { color: inherit !important; }

  /* ---- Tables ---- */
  .table { font-size: 13px; margin-bottom: 8px; }
  .table > thead > tr > th {
    background: var(--tint); color: #111827; font-weight: 600;
    border-bottom: 2px solid var(--blue);
  }
  .table-striped > tbody > tr:nth-of-type(odd) { background-color: #fafbfc; }
  .table > tbody > tr > td { border-top-color: var(--grid); }

  /* ---- Insight text under each chart: callout style ---- */
  .box-body .shiny-html-output > p {
    background: var(--tint);
    border-left: 4px solid var(--blue);
    border-radius: 0 8px 8px 0;
    padding: 10px 14px;
    margin: 12px 0 0 0 !important;
    color: var(--text) !important;
    font-size: 13.5px; line-height: 1.5;
  }

  /* ---- Keyboard focus visible everywhere ---- */
  a:focus-visible, button:focus-visible, input:focus-visible,
  select:focus-visible, .selectize-input.focus {
    outline: 3px solid var(--blue) !important; outline-offset: 2px;
  }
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
            h3("Where Work Pays: Wages, Inflation and Turnover", style = "margin-top: 0; font-weight: 600;"),
            p("Focus: whether pay kept up with prices, how it moved with job turnover, and where it differs. Data: the BLS monthly time series (2015-2025) and QCEW county wages by industry (2024). Questions:",
              style = "color: #4a5568;"),
            tags$ol(
              tags$li("What is the relationship between wages and job turnover?"),
              tags$li("Is there a relationship between inflation and the national layoffs rate?"),
              tags$li("How much do average county weekly wages differ across Information/Tech, Healthcare and Retail, and are those differences statistically significant?"),
              tags$li("Did wage growth keep pace with Shelter, Food and Energy inflation, and which category outpaced paychecks the most? Was COVID a significant factor in any patterns?"),
              tags$li("What is the relationship between unemployment and inflation? ")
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
            title = "Data Cleaning & Audit Summary",
            status = "warning", solidHeader = TRUE, width = 6,
            p("The missing October 2025 month is kept as NA so year-over-year lags stay aligned. Statewide and unknown-county rows, territories and non-positive values are removed from QCEW. OEWS files are not used."),
            tableOutput("audit_table")
          ),
          box(
            title = "Engineered Features Summary",
            status = "success", solidHeader = TRUE, width = 6,
            p("Variables derived from the raw BLS columns and used in the charts, tests and model."),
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
            title = "Chart 1: Typical County vs. Typical Worker by State",
            status = "primary", solidHeader = TRUE, width = 7,
            plotOutput("chart_1", height = 500),
            uiOutput("chart_1_insight")
          ),
          box(
            title = "Summary Table (Typical County vs. Typical Worker)",
            status = "info", solidHeader = TRUE, width = 5,
            tableOutput("task3_table")
          )
        ),

        # Charts 2 & 3
        fluidRow(
          box(title = "Chart 2: Indexed Line - Wages vs. Shelter, Food & Energy Prices",
              status = "primary", solidHeader = TRUE, width = 6,
              plotOutput("chart_2", height = 330), uiOutput("chart_2_insight")),
          box(title = "Chart 3: Calendar Heatmap - Unemployment, Inflation or Wage Growth",
              status = "primary", solidHeader = TRUE, width = 6,
              plotOutput("chart_3", height = 330), uiOutput("chart_3_insight"))
        ),
        
        # Charts 4 & 5
        fluidRow(
          box(title = "Chart 4: Dumbbell - Job Turnover",
              status = "primary", solidHeader = TRUE, width = 6,
              plotOutput("chart_4", height = 330), uiOutput("chart_4_insight")),
          box(title = "Chart 5: Grouped Bar - Hiring, Quits & Layoffs by Year",
              status = "primary", solidHeader = TRUE, width = 6,
              plotOutput("chart_5", height = 330), uiOutput("chart_5_insight"))
        ),
        
        # Chart 6
        fluidRow(
          box(title = "Chart 6: Ridgeline - County Wages by Region",
              status = "primary", solidHeader = TRUE, width = 12,
              plotOutput("chart_6", height = 340), uiOutput("chart_6_insight"))
        )
      ),
      
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # =======================================================================
      # TAB 3: HYPOTHESIS TEST, LINEAR MODEL (lm) & LIVE PREDICTOR (Task 5)
      # TODO (STEP 5): Update labels & prediction inputs to match your lm()
      # =======================================================================
      tabItem(
        tabName = "model",
        # Task 5A: Statistical Hypothesis Test
        # Task 5A: Statistical Hypothesis Test
        fluidRow(
          box(
            title = "Statistical Hypothesis Testing",
            status = "warning", solidHeader = TRUE, width = 12,
            
            h4("T-tests for research question 4 (before vs. after March 2020)",
               style = "font-weight: 600;"),
            
            p(tags$b("H0: "),
              "mean (wage growth minus price inflation) is the same before and after March 2020."),
            
            p(tags$b("H1: "),
              "the means differ."),
            
            p("Welch t-test, alpha = 0.05."),
            
            tableOutput("hypothesis_test_table"),
            
            hr(),
            
            h4("Correlation tests for research questions 1, 2 and 5 (cor.test)",
               style = "font-weight: 600;"),
            
            p(tags$b("Null Hypothesis (H0): "),
              "the two monthly series have no linear correlation (r = 0)."),
            
            p(tags$b("Alternative Hypothesis (H1): "),
              "r is not 0."),
            
            p("Decision at alpha = 0.05."),
            
            tableOutput("cor_table"),
            
            hr(),
            
            p(tags$b("Caveat: "),
              "correlation is not causation. Monthly values are autocorrelated and 2020 is an extreme year, so these p-values are optimistic.")
          )
        ),

        # Task 5B: Model Rationale & Goodness-of-Fit KPIs
        fluidRow(
          box(
            width = 12, status = "primary",
            h3("Linear Regression Model (lm) & Live Predictor", style = "margin-top: 0; font-weight: 600;"),
            
            p(tags$b("Research Question: "),
              "How well can industry type, the number of establishments,
  and average workplace size predict average weekly wages
  across U.S. counties?"),
            
            p("Model: log(weekly wage) ~ industry + log(establishments) + log(workers per establishment). ",
              "Wages are right-skewed, so the log transformation helps reduce skewness. ",
              "The coefficient on the logged predictor reads as a percent change. ",
              "A 1% increase in a predictor is a associated with an approximately proportional ",
              "percentage change in the weekly wages equal to its estimated coefficient, holding the other predictors constant.", style = "color: #4a5568;"),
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
            uiOutput("lm_trend_insight")
          ),
          box(
            title = "Residual Diagnostic Plot (Residuals vs. Fitted)",
            status = "primary", solidHeader = TRUE, width = 6,
            plotOutput("lm_resid_plot", height = 330),
            uiOutput("lm_resid_insight")
          )
        )
      )
    )
  )
)

# ==============================================================================
# TODO (STEP 6): FILL IN YOUR SERVER LOGIC (REACTIVES, CHARTS, TABLES, PREDICT)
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
  output$kpi_total_emp <- renderValueBox({
    d <- filtered_data()
    valueBox(comma(sum(d$annual_avg_emplvl)), paste0("Jobs in ", input$selected_industry, " (", comma(nrow(d)), " counties)"),
             color = "light-blue", width = NULL)
  })
  output$kpi_weighted_avg <- renderValueBox({
    d <- filtered_data()
    val <- if (nrow(d) == 0) "n/a" else dollar(sum(d$total_annual_wages) / (52 * sum(d$annual_avg_emplvl)), accuracy = 1)
    valueBox(val, "Typical WORKER: employment-weighted avg (dollars per week)", color = "teal", width = NULL)
  })
  output$kpi_unweighted_med <- renderValueBox({
    d <- filtered_data()
    val <- if (nrow(d) == 0) "n/a" else dollar(median(d$annual_avg_wkly_wage), accuracy = 1)
    valueBox(val, "Typical COUNTY: unweighted median (dollars per week)", color = "purple", width = NULL)
  })
  
  output$task3_table <- renderTable({
    task3_verification |>
      transmute(
        Industry                    = industry_clean,
        `Typical county (median)`   = dollar(unweighted_median, accuracy = 1),
        `Typical worker (weighted)` = dollar(weighted_avg, accuracy = 1),
        Gap                         = sprintf("%+.0f%%", gap_pct),
        `BLS US000`                 = if_else(is.na(official_wage), "enter value", dollar(official_wage, accuracy = 1)),
        `Ours vs. BLS`              = if_else(is.na(difference_pct), "-", sprintf("%+.1f%%", difference_pct))
      )
  }, striped = TRUE, width = "100%")
  
  state_gap <- reactive({
    filtered_data() |>
      group_by(state_abbr) |>
      summarise(counties = n(), unweighted_median = median(annual_avg_wkly_wage),
                weighted_avg = sum(total_annual_wages) / (52 * sum(annual_avg_emplvl)), .groups = "drop") |>
      mutate(gap_pct = 100 * (weighted_avg / unweighted_median - 1))
  })
  
  output$chart_1 <- renderPlot({
    d <- state_gap()
    validate(need(nrow(d) >= 3, "Too few states: lower the minimum employment filter."))
    # tile map: each state's square sits roughly where the state is
    grid <- tibble(
      state_abbr = c("AK","ME", "VT","NH", "WA","ID","MT","ND","MN","IL","WI","MI","NY","MA",
                     "OR","NV","WY","SD","IA","IN","OH","PA","NJ","CT","RI",
                     "CA","UT","CO","NE","MO","KY","WV","VA","MD","DE",
                     "AZ","NM","KS","AR","TN","NC","SC","DC", "OK","LA","MS","AL","GA", "HI","TX","FL"),
      col = c(0,11, 10,11, 1:10, 1:11, 1:10, 2:9, 4:8, 0,4,9),
      row = rep(0:7, times = c(2, 2, 10, 11, 10, 8, 5, 3))
    ) |>
      left_join(d, by = "state_abbr") |>
      mutate(label = paste0(state_abbr, "\n", if_else(is.na(gap_pct), "n/a", sprintf("%+.0f%%", gap_pct))),
             dark  = !is.na(gap_pct) & abs(gap_pct) > 0.55 * max(abs(gap_pct), na.rm = TRUE))
    top <- max(abs(grid$gap_pct), na.rm = TRUE)
    
    ggplot(grid, aes(col, row)) +
      geom_tile(aes(fill = gap_pct), width = 0.94, height = 0.94) +
      geom_text(aes(label = label, color = dark), size = 3.1, lineheight = 0.95, fontface = "bold") +
      scale_fill_gradient2(low = "#b91c1c", mid = "#f1f5f9", high = "#1e3a8a", midpoint = 0,
                           limits = c(-top, top), na.value = "grey85", guide = "none") +
      scale_color_manual(values = c(`FALSE` = "#111827", `TRUE` = "white"), guide = "none") +
      scale_y_reverse() +
      coord_equal() +
      labs(title = str_wrap(paste0("Typical ", input$selected_industry, " worker vs. typical county: "), 55),
           subtitle = str_wrap("How much more the typical worker earns than the typical county. Darker blue = bigger gap; red = the county figure is higher.", 70),
           caption = "Source: U.S. Bureau of Labor Statistics, QCEW 2024 (private sector).") +
      theme_void(base_size = 12) +
      theme(plot.title = element_text(face = "bold"),
            plot.subtitle = element_text(color = "#4a5568", margin = margin(t = 4, b = 8)),
            plot.caption = element_text(color = "#718096", hjust = 0),
            plot.margin = margin(10, 10, 10, 10))
  }, res = 96)
  
  output$chart_1_insight <- renderUI({
    s <- state_gap(); req(nrow(s) >= 3)
    hi <- slice_max(s, gap_pct, n = 3, with_ties = FALSE)
    lo <- slice_min(s, gap_pct, n = 1, with_ties = FALSE)
    n_above <- sum(s$weighted_avg > s$unweighted_median)
    t3 <- task3_tbl
    txt <- sprintf("For %s, the typical worker earns more than the typical county in %d of %d states. The biggest gaps are %s, where pay is concentrated in a few large, high-wage counties; %s has the smallest gap (%+.0f%%). Across industries the gap is largest for %s (%+.0f%%) and smallest for %s (%+.0f%%), which shows how strongly each industry's jobs cluster in particular places.",
                   input$selected_industry, n_above, nrow(s),
                   paste0(hi$state_abbr, " (", sprintf("%+.0f%%", hi$gap_pct), ")", collapse = ", "),
                   lo$state_abbr, lo$gap_pct,
                   t3$industry_clean[1], t3$gap_pct[1], t3$industry_clean[nrow(t3)], t3$gap_pct[nrow(t3)])
    v <- task3_verification
    bls <- if (all(is.na(v$official_wage))) {
      "BLS US000 check: official national wage values have not yet been entered."
    } else {
      sprintf(
        "BLS US000 Verification: Our county-level employment-weighted average wages differ from the official BLS national figures by %+.1f%% to %+.1f%%. These small discrepancies are expected because the BLS suppresses certain county-level employment and wage statistics to protect the confidentiality of individual businesses. These confidential observations are excluded from our county-level CSV but remain incorporated into the official BLS national dataset displayed on the BLS website. Despite these differences in data coverage, our calculated weighted averages closely align with the official national figures.",
        min(v$difference_pct, na.rm = TRUE),
        max(v$difference_pct, na.rm = TRUE)
      )
    }
    tagList(p(tags$b("Insight: "), txt, style = "margin-top: 8px; color: #4a5568;"), p(bls, style = "color: #4a5568;"))
  })
  
  # ---- Charts 2-6 (helpers are defined above the UI) -------------------------
  output$chart_2 <- renderPlot({ chart_indexed(input$date_range, input$price_series) }, res = 96)
  output$chart_2_insight <- renderUI({
    p(tags$b("Insight: "), insight_indexed(input$date_range, input$price_series), style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$chart_3 <- renderPlot({chart_heatmap(input$heat_metric, input$date_range)}, res = 96)
  output$chart_3_insight <- renderUI({
    p(tags$b("Insight: "),insight_heatmap(input$heat_metric, input$date_range), style = "margin-top: 8px; color: #4a5568;"
    )
  })
  
  output$chart_4 <- renderPlot({ chart_facets(input$facet_view, input$date_range) }, res = 96)
  output$chart_4_insight <- renderUI({
    p(tags$b("Insight: "), insight_facets(input$facet_view, input$date_range), style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$chart_5 <- renderPlot({ chart_bars(input$date_range) }, res = 96)
  output$chart_5_insight <- renderUI({
    p(tags$b("Insight: "), insight_bars(input$date_range), style = "margin-top: 8px; color: #4a5568;")
  })
  
  output$chart_6 <- renderPlot({ chart_ridges(input$selected_industry, input$min_emp) }, res = 96)
  output$chart_6_insight <- renderUI({
    p(tags$b("Insight: "), insight_ridges(input$selected_industry, input$min_emp), style = "margin-top: 8px; color: #4a5568;")
  })

  # --- TAB 3A OUTPUT: STATISTICAL HYPOTHESIS TEST (Task 5A) ------------------
  output$hypothesis_test_table <- renderTable({ hyp_tbl }, striped = TRUE, width = "100%") #formatted earlier

  output$tukey_table <- renderTable({ tukey_tbl }, striped = TRUE, width = "100%")
  output$cor_table <- renderTable({ cor_tbl }, striped = TRUE, width = "100%")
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

  wage_lm     <- lm(log_wkly_wage ~ industry_clean + log_estabs + log_wpe, data = lm_df)
  wage_glance <- broom::glance(wage_lm)
  wage_tidy   <- broom::tidy(wage_lm)
  wage_aug    <- broom::augment(wage_lm, data = lm_df)
  
  output$lm_equation <- renderUI({
    b <- coef(wage_lm)
    p(tags$code(sprintf("log(wage) = %.2f + industry effect + %.3f·log(estabs) + %.3f·log(workers/estab)",
                        b[1], b["log_estabs"], b["log_wpe"])))
  })
  

  pred_res <- reactive({
    req(input$pred_estabs, input$pred_estabs > 0, input$pred_wpe > 0)
    nd <- tibble(industry_clean = input$pred_industry,
                 log_estabs = log(input$pred_estabs),
                 log_wpe    = log(input$pred_wpe))
    ci <- predict(wage_lm, nd, interval = "confidence") |> exp()
    pi <- predict(wage_lm, nd, interval = "prediction") |> exp()
    list(fit = ci[1, "fit"], ci_lwr = ci[1, "lwr"], ci_upr = ci[1, "upr"],
         pi_lwr = pi[1, "lwr"], pi_upr = pi[1, "upr"])
  })
  
  observeEvent(input$pred_industry, {
    d <- filter(lm_df, industry_clean == input$pred_industry)
    updateNumericInput(session, "pred_estabs", value = round(median(d$annual_avg_estabs)))
    updateSliderInput(session, "pred_wpe", value = round(2 * median(d$workers_per_estab)) / 2)
  })
  # --- END STEP 7 -------------------------------------------------------------

  output$kpi_r2 <- renderValueBox({
    valueBox(sprintf("%.3f / %.3f", wage_glance$r.squared, wage_glance$adj.r.squared), "R² / Adjusted R²", color = "light-blue", width = NULL)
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
        `Std. Error` = round(std.error, 4),
        `t-statistic` = round(statistic, 2),
        `p-value` = vapply(p.value, fmt_p, character(1)),
        `Plain-English Meaning` = case_when(
          term == "(Intercept)" ~ paste0("Baseline log wage for ", ref, " when the logged predictors equal 0"),
          term == "log_estabs"  ~ sprintf("10%% more establishments: about %.1f%% change in weekly wage", 100 * (1.1^estimate - 1)),
          term == "log_wpe"     ~ sprintf("10%% larger workplaces: about %.1f%% change in weekly wage", 100 * (1.1^estimate - 1)),
          TRUE ~ sprintf("About %.0f%% %s weekly wage than %s", abs(100 * (exp(estimate) - 1)),
                         if_else(estimate >= 0, "higher", "lower"), ref)
        )
      ) |>
      select(Term, Estimate, `Std. Error`, `t-statistic`, `p-value`, `Plain-English Meaning`)
  }, striped = TRUE, width = "100%")
  
  
  output$pred_table <- renderTable({
    p <- pred_res()
    bench <- industry_medians$median_wage[industry_medians$industry_clean == input$pred_industry]
    tibble(
      Metric = c("Predicted Weekly Wage (typical county)",
                 "95% Confidence Interval (geometric mean wage)",
                 "95% Prediction Interval (a single county)",
                 "Benchmark Comparison"),
      Value = c(dollar(p$fit),
                paste(dollar(p$ci_lwr), "to", dollar(p$ci_upr)),
                paste(dollar(p$pi_lwr), "to", dollar(p$pi_upr)),
                sprintf("%+.0f%% vs. the %s median county wage (%s)",
                        100 * (p$fit / bench - 1), input$pred_industry, dollar(bench)))
    )
  }, striped = TRUE, width = "100%")
  
  
  output$pred_plot <- renderPlot({
    p <- pred_res()
    qcew_clean |>
      filter(industry_clean == input$pred_industry) |>
      ggplot(aes(annual_avg_wkly_wage)) +
      geom_histogram(bins = 40, fill = pal$neutral, alpha = 0.35, color = "white") +
      geom_vline(xintercept = p$fit, color = pal$neg, linewidth = 1.2) +
      geom_vline(xintercept = c(p$pi_lwr, p$pi_upr), color = pal$neg,
                 linetype = "dashed", linewidth = 0.9) +
      scale_x_continuous(labels = dollar) +
      labs(x = "County weekly wage", y = "Counties",
           title = paste("Predicted vs. Actual County Wages:",input$pred_industry),
           subtitle = "Solid line = prediction; dashed = 95% prediction interval") +
      theme_bls()
  }, res = 96)
  
  output$lm_trend_plot <- renderPlot({
    ggplot(lm_df, aes(log_wpe, log_wkly_wage, color = industry_clean,
                      linetype = industry_clean)) +
      geom_point(alpha = 0.12) +
      geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
      scale_color_cat() +
      labs(x = "log(workers per establishment)", y = "log(weekly wage)",
           color = NULL, linetype = NULL,
           title = "Wage vs. workplace size, by industry") +
      guides(color = guide_legend(override.aes = list(alpha = 1, linewidth = 1.2))) +
      theme_bls()
  }, res = 96)
  output$lm_trend_insight <- renderUI({
    r <- lm_df |>
      group_by(industry_clean) |>
      summarise(r = cor(log_wpe, log_wkly_wage), .groups = "drop")
    
    p(tags$b("Insight: "),
      "Correlation between log workplace size and log weekly wage: ",
      paste0(r$industry_clean, " r = ", sprintf("%+.2f", r$r), collapse = "; "),
      ". Each line represents a separate linear regression by industry.
    All three industries exhibit a positive correlation, with Retail Trade
    having the strongest linear association and Information Tech Media
    having the weakest.")
  })
  
  output$lm_resid_insight <- renderUI({
    
    # Identify the highest 10% of fitted values
    top <- wage_aug$.fitted >= quantile(wage_aug$.fitted, 0.9)
    
    # Calculate residual quartiles and interquartile range
    Q1 <- quantile(wage_aug$.resid, 0.25, na.rm = TRUE)
    Q3 <- quantile(wage_aug$.resid, 0.75, na.rm = TRUE)
    
    iqr <- Q3 - Q1
    
    # Calculate outlier boundaries
    lower_bound <- Q1 - 1.5 * iqr
    upper_bound <- Q3 + 1.5 * iqr
    
    # Count potential outliers
    large_residuals <- sum(
      wage_aug$.resid < lower_bound |
        wage_aug$.resid > upper_bound,
      na.rm = TRUE
    )
    
    p(
      tags$b("Diagnostics & Limitations: "),
      sprintf(
        paste0(
          "There is some slight nonlinearity toward the upper end ",
          "of the residual plot. However, observations are sparse ",
          "in this region, making it difficult to establish a ",
          "pattern. ",
          "The residual spread (standard deviation) is %.2f ",
          "for the highest 10%% of fitted values and %.2f ",
          "for the remaining observations. ",
          "%d observations are identified as potential outliers ",
          "because their residuals fall more than 1.5 times ",
          "the interquartile range below the first quartile ",
          "or above the third quartile. ",
          "These outliers are retained in the data because they ",
          "may reflect genuine, unusual wages. ",
          "The model identifies patterns in the data without ",
          "accounting for differences in cost of living or ",
          "occupation As a result, the model ",
          "describes associations rather than ",
          "causal effects."
        ),
        sd(wage_aug$.resid[top]),
        sd(wage_aug$.resid[!top]),
        large_residuals
      )
    )
  })
  
  output$lm_resid_plot <- renderPlot({
    ggplot(wage_aug, aes(.fitted, .resid)) +
      geom_point(alpha = 0.15, color = pal$neutral) +
      geom_hline(yintercept = 0, color = pal$neg, linewidth = 0.9) +
      geom_smooth(se = FALSE, color = pal$pos, linewidth = 1.1) +
      labs(x = "Fitted log wage", y = "Residual", title = "Residuals vs. fitted") +
      theme_bls()
  }, res = 96)
}

# ==============================================================================
# 4. LAUNCH THE APP
# ==============================================================================
shinyApp(ui, server)





