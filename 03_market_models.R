# =============================================================================
# NFL Contract Value Analyzer — Step 3: Market models for every position
# =============================================================================
# Three models per position group, all using the same inputs (see features.R):
#
#   PRICE      log(APY % of cap)        what the market pays per year
#   GUARANTEE  log(guarantees % of cap) how much guaranteed money it commits
#   HURDLE     P(APY >= 1% of cap)      whether production earns a real deal at all
#
# Design rules (each one has a reason):
#   * Train only on MARKET deals (UFA / SFA / extensions). Rookie scale, tags and
#     tenders are set by formula, not negotiation.
#   * Price & guarantee models train on deals >= 1% of the cap (~$3M in 2026).
#     Below that, pay is pinned near the league minimum and barely responds to
#     production.
#   * Hurdle (two-part) model for valuing production: P(earns a deal >= floor) x
#     predicted price + (1-P) x minimum-tier going rate. Fixes truncation bias.
#   * >= 4 games in the season before signing so per-game stats aren't noise.
#   * log(pay): the market is convex, and log keeps residual spread proportional
#     to contract size.
#   * Contract length and street-FA flag in every model (biggest single gain).
#   * PFR advanced stats only where they beat box scores on held-out deals (CB, IDL).
#   * No multicollinearity: every VIF < 5.
#   * Heteroscedasticity: weighted least squares at WR, IOL, ED, IDL, CB, S (where
#     OLS showed it); Breusch-Pagan on the weighted residuals is reported. HC3
#     robust SEs everywhere for inference; ranges built in log space.
#   * Inputs clamped to the training range at prediction time.
#
# VALIDATION: rolling-origin backtest over 5 periods. For each period the models
# are trained ONLY on deals signed before it, then predict the deals in it:
#   train <= 2016 -> test 2017-18 | <= 2018 -> 2019-20 | <= 2020 -> 2021-22
#   train <= 2022 -> test 2023-24 | <= 2024 -> 2025-26
# Every number reported is from deals the model had never seen. The spread of
# those misses sets each position's "fair range".
# =============================================================================

library(tidyverse)
library(car)       # vif()
library(lmtest)    # bptest(), coeftest()
library(sandwich)  # vcovHC()
source("features.R")

MIN_PCT   <- 1.0      # training floor, % of cap
MIN_GAMES <- 4
ADV_START <- 2019     # first signing year with PFR advanced stats for the prior season
FOLDS <- list(c(2016, 2018), c(2018, 2020), c(2020, 2022), c(2022, 2024), c(2024, 2026))

model_data <- read_csv("data/model_data.csv",         show_col_types = FALSE, guess_max = 1e5)
cap        <- read_csv("data/salary_cap_by_year.csv", show_col_types = FALSE)
CAP_2026   <- cap$salary_cap[cap$year_signed == 2026]

# -----------------------------------------------------------------------------
# Training data
# -----------------------------------------------------------------------------
all_market <- model_data |>
  filter(train_eligible) |>                      # negotiated deals only (no tags / tenders)
  mutate(pos_group = pos_group(position)) |>
  filter(!is.na(pos_group), has_prev_season, !is.na(years)) |>
  build_features() |>
  mutate(apy_pct = apy_cap_pct * 100,
         log_apy = log(apy_pct),
         gtd_pct = guarantees / salary_cap * 100,
         log_gtd = if_else(gtd_pct > 0, log(gtd_pct), NA_real_)) |>
  filter(g1 >= MIN_GAMES, !is.na(age))
train_all <- filter(all_market, apy_pct >= MIN_PCT)

min_tier <- all_market |>
  filter(apy_pct < MIN_PCT) |>
  group_by(year_signed) |>
  summarise(min_tier_pct = median(apy_pct), .groups = "drop")

gtd_formula <- function(f) update(f, log_gtd ~ .)

fit_all <- function(d_price, d_market, p) {
  adv_rows <- filter(d_price, year_signed >= ADV_START, has_adv)
  w <- p %in% WLS_POSITIONS
  list(
    base   = fit_pos(d_price, formulas[[p]], wls = w),
    adv    = if (!is.null(formulas_adv[[p]]) && nrow(adv_rows) >= 60) fit_pos(adv_rows, formulas_adv[[p]], wls = w) else NULL,
    gtd    = fit_pos(filter(d_price, !is.na(log_gtd)), gtd_formula(formulas[[p]])),
    hurdle = fit_hurdle(d_market, formulas[[p]], MIN_PCT)
  )
}

# -----------------------------------------------------------------------------
# Rolling-origin backtest
# -----------------------------------------------------------------------------
backtest <- map_dfr(names(formulas), function(p) {
  map_dfr(FOLDS, function(fd) {
    tr <- filter(train_all,  pos_group == p, year_signed <= fd[1])
    am <- filter(all_market, pos_group == p, year_signed <= fd[1])
    te <- filter(train_all,  pos_group == p, year_signed >  fd[1], year_signed <= fd[2])
    ah <- filter(all_market, pos_group == p, year_signed >  fd[1], year_signed <= fd[2])
    if (nrow(tr) < 40 || nrow(te) == 0) return(NULL)
    m <- fit_all(tr, am, p)
    ph <- predict_hurdle(m$hurdle, ah); yh <- as.integer(ah$apy_pct >= MIN_PCT)
    auc <- if (length(unique(yh)) == 2) mean(outer(ph[yh == 1], ph[yh == 0], ">")) else NA
    tibble(pos_group = p, test_period = paste0(fd[1] + 1, "-", fd[2]),
           year_signed = te$year_signed, player = te$player,
           actual_pct = te$apy_pct, pred_pct = predict_best(m, te),
           actual_gtd = te$gtd_pct,  pred_gtd = predict_pct(m$gtd, te),
           hurdle_auc = auc)
  })
})

band_sd <- backtest |>
  group_by(pos_group) |>
  summarise(price_log_sd = sqrt(mean((log(actual_pct) - log(pred_pct))^2)),
            gtd_log_sd   = sqrt(mean((log(actual_gtd[actual_gtd > 0]) - log(pred_gtd[actual_gtd > 0]))^2)),
            .groups = "drop")

validation <- backtest |>
  left_join(band_sd, by = "pos_group") |>
  group_by(pos_group) |>
  summarise(
    n_test_deals     = n(),
    test_r2          = 1 - sum((actual_pct - pred_pct)^2) / sum((actual_pct - mean(actual_pct))^2),
    rank_corr        = cor(actual_pct, pred_pct, method = "spearman"),
    typical_miss_pct = median(abs(actual_pct / pred_pct - 1)) * 100,     # median % miss
    mae_pct_cap      = mean(abs(actual_pct - pred_pct)),
    mae_2026M        = mae_pct_cap / 100 * CAP_2026,
    price_log_sd     = first(price_log_sd),
    in_fair_range    = mean(abs(log(actual_pct / pred_pct)) <= price_log_sd) * 100,
    gtd_r2           = { ok <- actual_gtd > 0; 1 - sum((actual_gtd[ok] - pred_gtd[ok])^2) / sum((actual_gtd[ok] - mean(actual_gtd[ok]))^2) },
    gtd_log_sd       = first(gtd_log_sd),
    hurdle_auc       = mean(unique(hurdle_auc), na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(model_confidence = case_when(test_r2 >= 0.6 ~ "High", test_r2 >= 0.45 ~ "Medium", TRUE ~ "Low"))

by_period <- backtest |>
  group_by(test_period) |>
  summarise(n = n(),
            test_r2 = 1 - sum((actual_pct - pred_pct)^2) / sum((actual_pct - mean(actual_pct))^2),
            typical_miss_pct = median(abs(actual_pct / pred_pct - 1)) * 100, .groups = "drop")

print(validation |> mutate(across(where(is.numeric), \(x) round(x, 3))), width = Inf)
print(by_period |> mutate(across(where(is.numeric), \(x) round(x, 3))))

# -----------------------------------------------------------------------------
# Final models: refit on ALL years
# -----------------------------------------------------------------------------
final <- map(set_names(names(formulas)), \(p)
  fit_all(filter(train_all, pos_group == p), filter(all_market, pos_group == p), p))

# Breusch-Pagan on the (weighted) residuals: for WLS models this tests whether the
# weighting removed the heteroscedasticity
bp_weighted <- function(mod) {
  w <- if (is.null(weights(mod))) rep(1, nobs(mod)) else weights(mod)
  e <- resid(mod) * sqrt(w); X <- model.matrix(mod)
  stat <- summary(lm(I(e^2) ~ X[, -1]))$r.squared * nobs(mod)
  pchisq(stat, ncol(X) - 1, lower.tail = FALSE)
}

diag_one <- function(mod, p, which) {
  if (is.null(mod)) return(NULL)
  rob <- coeftest(mod, vcov = vcovHC(mod, type = "HC3"))
  v   <- vif(mod)
  tibble(pos_group = p, model = which, term = rownames(rob),
         estimate = rob[, 1], robust_se = rob[, 2], p_value = rob[, 4],
         pct_effect = (exp(rob[, 1]) - 1) * 100,
         vif = c(NA, v)[match(rownames(rob), c("(Intercept)", names(v)))],
         n = nobs(mod), r2_in_sample = summary(mod)$r.squared,
         estimator = if (isTRUE(mod$wls)) "WLS" else "OLS",
         bp_pvalue = bp_weighted(mod))
}
coefs <- imap_dfr(final, \(m, p) bind_rows(diag_one(m$base, p, "price"),
                                           diag_one(m$adv,  p, "price_adv"),
                                           diag_one(m$gtd,  p, "guarantee")))

dir.create("output", showWarnings = FALSE)
write_csv(validation, "output/model_validation.csv")
write_csv(by_period,  "output/backtest_by_period.csv")
write_csv(backtest,   "output/backtest_predictions.csv")
write_csv(coefs,      "output/model_coefficients.csv")
write_csv(min_tier,   "output/min_tier_by_year.csv")
saveRDS(list(models = final, validation = validation, min_tier = min_tier),
        "output/market_models.rds")

cat("\nMax VIF across all models:", round(max(coefs$vif, na.rm = TRUE), 2), "\n")
