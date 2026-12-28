# =============================================================================
# NFL Contract Value Analyzer — Step 2: WR market model (v1)
# =============================================================================
# Learns the "market price line" for WRs from negotiated (market) contracts:
#   log(APY as % of cap) ~ yards/game + target share + age + yards/game 2 yrs back + games
# v1 used APY % directly (a straight line) and called every star overpaid.
# v2 models the LOG of pay: each extra yard/game raises pay by a % instead of a
# fixed amount, so the curve bends upward at the top, like the real WR market.
# Then uses it to compute surplus value for every WR contract.
# =============================================================================

library(tidyverse)

model_data <- read_csv("data/model_data.csv", show_col_types = FALSE, guess_max = 1e5)

wr <- model_data |>
  filter(train_eligible, position == "WR", has_prev_season, games_prev1 > 0) |>   # negotiated deals only
  mutate(
    ypg        = receiving_yards_prev1 / games_prev1,
    ypg_prev2  = if_else(is.na(games_prev2) | games_prev2 == 0, 0,
                         receiving_yards_prev2 / games_prev2),   # didn't play 2 yrs back -> 0
    target_share = replace_na(target_share_prev1, 0),
    age        = age_prev1 + 1,                                  # age in the season the deal starts
    games      = games_prev1,
    apy_pct    = apy_cap_pct * 100,                              # 12 = 12% of the cap
    log_apy    = log(apy_pct)
  ) |>
  filter(!is.na(age))

# ---- Fit the market line -----------------------------------------------------
wr_model_v1 <- lm(apy_pct ~ ypg + target_share + age + ypg_prev2 + games, data = wr)   # linear (kept for comparison)
wr_model    <- lm(log_apy ~ ypg + target_share + age + ypg_prev2 + games, data = wr)   # v2: log
summary(wr_model)

# Coefficients are now % effects: exp(coef) - 1 = % change in pay per 1-unit change
round((exp(coef(wr_model)) - 1) * 100, 2)

# Predictions come back in log units; exp() them and apply a smearing correction
# (average of exp(residuals)) so predictions aren't biased low.
smear <- mean(exp(resid(wr_model)))

# ---- Surplus value on the training contracts ---------------------------------
wr_scored <- wr |>
  mutate(
    predicted_pct = exp(predict(wr_model, newdata = wr)) * smear,
    surplus_pct   = predicted_pct - apy_pct,          # + = bargain, - = overpaid
    predicted_apy = predicted_pct / 100 * salary_cap, # back to $M in signing-year dollars
    surplus_apy   = predicted_apy - apy
  ) |>
  select(player, signing_team, year_signed, years, apy, apy_pct, predicted_pct,
         surplus_pct, surplus_apy, ypg, target_share, age, ypg_prev2, games)

dir.create("output", showWarnings = FALSE)
write_csv(wr_scored, "output/wr_surplus_v2.csv")

# Quick looks
wr_scored |> arrange(surplus_pct) |> head(10)        # most overpaid
wr_scored |> arrange(desc(surplus_pct)) |> head(10)  # biggest bargains
