# =============================================================================
# NFL Contract Value Analyzer — Step 4: Grade every contract
# =============================================================================
# For every contract since 2013 (market, rookie, tag, tender):
#
#   PRICE GRADE   (deals >= 1% of cap)  "Was it priced fairly WHEN HE SIGNED?"
#     market value = the median of what the market pays for his production, for
#     that contract length and type, shown with the 25th-75th percentile of
#     comparable deals (half land inside). Bargain / Overpaid = beyond the wider
#     band where ~2/3 of deals land (+/- 1 backtest SD) AND off by >= ~$1.5M/yr.
#     (fair_low / fair_high columns = those verdict thresholds.)
#
#   GUARANTEE GRADE  "Was the guaranteed money in line with the market?"
#     same idea for total guaranteed dollars.
#
#   REALIZED VALUE   "Did he EARN it over the seasons played on the deal?"
#     each season on the contract is valued as if he hit the market right after
#     it (two-part model: P(real deal) x price + (1-P) x minimum-tier rate).
#
#   CURRENT VALUE    (every contract) "If he signed this same deal today, what
#     would his most recent full season earn?" Fills the gap for rookies and
#     minimum-salary players.
#
# Any grade that can't be given says why (e.g. "Rookie scale (not graded)").
#
# All money is shown both as % of cap and in 2026-cap dollars ($M), so a 2015
# deal and a 2026 deal are directly comparable.
# =============================================================================

library(tidyverse)
source("features.R")

mm         <- readRDS("output/market_models.rds")
models     <- mm$models
validation <- mm$validation
min_tier   <- mm$min_tier

contracts      <- read_csv("data/contracts.csv",      show_col_types = FALSE, guess_max = 1e5)
player_seasons <- read_csv("data/player_seasons.csv", show_col_types = FALSE, guess_max = 1e5)
model_data     <- read_csv("data/model_data.csv",     show_col_types = FALSE, guess_max = 1e5)
cap            <- read_csv("data/salary_cap_by_year.csv", show_col_types = FALSE)
CAP_2026       <- cap$salary_cap[cap$year_signed == 2026]
MIN_PCT        <- 1.0
to_M           <- function(pct) pct / 100 * CAP_2026

bands <- validation |>
  select(pos_group, price_log_sd, gtd_log_sd, model_confidence)

# A deal is only called Bargain / Overpaid if it is outside the fair range AND
# the gap is material: >= 0.5% of the cap (~$1.5M/yr in 2026) for APY, >= 1% of
# the cap (~$3M) for total guarantees. Without this, % ranges flag cheap deals
# constantly ($1M vs $1.6M is "60% off" but only $600K).
MATERIAL_APY_PCT <- 0.5

# Percentile band shown to users: the 25th-75th percentile of comparable deals,
# i.e. where half of them land. Built from each position's backtest spread
# (log space); verified on held-out deals: exactly 50% landed inside. The model's
# market value sits at the median (48.6% of held-out deals came in above it).
# Verdicts use the wider band (+/- 1 SD, where ~2/3 land) so only clear outliers
# get flagged.
Z_IQR <- qnorm(0.75)   # 0.674
MATERIAL_GTD_PCT <- 1.0
verdict <- function(actual, pred, sd, material = MATERIAL_APY_PCT) case_when(
  is.na(pred) | is.na(actual)                                   ~ NA_character_,
  log(actual) > log(pred) + sd & actual - pred >= material      ~ "Overpaid",
  log(actual) < log(pred) - sd & pred - actual >= material      ~ "Bargain",
  TRUE                                                          ~ "Fair"
)

by_group <- function(df, fun) {
  df |>
    group_by(pos_group) |>
    group_modify(\(d, k) fun(d, models[[k$pos_group]])) |>
    ungroup()
}

# -----------------------------------------------------------------------------
# 1. PRICE + GUARANTEE GRADE at signing
# -----------------------------------------------------------------------------
price <- model_data |>
  filter(contract_class %in% c("market", "tag", "tender"), has_prev_season, !is.na(years)) |>
  mutate(pos_group = pos_group(position)) |>
  filter(!is.na(pos_group)) |>
  build_features() |>
  mutate(apy_pct = apy_cap_pct * 100, gtd_pct = guarantees / salary_cap * 100) |>
  filter(apy_pct >= MIN_PCT, g1 >= 1, !is.na(age)) |>
  by_group(\(d, m) mutate(d, price_pred_pct = predict_best(m, d),
                             gtd_pred_pct   = predict_pct(m$gtd, d))) |>
  left_join(bands, by = "pos_group") |>
  transmute(otc_id, year_signed, years, apy,
            price_pred_pct,
            price_low_pct  = price_pred_pct * exp(-price_log_sd),
            price_high_pct = price_pred_pct * exp( price_log_sd),
            price_verdict  = verdict(apy_pct, price_pred_pct, price_log_sd),
            gtd_pct, gtd_pred_pct,
            gtd_low_pct    = gtd_pred_pct * exp(-gtd_log_sd),
            gtd_high_pct   = gtd_pred_pct * exp( gtd_log_sd),
            gtd_verdict    = if_else(gtd_pct <= 0, "No guarantees",
                                     verdict(gtd_pct, gtd_pred_pct, gtd_log_sd, MATERIAL_GTD_PCT)))

# -----------------------------------------------------------------------------
# 2. REALIZED VALUE over the seasons played on each deal
# -----------------------------------------------------------------------------
games_2026_max <- max(player_seasons$games[player_seasons$season == 2026], na.rm = TRUE)
ps <- player_seasons |>   # 2026 is partial: scale games to a 17-game pace
  mutate(games      = if_else(season == 2026, games * 17 / games_2026_max, games),
         snap_games = if_else(season == 2026, snap_games * 17 / games_2026_max, snap_games))

prod_cols <- setdiff(names(ps), c("gsis_id", "season", "team"))
s1 <- ps |> select(-team) |> rename_with(\(x) paste0(x, "_prev1"), all_of(prod_cols)) |> rename(prod_season = season)
s2 <- ps |> select(-team) |> rename_with(\(x) paste0(x, "_prev2"), all_of(prod_cols)) |>
  mutate(prod_season = season + 1L) |> select(-season)

# Open-market value of one season of production (two-part model):
#   P(real deal) x predicted price + (1 - P) x minimum-tier going rate
value_seasons <- function(df) {
  df |>
    by_group(\(d, m) mutate(d,
      p_real_deal   = predict_hurdle(m$hurdle, d),
      price_if_real = predict_best(m, d))) |>
    mutate(market_year = pmin(prod_season + 1L, max(min_tier$year_signed))) |>
    left_join(min_tier, by = c("market_year" = "year_signed")) |>
    mutate(season_value_pct = p_real_deal * price_if_real + (1 - p_real_deal) * min_tier_pct)
}

graded_pool <- contracts |>
  filter(contract_class %in% c("market", "rookie", "tag", "tender"),
         year_signed >= 2013, !is.na(gsis_id), !is.na(years)) |>
  mutate(pos_group = pos_group(position), apy_pct = apy_cap_pct * 100,
         contract_id = row_number()) |>
  filter(!is.na(pos_group))

contract_seasons <- graded_pool |>
  mutate(last_season = pmin(year_signed + years - 1L, 2026L)) |>
  filter(last_season >= year_signed) |>
  mutate(prod_season = map2(year_signed, last_season, seq)) |>
  unnest(prod_season) |>
  inner_join(s1, by = c("gsis_id", "prod_season")) |>
  left_join(s2, by = c("gsis_id", "prod_season")) |>
  # Rookies are valued at what the open market would pay for their production on
  # a standard deal: 2 years (the median market contract), not their 4-year rookie
  # term (the model would otherwise price them like proven players on long deals).
  mutate(years         = if_else(contract_class == "rookie", 2, years),
         contract_type = if_else(contract_class == "rookie", "UFA", contract_type)) |>
  build_features() |>
  filter(g1 >= 4, !is.na(age)) |>
  value_seasons()

realized <- contract_seasons |>
  group_by(contract_id) |>
  summarise(seasons_valued        = n(),
            realized_value_pct    = mean(season_value_pct),
            realized_surplus_pct  = mean(season_value_pct - apy_pct),
            realized_surplus_total_pct = sum(season_value_pct - apy_pct),
            .groups = "drop")

# -----------------------------------------------------------------------------
# 3. CURRENT MARKET VALUE for every contract (rookies and minimum deals included)
# -----------------------------------------------------------------------------
# "If he signed this same deal today, what would his recent production earn?"
#   * Production = his most recent season with 8+ games (falls back to 4+ if he
#     has none), so a short injury-shortened stretch can't swing the number.
#   * Terms = the contract's own length and type, so the comparison with his
#     salary is apples to apples; rookie deals use the standard 2-year market
#     footing, like realized value.
latest_season <- s1 |>
  mutate(g_any = coalesce(games_prev1, snap_games_prev1)) |>
  filter(g_any >= 4) |>
  group_by(gsis_id) |>
  arrange(desc(g_any >= 8), desc(prod_season), .by_group = TRUE) |>
  slice(1) |>
  ungroup() |>
  select(gsis_id, prod_season)

current_value <- graded_pool |>
  inner_join(latest_season, by = "gsis_id") |>
  inner_join(s1, by = c("gsis_id", "prod_season")) |>
  left_join(s2, by = c("gsis_id", "prod_season")) |>
  mutate(years         = if_else(contract_class == "rookie", 2, years),
         contract_type = if_else(contract_class == "rookie", "UFA", contract_type)) |>
  build_features() |>
  filter(!is.na(age)) |>
  value_seasons() |>
  left_join(bands |> select(pos_group, price_log_sd), by = "pos_group") |>
  transmute(contract_id,
            current_value_season = prod_season,
            current_value_pct    = season_value_pct,
            current_low_pct      = season_value_pct * exp(-price_log_sd),
            current_high_pct     = season_value_pct * exp( price_log_sd))

# -----------------------------------------------------------------------------
# 4. Combine
# -----------------------------------------------------------------------------
grades <- graded_pool |>
  left_join(price, by = c("otc_id", "year_signed", "years", "apy")) |>
  left_join(realized, by = "contract_id") |>
  left_join(current_value, by = "contract_id") |>
  left_join(bands, by = "pos_group") |>
  mutate(
    contract_active_2026 = status == "Active" & year_signed + years - 1L >= 2026,
    seasons_elapsed  = pmax(0L, pmin(year_signed + years - 1L, 2026L) - year_signed + 1L),
    # every blank grade gets its reason
    price_verdict    = case_when(contract_class == "rookie" ~ "Rookie scale (not graded)",
                                 apy_pct < MIN_PCT          ~ "Minimum tier (not graded)",
                                 is.na(price_verdict)       ~ "No qualifying prior season (not graded)",
                                 TRUE                       ~ price_verdict),
    realized_verdict = case_when(!is.na(realized_value_pct) ~ verdict(apy_pct, realized_value_pct, price_log_sd),
                                 year_signed >= 2026        ~ "Too early (deal started in 2026)",
                                 TRUE                       ~ "Didn't play 4+ games in a season on this deal"),
    gtd_verdict      = case_when(!is.na(gtd_verdict)         ~ gtd_verdict,
                                 TRUE                        ~ "Not graded"),
    # dollars, restated at the 2026 cap
    apy_2026M            = to_M(apy_pct),
    market_value_2026M   = to_M(price_pred_pct),
    fair_low_2026M       = to_M(price_low_pct),
    fair_high_2026M      = to_M(price_high_pct),
    market_p25_2026M     = to_M(price_pred_pct * exp(-Z_IQR * price_log_sd)),
    market_p75_2026M     = to_M(price_pred_pct * exp( Z_IQR * price_log_sd)),
    price_surplus_2026M  = to_M(price_pred_pct - apy_pct),
    gtd_2026M            = to_M(gtd_pct),
    gtd_market_2026M     = to_M(gtd_pred_pct),
    gtd_fair_low_2026M   = to_M(gtd_low_pct),
    gtd_fair_high_2026M  = to_M(gtd_high_pct),
    gtd_p25_2026M        = to_M(gtd_pred_pct * exp(-Z_IQR * gtd_log_sd)),
    gtd_p75_2026M        = to_M(gtd_pred_pct * exp( Z_IQR * gtd_log_sd)),
    realized_value_2026M = to_M(realized_value_pct),
    realized_surplus_per_yr_2026M = to_M(realized_surplus_pct),
    realized_surplus_total_2026M  = to_M(realized_surplus_total_pct),
    current_value_2026M  = to_M(current_value_pct),
    current_low_2026M    = to_M(current_low_pct),
    current_high_2026M   = to_M(current_high_pct),
    current_p25_2026M    = to_M(current_value_pct * exp(-Z_IQR * price_log_sd)),
    current_p75_2026M    = to_M(current_value_pct * exp( Z_IQR * price_log_sd)),
    # for deals still running: is he worth his salary right now?
    current_surplus_2026M = if_else(contract_active_2026, current_value_2026M - apy_2026M, NA_real_)
  ) |>
  select(player, position, pos_group, signing_team, current_team, year_signed, years,
         contract_type, contract_class, status, contract_active_2026,
         apy, apy_pct, apy_2026M,
         market_value_2026M, market_p25_2026M, market_p75_2026M,
         fair_low_2026M, fair_high_2026M, price_surplus_2026M, price_verdict,
         gtd_2026M, gtd_market_2026M, gtd_p25_2026M, gtd_p75_2026M,
         gtd_fair_low_2026M, gtd_fair_high_2026M, gtd_verdict,
         seasons_elapsed, seasons_valued, realized_value_2026M,
         realized_surplus_per_yr_2026M, realized_surplus_total_2026M, realized_verdict,
         current_value_season, current_value_2026M, current_p25_2026M, current_p75_2026M,
         current_low_2026M, current_high_2026M,
         current_surplus_2026M,
         model_confidence, price_pred_pct, price_low_pct, price_high_pct, gtd_pct, gtd_pred_pct,
         realized_value_pct, gsis_id, otc_id) |>
  arrange(desc(apy_pct))

active <- filter(grades, contract_active_2026)

# Team view: how much surplus each team holds in its active contracts
team_view <- active |>
  group_by(team = current_team) |>
  summarise(
    active_contracts      = n(),
    graded_price          = sum(!is.na(market_value_2026M)),
    price_surplus_2026M   = sum(price_surplus_2026M, na.rm = TRUE),
    realized_surplus_per_yr_2026M = sum(realized_surplus_per_yr_2026M, na.rm = TRUE),
    bargains   = sum(realized_verdict == "Bargain",  na.rm = TRUE),
    overpaid   = sum(realized_verdict == "Overpaid", na.rm = TRUE),
    .groups = "drop") |>
  arrange(desc(realized_surplus_per_yr_2026M))

write_csv(grades,    "output/contract_grades.csv")
write_csv(active,    "output/active_contracts_2026.csv")
write_csv(team_view, "output/team_surplus_2026.csv")

cat("Graded contracts:", nrow(grades), "\n")
cat("  with price grade:   ", sum(!is.na(grades$market_value_2026M)), "\n")
cat("  with realized value:", sum(!is.na(grades$realized_value_pct)), "\n")
cat("  with current value: ", sum(!is.na(grades$current_value_2026M)), "\n")
cat("  active in 2026:     ", nrow(active), "\n")
