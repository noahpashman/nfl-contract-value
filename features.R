# =============================================================================
# features.R — shared by 03_market_models.R and 04_grade_contracts.R
# Position groups, feature engineering, and the model formula for each position.
# Keeping this in one file guarantees training and grading build features identically.
# =============================================================================

# -----------------------------------------------------------------------------
# Position groups
# -----------------------------------------------------------------------------
pos_group <- function(p) case_when(
  p %in% c("LT", "RT")        ~ "OT",
  p %in% c("LG", "RG", "C")   ~ "IOL",
  p %in% c("QB","RB","WR","TE","IDL","ED","LB","CB","S") ~ p,
  TRUE ~ NA_character_          # K, P, LS, FB: specialist pay is nearly flat; a K model
                                # did no better than the position average out-of-sample
)

# -----------------------------------------------------------------------------
# Feature engineering. `d` has columns ending in _prev1 (season before the deal)
# and _prev2 (two seasons before). Same function is reused later for realized
# value, so features are always built identically.
# -----------------------------------------------------------------------------
pg <- function(x, g) if_else(is.na(g) | g == 0, 0, replace_na(x, 0) / g)

build_features <- function(d) {
  d |>
    mutate(
      g1 = coalesce(games_prev1, snap_games_prev1),
      g2 = coalesce(games_prev2, snap_games_prev2),
      age       = age_prev1 + 1,
      games     = g1,
      extension = as.integer(replace_na(contract_type == "Extension", FALSE)),
      tackle    = as.integer(position %in% c("LT")),      # LT premium within OT
      center    = as.integer(position == "C"),
      # snap share (role)
      off_pct   = replace_na(offense_pct_avg_prev1, 0),
      def_pct   = replace_na(defense_pct_avg_prev1, 0),
      off_pct_prev2 = replace_na(offense_pct_avg_prev2, 0),
      def_pct_prev2 = replace_na(defense_pct_avg_prev2, 0),
      # QB: passing EPA per dropback, shrunk toward 0 with 100 phantom dropbacks
      # so a backup's 40-dropback hot streak isn't treated like a season
      db1       = replace_na(attempts_prev1, 0) + replace_na(sacks_suffered_prev1, 0),
      db2       = replace_na(attempts_prev2, 0) + replace_na(sacks_suffered_prev2, 0),
      qb_epa_db = replace_na(passing_epa_prev1, 0) / (db1 + 100),
      qb_epa_db_prev2 = replace_na(passing_epa_prev2, 0) / (db2 + 100),
      dropbacks_pg = pg(db1, g1),
      qb_rush_ypg  = pg(rushing_yards_prev1, g1),
      # skill positions
      rec_ypg      = pg(receiving_yards_prev1, g1),
      rec_ypg_prev2= pg(receiving_yards_prev2, g2),
      scrim_ypg    = pg(replace_na(rushing_yards_prev1, 0) + replace_na(receiving_yards_prev1, 0), g1),
      scrim_ypg_prev2 = pg(replace_na(rushing_yards_prev2, 0) + replace_na(receiving_yards_prev2, 0), g2),
      rb_target_share = replace_na(target_share_prev1, 0),
      # defense
      pressure_pg  = pg(replace_na(def_sacks_prev1, 0) + replace_na(def_qb_hits_prev1, 0), g1),
      pressure_pg_prev2 = pg(replace_na(def_sacks_prev2, 0) + replace_na(def_qb_hits_prev2, 0), g2),
      tfl_pg       = pg(def_tackles_for_loss_prev1, g1),
      tackles_pg   = pg(replace_na(def_tackles_solo_prev1, 0) + replace_na(def_tackle_assists_prev1, 0), g1),
      tackles_pg_prev2 = pg(replace_na(def_tackles_solo_prev2, 0) + replace_na(def_tackle_assists_prev2, 0), g2),
      pd_pg        = pg(def_pass_defended_prev1, g1),
      pd_pg_prev2  = pg(def_pass_defended_prev2, g2),
      int_pg       = pg(def_interceptions_prev1, g1),
      # kickers: FG% shrunk toward 84% with 10 phantom attempts
      fg_pct_adj   = (replace_na(fg_made_prev1, 0) + 8.4) / (replace_na(fg_att_prev1, 0) + 10),
      fg_pct_adj_prev2 = (replace_na(fg_made_prev2, 0) + 8.4) / (replace_na(fg_att_prev2, 0) + 10),
      fg_att_pg    = pg(fg_att_prev1, g1),
      # --- contract terms -------------------------------------------------
      log_years    = log(pmax(years, 1)),
      sfa          = as.integer(replace_na(contract_type == "SFA", FALSE)),  # street FA (signed after release / in-season)
      # --- PFR advanced stats (2018+; NA before) ---------------------------
      # rate stats are shrunk toward the league average with phantom attempts so
      # small samples don't produce extreme values
      prss_pg      = adv_pressures_prev1 / g1,
      prss_pg_prev2 = adv_pressures_prev2 / g2,
      cov_ypt      = (replace_na(adv_yds_allowed_prev1, 0) + 7 * 25) / (replace_na(adv_tgt_allowed_prev1, 0) + 25),
      cov_tgt_pg   = replace_na(adv_tgt_allowed_prev1, 0) / g1,
      mtkl_rate    = (replace_na(adv_missed_tkl_prev1, 0) + 1.2) /
                     (replace_na(adv_missed_tkl_prev1, 0) + replace_na(adv_combined_tkl_prev1, 0) + 12),
      yac_per_rec  = (replace_na(adv_rec_yac_prev1, 0) + 4.5 * 20) / (replace_na(receptions_prev1, 0) + 20),
      brk_tkl_pg   = replace_na(adv_broken_tkl_prev1, 0) / g1,
      bad_throw_pct = (replace_na(adv_bad_throws_prev1, 0) + 0.17 * 100) / (replace_na(adv_pass_att_prev1, 0) + 100),
      has_adv      = !is.na(adv_pressures_prev1) | !is.na(adv_rec_tgt_prev1) | !is.na(adv_pass_att_prev1)
    )
}

# One formula per position group. Every model also includes contract length
# (log_years) and a street-free-agent flag (sfa): in backtests these two cut the
# typical miss at every position (e.g. OT -29%, IOL -42%, S -30%).
# Each formula passed VIF < 5.
CONTRACT_TERMS <- "log_years + sfa"
with_terms <- function(f) update(f, as.formula(paste(". ~ . +", CONTRACT_TERMS)))

formulas <- map(list(
  QB  = log_apy ~ qb_epa_db + dropbacks_pg + qb_rush_ypg + qb_epa_db_prev2 + age + games + extension,
  RB  = log_apy ~ scrim_ypg + rb_target_share + scrim_ypg_prev2 + age + games + extension,
  WR  = log_apy ~ rec_ypg + rec_ypg_prev2 + age + games + extension,
  TE  = log_apy ~ rec_ypg + off_pct + rec_ypg_prev2 + age + games + extension,
  OT  = log_apy ~ off_pct + off_pct_prev2 + tackle + age + games + extension,
  IOL = log_apy ~ off_pct + off_pct_prev2 + center + age + games + extension,
  ED  = log_apy ~ pressure_pg + tfl_pg + def_pct + pressure_pg_prev2 + age + games + extension,
  IDL = log_apy ~ pressure_pg + tfl_pg + def_pct + pressure_pg_prev2 + age + games + extension,
  LB  = log_apy ~ tackles_pg + tfl_pg + def_pct + tackles_pg_prev2 + age + games + extension,
  CB  = log_apy ~ pd_pg + int_pg + def_pct + pd_pg_prev2 + age + games + extension,
  S   = log_apy ~ tackles_pg + pd_pg + int_pg + def_pct + pd_pg_prev2 + age + games + extension
), with_terms)

# Advanced-stat versions (PFR, 2018+). Used when the season before the deal has
# PFR data; otherwise the box-score version above is used. Only kept where they
# beat the box-score model on held-out deals:
#   CB : + yards allowed per target (shrunk)          -> typical miss -9%
#   IDL: true pressures replace sacks + QB hits         -> typical miss -4%
# Tested and rejected (made held-out predictions worse): QB bad-throw %, WR/TE YAC,
# RB broken tackles, ED pressures, LB/S coverage and missed-tackle rate.
formulas_adv <- list(
  CB  = update(formulas$CB, . ~ . + cov_ypt),
  IDL = update(formulas$IDL, . ~ . - pressure_pg + prss_pg)
)

# -----------------------------------------------------------------------------
# Fitting & prediction helpers (shared)
# -----------------------------------------------------------------------------
# Every continuous input is clamped to the 1st-99th percentile of the training
# data at prediction time, so one extreme or short season can't extrapolate the
# model past anything the market has actually paid for.
model_vars <- function(f) setdiff(all.vars(f), c("log_apy", "log_gtd"))

store_ranges <- function(df, f) {
  vars <- model_vars(f)
  map(set_names(vars), \(v) {
    x <- df[[v]]
    if (all(x %in% c(0, 1))) NULL else quantile(x, c(0.01, 0.99), na.rm = TRUE)
  }) |> compact()
}
clamp_inputs <- function(newdata, ranges) {
  for (v in names(ranges)) newdata[[v]] <- pmin(pmax(newdata[[v]], ranges[[v]][1]), ranges[[v]][2])
  newdata
}

# Part 2 of the hurdle: price model, fit on market deals >= the floor
# (also used for the guaranteed-money model, with log_gtd as the response)
#
# Heteroscedasticity: at positions where the error spread changes with the inputs
# (Breusch-Pagan p < 0.05 under OLS) the price model is fit by feasible weighted
# least squares: a second regression predicts each deal's error variance from
# the same inputs, and deals with noisier expected errors get less weight. In
# backtests this removed the heteroscedasticity at every listed position for a
# 0-2% accuracy cost. QB is excluded: WLS didn't fix it there and cost 6% accuracy,
# so QB stays OLS with HC3 robust standard errors.
WLS_POSITIONS <- c("WR", "IOL", "ED", "IDL", "CB", "S")

fit_pos <- function(df, f, wls = FALSE) {
  if (wls) {
    m0  <- lm(f, data = df)
    df$log_e2 <- log(resid(m0)^2)
    var_model <- lm(reformulate(model_vars(f), "log_e2"), data = df)
    df$wls_w  <- 1 / exp(fitted(var_model))
    mod <- lm(f, data = df, weights = wls_w)
    mod$smear <- sum(df$wls_w * exp(resid(mod))) / sum(df$wls_w)
  } else {
    mod <- lm(f, data = df)
    mod$smear <- mean(exp(resid(mod)))     # retransformation correction for log model
  }
  mod$wls    <- wls
  mod$ranges <- store_ranges(df, f)
  mod
}
predict_pct <- function(mod, newdata) {
  exp(predict(mod, newdata = clamp_inputs(newdata, mod$ranges))) * mod$smear
}

# Part 1 of the hurdle: probability a player's production earns a real deal
# (>= floor) rather than a minimum-tier one. Same inputs as the price model.
fit_hurdle <- function(df, f, floor_pct) {
  df$real_deal <- as.integer(df$apy_pct >= floor_pct)
  hf  <- reformulate(model_vars(f), response = "real_deal")
  mod <- glm(hf, data = df, family = binomial())
  mod$ranges <- store_ranges(df, f)
  mod
}
predict_hurdle <- function(mod, newdata) {
  predict(mod, newdata = clamp_inputs(newdata, mod$ranges), type = "response")
}

# Predict with the advanced model where it exists and the row has PFR data,
# otherwise the box-score model. `mods` = list(base = , adv = ) for one position.
predict_best <- function(mods, newdata) {
  p <- predict_pct(mods$base, newdata)
  if (!is.null(mods$adv)) {
    use <- newdata$has_adv %in% TRUE
    if (any(use)) {
      pa <- predict_pct(mods$adv, newdata[use, ])
      p[use] <- if_else(is.na(pa), p[use], pa)
    }
  }
  p
}
