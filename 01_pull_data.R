# =============================================================================
# NFL Contract Value Analyzer — Step 1: Pull & build the data
# =============================================================================
# Output (in data/):
#   contracts.csv       one row per contract, with rookie / market flags
#   player_seasons.csv  one row per player-season: production + snaps + age
#   model_data.csv      market, tag and tender contracts joined to the production
#                       from the 1-2 seasons BEFORE signing (market = training set)
#
# Data comes from nflverse release files (same data nflreadr's load_*() use):
#   contracts     = OverTheCap via nflverse  (nflreadr::load_contracts())
#   player stats  = regular-season totals    (nflreadr::load_player_stats(summary_level = "reg"))
#   snap counts   = PFR weekly snaps         (nflreadr::load_snap_counts())
#   players       = ID crosswalk + birthdays (nflreadr::load_players())
#   PFR advanced  = pressures, coverage allowed, missed tackles, YAC, drops,
#                   on-target % (2018+)   (nflreadr::load_pfr_advstats(summary_level = "season"))
# =============================================================================

library(tidyverse)

SEASONS <- 2012:2026          # snap counts start in 2012
dir.create("data", showWarnings = FALSE)

rel <- "https://github.com/nflverse/nflverse-data/releases/download"
load_rel <- function(tag, file) {
  tmp <- tempfile(fileext = ".rds")
  download.file(file.path(rel, tag, file), tmp, mode = "wb", quiet = TRUE)
  readRDS(tmp)
}

# -----------------------------------------------------------------------------
# 1. CONTRACTS
# -----------------------------------------------------------------------------
raw_contracts <- load_rel("contracts", "historical_contracts.rds")

# Player-level info (one row per OTC player)
player_info <- raw_contracts |>
  distinct(otc_id, .keep_all = TRUE) |>
  select(otc_id, gsis_id, player, position, college,
         draft_year, draft_round, draft_overall, draft_team)

# Salary cap by year, backed out of OTC's own apy / apy_cap_pct
cap_by_year <- raw_contracts |>
  filter(apy_cap_pct > 0.02, !is.na(year_signed)) |>
  mutate(implied_cap = apy / apy_cap_pct) |>
  group_by(year_signed) |>
  summarise(salary_cap = median(implied_cap), .groups = "drop")

# contract_history has every contract a player signed, with its TYPE
# (Drafted, UDFA, UFA, Extension, Franchise, ...). That's what lets us
# separate rookie-scale deals from deals negotiated on the open market.
contracts <- raw_contracts |>
  distinct(otc_id, .keep_all = TRUE) |>
  select(otc_id, contract_history) |>
  unnest(contract_history) |>
  rename(signing_team = team, years = yrs, total_value = total) |>
  left_join(player_info, by = "otc_id") |>
  left_join(cap_by_year, by = "year_signed") |>
  mutate(
    apy_cap_pct = apy / salary_cap,          # APY as share of that year's cap
    contract_class = case_when(
      contract_type %in% c("Drafted", "UDFA")             ~ "rookie",
      contract_type %in% c("UFA", "SFA", "Extension")     ~ "market",
      contract_type %in% c("Franchise", "Transition")     ~ "tag",
      contract_type %in% c("RFA", "ERFA")                 ~ "tender",
      contract_type == "Practice"                         ~ "practice_squad",
      TRUE                                                ~ "other"
    ),
    train_eligible = contract_class == "market"
  ) |>
  filter(!is.na(year_signed), apy > 0) |>
  # A traded contract shows up again under the new team with identical terms.
  # Keep the original signing (first row) so each contract counts once, but record
  # the team that holds it now (last row) as current_team.
  group_by(otc_id, year_signed, years, apy) |>
  mutate(current_team = last(signing_team)) |>
  ungroup() |>
  distinct(otc_id, year_signed, years, apy, .keep_all = TRUE) |>
  relocate(player, position, gsis_id, signing_team, current_team, year_signed, years,
           apy, apy_cap_pct, contract_type, contract_class, train_eligible)

# -----------------------------------------------------------------------------
# 2. PLAYER-SEASON PRODUCTION
# -----------------------------------------------------------------------------
stats <- map_dfr(SEASONS, \(s) load_rel("stats_player", paste0("stats_player_reg_", s, ".rds"))) |>
  filter(season_type == "REG") |>
  transmute(
    gsis_id = player_id, season, team = recent_team, games,
    # passing
    attempts, completions, passing_yards, passing_tds, passing_interceptions,
    sacks_suffered, passing_epa, passing_cpoe,
    # rushing
    carries, rushing_yards, rushing_tds, rushing_epa,
    # receiving
    targets, receptions, receiving_yards, receiving_tds, receiving_epa,
    receiving_air_yards, target_share, air_yards_share, wopr,
    # defense
    def_tackles_solo, def_tackle_assists, def_tackles_for_loss, def_sacks,
    def_qb_hits, def_interceptions, def_pass_defended, def_fumbles_forced,
    # kicking / punting
    fg_made, fg_att, pat_made, pat_att, pt_att,
    fantasy_points_ppr
  ) |>
  mutate(total_epa = rowSums(across(c(passing_epa, rushing_epa, receiving_epa)), na.rm = TRUE))

players <- load_rel("players", "players.rds") |>
  select(gsis_id, pfr_id, birth_date)

snaps <- map_dfr(SEASONS, \(s) {
  tryCatch(load_rel("snap_counts", paste0("snap_counts_", s, ".rds")), error = \(e) NULL)
}) |>
  filter(game_type == "REG") |>
  group_by(pfr_player_id, season) |>
  summarise(
    snap_games      = n(),
    offense_snaps   = sum(offense_snaps, na.rm = TRUE),
    defense_snaps   = sum(defense_snaps, na.rm = TRUE),
    st_snaps        = sum(st_snaps, na.rm = TRUE),
    offense_pct_avg = mean(offense_pct, na.rm = TRUE),
    defense_pct_avg = mean(defense_pct, na.rm = TRUE),
    .groups = "drop"
  ) |>
  inner_join(players |> filter(!is.na(pfr_id)) |> select(gsis_id, pfr_id),
             by = c("pfr_player_id" = "pfr_id")) |>
  select(-pfr_player_id)

# PFR advanced stats (2018+). Traded players have one row per team plus a combined
# "2TM"/"3TM" row; keep the row with the most games (the combined one).
pfr_season <- function(file) {
  load_rel("pfr_advstats", file) |>
    filter(!is.na(pfr_id)) |>
    group_by(pfr_id, season) |>
    slice_max(g, n = 1, with_ties = FALSE) |>
    ungroup()
}
adv_def <- pfr_season("advstats_season_def.rds") |>
  transmute(pfr_id, season,
            adv_pressures = prss, adv_hurries = hrry, adv_blitzes = bltz,
            adv_tgt_allowed = tgt, adv_cmp_allowed = cmp, adv_yds_allowed = yds,
            adv_td_allowed = td, adv_missed_tkl = m_tkl, adv_combined_tkl = comb)
adv_rec <- pfr_season("advstats_season_rec.rds") |>
  transmute(pfr_id, season, adv_rec_ybc = ybc, adv_rec_yac = yac,
            adv_broken_tkl = brk_tkl, adv_drops = drop, adv_rec_tgt = tgt)
adv_pass <- load_rel("pfr_advstats", "advstats_season_pass.rds") |>
  filter(!is.na(pfr_id)) |>
  group_by(pfr_id, season) |>
  summarise(adv_pass_att = sum(pass_attempts, na.rm = TRUE),
            adv_on_tgt = sum(on_tgt_throws, na.rm = TRUE),
            adv_bad_throws = sum(bad_throws, na.rm = TRUE),
            adv_times_pressured = sum(times_pressured, na.rm = TRUE), .groups = "drop")
adv <- adv_def |>
  full_join(adv_rec,  by = c("pfr_id", "season")) |>
  full_join(adv_pass, by = c("pfr_id", "season")) |>
  inner_join(players |> filter(!is.na(pfr_id)) |> distinct(pfr_id, .keep_all = TRUE) |> select(gsis_id, pfr_id),
             by = "pfr_id") |>
  select(-pfr_id) |>
  distinct(gsis_id, season, .keep_all = TRUE)

# Full outer join: OL have snaps but no stats; some backups have stats but no snaps
player_seasons <- full_join(stats, snaps, by = c("gsis_id", "season")) |>
  left_join(adv, by = c("gsis_id", "season")) |>
  left_join(players |> select(gsis_id, birth_date), by = "gsis_id") |>
  mutate(age = as.numeric(as.Date(paste0(season, "-09-01")) - as.Date(birth_date)) / 365.25) |>
  select(-birth_date) |>
  arrange(gsis_id, season)

# -----------------------------------------------------------------------------
# 3. MODEL DATA: market contracts + production from the seasons before signing
# -----------------------------------------------------------------------------
# A deal signed in year Y is priced off what the player did in Y-1 (and Y-2).
prod_cols <- setdiff(names(player_seasons), c("gsis_id", "season", "team"))

prev1 <- player_seasons |> select(-team) |>
  rename_with(\(x) paste0(x, "_prev1"), all_of(prod_cols)) |>
  mutate(year_signed = season + 1L) |> select(-season)
prev2 <- player_seasons |> select(-team) |>
  rename_with(\(x) paste0(x, "_prev2"), all_of(prod_cols)) |>
  mutate(year_signed = season + 2L) |> select(-season)

# market deals (training) plus franchise tags and RFA tenders (graded, not trained on)
model_data <- contracts |>
  filter(contract_class %in% c("market", "tag", "tender"), !is.na(gsis_id), year_signed >= 2013) |>
  left_join(prev1, by = c("gsis_id", "year_signed")) |>
  left_join(prev2, by = c("gsis_id", "year_signed")) |>
  mutate(has_prev_season = !is.na(games_prev1) | !is.na(offense_snaps_prev1) | !is.na(defense_snaps_prev1))

# -----------------------------------------------------------------------------
# 4. SAVE
# -----------------------------------------------------------------------------
write_csv(cap_by_year,    "data/salary_cap_by_year.csv")
write_csv(contracts,      "data/contracts.csv")
write_csv(player_seasons, "data/player_seasons.csv")
write_csv(model_data,     "data/model_data.csv")

cat("contracts:      ", nrow(contracts), "\n")
cat("player_seasons: ", nrow(player_seasons), "\n")
cat("model_data:     ", nrow(model_data), " (", sum(model_data$has_prev_season), "with prior-season production )\n")
