library(dplyr)
library(tidyr)
library(readr)

box   <- read_csv("data/team_box_2026.csv",  show_col_types = FALSE)
sched <- read_csv("data/schedule_2026.csv",  show_col_types = FALSE)

games <- box |> filter(season_type %in% c(2, 3))
MAX_DATE <- max(games$game_date)

# ─────────────────────────────────────────────────────────────────────────────
# 1. RECENCY WEIGHTS
#    Half-life = 60 days → games from 60 days ago get 50% weight
# ─────────────────────────────────────────────────────────────────────────────
HALF_LIFE <- 60
games <- games |>
  mutate(days_ago    = as.numeric(MAX_DATE - game_date),
         rec_weight  = exp(-log(2) / HALF_LIFE * days_ago))

cat(sprintf("Date range: %s to %s  |  Weight range: %.2f–1.00\n",
            min(games$game_date), max(games$game_date),
            min(games$rec_weight)))

# ─────────────────────────────────────────────────────────────────────────────
# 2. PACE / POSSESSION NORMALIZATION
#    Standard formula: poss ≈ FGA - ORB + TOV + 0.44 × FTA
#    Compute per-100-possession offensive / defensive efficiency
# ─────────────────────────────────────────────────────────────────────────────
games <- games |>
  mutate(
    poss = field_goals_attempted - offensive_rebounds + total_turnovers +
           0.44 * free_throws_attempted,
    poss = pmax(poss, 1),          # guard against zero/negative
    off_rtg   = team_score          / poss * 100,   # pts per 100 poss (offense)
    def_rtg   = opponent_team_score / poss * 100,   # pts allowed per 100 poss (defense)
    net_rtg   = off_rtg - def_rtg,
    # Pace-normalized counting stats (per 100 possessions)
    ast_p100  = assists          / poss * 100,
    orb_p100  = offensive_rebounds / poss * 100,
    to_p100   = total_turnovers  / poss * 100,
    stl_p100  = steals           / poss * 100,
    blk_p100  = blocks           / poss * 100,
    reb_p100  = total_rebounds   / poss * 100,
    # Shooting rates are already percentages — keep as-is
    fg_pct    = field_goal_pct,
    three_pct = three_point_field_goal_pct,
    ft_pct    = free_throw_pct,
    three_rate= three_point_field_goals_attempted /
                pmax(field_goals_attempted, 1)     # 3PA/FGA
  )

# ─────────────────────────────────────────────────────────────────────────────
# 3. CONFERENCE STRENGTH (inter-conference non-conference games)
# ─────────────────────────────────────────────────────────────────────────────
team_conf <- bind_rows(
  sched |> filter(season_type==2) |> select(team_id=home_id, conf_id=home_conference_id),
  sched |> filter(season_type==2) |> select(team_id=away_id, conf_id=away_conference_id)
) |>
  filter(!is.na(conf_id), conf_id > 0) |>
  count(team_id, conf_id) |>
  group_by(team_id) |> slice_max(n, n=1, with_ties=FALSE) |> ungroup() |>
  select(team_id, conf_id)

conf_names <- bind_rows(
  sched |> filter(season_type==2, groups_is_conference==TRUE) |>
    select(conf_id=home_conference_id, conf_name=groups_name),
  sched |> filter(season_type==2, groups_is_conference==TRUE) |>
    select(conf_id=away_conference_id, conf_name=groups_name)
) |> distinct() |> filter(!is.na(conf_id))

nc_games <- sched |>
  filter(season_type==2, is.na(groups_is_conference) | !groups_is_conference) |>
  filter(!is.na(home_score), !is.na(away_score)) |>
  select(home_id, away_id, home_score, away_score, home_winner) |>
  left_join(team_conf |> rename(home_conf=conf_id), by=c("home_id"="team_id")) |>
  left_join(team_conf |> rename(away_conf=conf_id), by=c("away_id"="team_id")) |>
  filter(!is.na(home_conf), !is.na(away_conf), home_conf != away_conf)

conf_strength <- bind_rows(
  nc_games |> select(conf_id=home_conf, margin=home_score, opp=away_score, won=home_winner),
  nc_games |> mutate(won=!home_winner, margin=away_score, opp=home_score) |>
    select(conf_id=away_conf, margin, opp, won)
) |>
  group_by(conf_id) |>
  summarise(conf_nc_margin  = mean(margin - opp, na.rm=TRUE),
            conf_nc_win_pct = mean(won, na.rm=TRUE), .groups="drop") |>
  mutate(conf_strength = as.numeric(scale(conf_nc_margin)))

cat("\nConference strength rankings:\n")
conf_strength |>
  left_join(conf_names |> distinct(conf_id, conf_name), by="conf_id") |>
  arrange(desc(conf_strength)) |>
  select(conf_name, conf_nc_win_pct, conf_nc_margin, conf_strength) |>
  mutate(across(where(is.numeric), ~round(., 2))) |>
  print(n=10)

# ─────────────────────────────────────────────────────────────────────────────
# 4. ITERATIVE SOS-ADJUSTED RATINGS
#    Start with recency-weighted pace-normalized net_rtg.
#    Each iteration: adj_margin = actual_margin - (quality[home] - quality[away])
#    New quality = weighted mean of adj_margins per team.
#    Repeat 10× until convergence.
# ─────────────────────────────────────────────────────────────────────────────

# One row per game (home perspective)
game_pairs <- games |>
  filter(team_home_away == "home") |>
  select(game_id, game_date, rec_weight,
         home_id = team_id, away_id = opponent_team_id,
         home_net_rtg = net_rtg,
         home_margin  = team_score)

game_pairs <- game_pairs |>
  left_join(
    games |> filter(team_home_away == "away") |>
      select(game_id, away_net_rtg = net_rtg, away_margin = team_score),
    by = "game_id"
  ) |>
  mutate(
    pace_margin = home_net_rtg - away_net_rtg   # pace-adjusted margin (home perspective)
  ) |>
  filter(!is.na(pace_margin))

# Initial quality = recency-weighted pace margin per team
init_home <- game_pairs |>
  group_by(team_id = home_id) |>
  summarise(q = weighted.mean(pace_margin, rec_weight), .groups="drop")
init_away <- game_pairs |>
  group_by(team_id = away_id) |>
  summarise(q = weighted.mean(-pace_margin, rec_weight), .groups="drop")

quality <- bind_rows(init_home, init_away) |>
  group_by(team_id) |>
  summarise(q = mean(q), .groups="drop")

# ── Massey Rating System ──────────────────────────────────────────────────────
# Solves the weighted least-squares system:  M * r = p
#   M[i,i] = sum of recency weights for team i's games
#   M[i,j] = -sum of recency weights for games between i and j
#   p[i]   = recency-weighted sum of pace-adjusted margins for team i
# Constraint: replace last row/element with sum(r)=0 (ratings sum to zero).
# Result: globally consistent ratings accounting for full SOS chain.
cat("\nBuilding Massey rating matrix...\n")

all_team_ids <- sort(unique(c(game_pairs$home_id, game_pairs$away_id)))
n_teams      <- length(all_team_ids)
idx          <- setNames(seq_len(n_teams), as.character(all_team_ids))

M <- matrix(0, n_teams, n_teams)
p <- numeric(n_teams)

for (r in seq_len(nrow(game_pairs))) {
  i <- idx[as.character(game_pairs$home_id[r])]
  j <- idx[as.character(game_pairs$away_id[r])]
  w <- game_pairs$rec_weight[r]
  m <- game_pairs$pace_margin[r]

  M[i, i] <- M[i, i] + w
  M[j, j] <- M[j, j] + w
  M[i, j] <- M[i, j] - w
  M[j, i] <- M[j, i] - w
  p[i] <- p[i] + w * m
  p[j] <- p[j] - w * m
}

# Apply sum(r)=0 constraint: replace last row
M[n_teams, ] <- 1
p[n_teams]   <- 0

ratings_vec <- solve(M, p)

quality <- tibble(
  team_id     = all_team_ids,
  iter_rating = ratings_vec
)
cat(sprintf("Massey ratings solved for %d teams.\n", n_teams))

# ─────────────────────────────────────────────────────────────────────────────
# 5. TEAM-LEVEL AGGREGATED STATS (recency-weighted, pace-normalized)
# ─────────────────────────────────────────────────────────────────────────────
team_stats <- games |>
  group_by(team_id, team_display_name) |>
  summarise(
    games_played  = n(),
    wins          = sum(team_winner, na.rm=TRUE),
    losses        = games_played - wins,
    win_pct       = weighted.mean(as.numeric(team_winner), rec_weight, na.rm=TRUE),
    # Pace-normalized efficiency
    avg_off_rtg   = weighted.mean(off_rtg,   rec_weight, na.rm=TRUE),
    avg_def_rtg   = weighted.mean(def_rtg,   rec_weight, na.rm=TRUE),
    avg_net_rtg   = weighted.mean(net_rtg,   rec_weight, na.rm=TRUE),
    avg_poss      = weighted.mean(poss,      rec_weight, na.rm=TRUE),
    # Per-100-possession stats
    avg_ast_p100  = weighted.mean(ast_p100,  rec_weight, na.rm=TRUE),
    avg_orb_p100  = weighted.mean(orb_p100,  rec_weight, na.rm=TRUE),
    avg_to_p100   = weighted.mean(to_p100,   rec_weight, na.rm=TRUE),
    avg_stl_p100  = weighted.mean(stl_p100,  rec_weight, na.rm=TRUE),
    avg_blk_p100  = weighted.mean(blk_p100,  rec_weight, na.rm=TRUE),
    avg_reb_p100  = weighted.mean(reb_p100,  rec_weight, na.rm=TRUE),
    # Shooting
    avg_fg_pct    = weighted.mean(fg_pct,    rec_weight, na.rm=TRUE),
    avg_3pt_pct   = weighted.mean(three_pct, rec_weight, na.rm=TRUE),
    avg_ft_pct    = weighted.mean(ft_pct,    rec_weight, na.rm=TRUE),
    avg_3pt_rate  = weighted.mean(three_rate,rec_weight, na.rm=TRUE),
    .groups = "drop"
  ) |>
  left_join(quality, by="team_id") |>
  left_join(team_conf |> left_join(conf_names |> distinct(conf_id, conf_name), by="conf_id"),
            by="team_id") |>
  left_join(conf_strength |> select(conf_id, conf_strength, conf_nc_margin), by="conf_id") |>
  mutate(
    iter_rating   = coalesce(iter_rating,  0),
    conf_strength = coalesce(conf_strength, 0)
  )

write_csv(team_stats, "data/team_stats_2026.csv")
cat("Team stats saved:", nrow(team_stats), "teams\n")

# Top 20 by iterative rating
cat("\nTop 20 teams by iterative SOS-adjusted rating:\n")
team_stats |>
  filter(!is.na(conf_name)) |>
  arrange(desc(iter_rating)) |>
  select(team_display_name, conf_name, wins, losses, win_pct, avg_net_rtg, iter_rating) |>
  mutate(across(where(is.numeric), ~round(., 2))) |>
  head(20) |> print()

# ─────────────────────────────────────────────────────────────────────────────
# 6. MATCHUP TRAINING SET
# ─────────────────────────────────────────────────────────────────────────────
home_g <- games |>
  filter(team_home_away=="home") |>
  select(game_id, home_team_id=team_id, home_won=team_winner) |>
  mutate(home_won=as.integer(home_won))
away_g <- games |>
  filter(team_home_away=="away") |>
  select(game_id, away_team_id=team_id)

ts <- team_stats |>
  select(team_id, win_pct, iter_rating, avg_off_rtg, avg_def_rtg, avg_net_rtg,
         avg_fg_pct, avg_3pt_pct, avg_ft_pct, avg_3pt_rate,
         avg_orb_p100, avg_to_p100, avg_ast_p100, avg_stl_p100, avg_blk_p100,
         conf_strength)

matchups <- home_g |>
  inner_join(away_g, by="game_id") |>
  left_join(ts |> rename_with(~paste0("h_",.), -team_id), by=c("home_team_id"="team_id")) |>
  left_join(ts |> rename_with(~paste0("a_",.), -team_id), by=c("away_team_id"="team_id")) |>
  mutate(
    d_iter_rating = h_iter_rating  - a_iter_rating,
    d_win_pct     = h_win_pct      - a_win_pct,
    d_off_rtg     = h_avg_off_rtg  - a_avg_off_rtg,
    d_def_rtg     = h_avg_def_rtg  - a_avg_def_rtg,   # lower = better defense
    d_net_rtg     = h_avg_net_rtg  - a_avg_net_rtg,
    d_fg_pct      = h_avg_fg_pct   - a_avg_fg_pct,
    d_3pt_pct     = h_avg_3pt_pct  - a_avg_3pt_pct,
    d_ft_pct      = h_avg_ft_pct   - a_avg_ft_pct,
    d_3pt_rate    = h_avg_3pt_rate - a_avg_3pt_rate,
    d_orb_p100    = h_avg_orb_p100 - a_avg_orb_p100,
    d_to_p100     = h_avg_to_p100  - a_avg_to_p100,
    d_ast_p100    = h_avg_ast_p100 - a_avg_ast_p100,
    d_stl_p100    = h_avg_stl_p100 - a_avg_stl_p100,
    d_blk_p100    = h_avg_blk_p100 - a_avg_blk_p100,
    d_conf        = h_conf_strength - a_conf_strength
  ) |>
  filter(!is.na(d_iter_rating))

write_csv(matchups, "data/matchups_2026.csv")
cat("Matchup rows:", nrow(matchups), "\n")
