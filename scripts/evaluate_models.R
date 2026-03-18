library(dplyr)
library(readr)
library(tidyr)

box   <- read_csv("data/team_box_2026.csv",  show_col_types = FALSE)
sched <- read_csv("data/schedule_2026.csv",  show_col_types = FALSE)

games    <- box |> filter(season_type %in% c(2, 3))
MAX_DATE <- max(games$game_date)
CUTOFF   <- as.Date("2026-02-01")   # train on Nov–Jan, test on Feb–Mar

cat(sprintf("Train: %s – %s  |  Test: %s – %s\n",
            min(games$game_date), CUTOFF - 1, CUTOFF, MAX_DATE))

games_train <- games |> filter(game_date <  CUTOFF)
games_test  <- games |> filter(game_date >= CUTOFF)

cat(sprintf("Train games: %d  |  Test games: %d\n",
            nrow(games_train)/2, nrow(games_test)/2))

# ── Helper: build matchup rows from a games data frame ───────────────────────
make_matchups <- function(g) {
  home_g <- g |> filter(team_home_away=="home") |>
    select(game_id, home_team_id=team_id, home_won=team_winner) |>
    mutate(home_won=as.integer(home_won))
  away_g <- g |> filter(team_home_away=="away") |>
    select(game_id, away_team_id=team_id)
  home_g |> inner_join(away_g, by="game_id")
}

# ── Metrics ───────────────────────────────────────────────────────────────────
metrics <- function(actual, prob, label) {
  pred_class <- as.integer(prob > 0.5)
  acc        <- mean(pred_class == actual)
  brier      <- mean((prob - actual)^2)
  logloss    <- -mean(actual*log(pmax(prob,1e-9)) + (1-actual)*log(pmax(1-prob,1e-9)))
  cat(sprintf("  %-40s  Acc=%5.1f%%  Brier=%.4f  LogLoss=%.4f\n",
              label, acc*100, brier, logloss))
  list(acc=acc, brier=brier, logloss=logloss)
}

# ── MODEL 1: Raw stats (original baseline) ───────────────────────────────────
cat("\n=== MODEL 1: Raw stats (no SOS, no pace, no recency) ===\n")

ts1 <- games_train |>
  group_by(team_id) |>
  summarise(
    win_pct      = mean(team_winner, na.rm=TRUE),
    avg_margin   = mean(team_score - opponent_team_score, na.rm=TRUE),
    avg_fg_pct   = mean(field_goal_pct, na.rm=TRUE),
    avg_3pt_pct  = mean(three_point_field_goal_pct, na.rm=TRUE),
    avg_ft_pct   = mean(free_throw_pct, na.rm=TRUE),
    avg_off_reb  = mean(offensive_rebounds, na.rm=TRUE),
    avg_assists  = mean(assists, na.rm=TRUE),
    avg_turnovers= mean(total_turnovers, na.rm=TRUE),
    avg_blocks   = mean(blocks, na.rm=TRUE),
    .groups="drop"
  )

feats1 <- c("win_pct","avg_margin","avg_fg_pct","avg_3pt_pct","avg_ft_pct",
            "avg_off_reb","avg_assists","avg_turnovers","avg_blocks")

join_matchups1 <- function(matchups, ts) {
  matchups |>
    left_join(ts |> rename_with(~paste0("h_",.), -team_id),
              by=c("home_team_id"="team_id")) |>
    left_join(ts |> rename_with(~paste0("a_",.), -team_id),
              by=c("away_team_id"="team_id")) |>
    mutate(
      d_win_pct     = h_win_pct      - a_win_pct,
      d_margin      = h_avg_margin   - a_avg_margin,
      d_fg_pct      = h_avg_fg_pct   - a_avg_fg_pct,
      d_3pt_pct     = h_avg_3pt_pct  - a_avg_3pt_pct,
      d_ft_pct      = h_avg_ft_pct   - a_avg_ft_pct,
      d_off_reb     = h_avg_off_reb  - a_avg_off_reb,
      d_assists     = h_avg_assists  - a_avg_assists,
      d_turnovers   = h_avg_turnovers- a_avg_turnovers,
      d_blocks      = h_avg_blocks   - a_avg_blocks
    )
}

m1_train <- make_matchups(games_train) |> join_matchups1(ts1)
m1_test  <- make_matchups(games_test)  |> join_matchups1(ts1)

feats1d <- c("d_win_pct","d_margin","d_fg_pct","d_3pt_pct","d_ft_pct",
             "d_off_reb","d_assists","d_turnovers","d_blocks")
df1_tr <- m1_train |> select(home_won, all_of(feats1d)) |> na.omit()
df1_te <- m1_test  |> select(home_won, all_of(feats1d)) |> na.omit()

glm1 <- glm(as.formula(paste("home_won ~", paste(feats1d, collapse="+"))),
            data=df1_tr, family=binomial)

p1_train <- predict(glm1, df1_tr, type="response")
p1_test  <- predict(glm1, df1_te, type="response")

metrics(df1_tr$home_won, p1_train, "Model 1 — in-sample")
metrics(df1_te$home_won, p1_test,  "Model 1 — out-of-sample (Feb–Mar)")

# ── MODEL 2: SOS + Conference (v2) ───────────────────────────────────────────
cat("\n=== MODEL 2: + SOS + Conference strength ===\n")

# Conference data
team_conf <- bind_rows(
  sched |> filter(season_type==2) |> select(team_id=home_id, conf_id=home_conference_id),
  sched |> filter(season_type==2) |> select(team_id=away_id, conf_id=away_conference_id)
) |> filter(!is.na(conf_id), conf_id>0) |>
  count(team_id, conf_id) |>
  group_by(team_id) |> slice_max(n, n=1, with_ties=FALSE) |> ungroup() |>
  select(team_id, conf_id)

nc_games <- sched |>
  filter(season_type==2, is.na(groups_is_conference)|!groups_is_conference) |>
  filter(!is.na(home_score), !is.na(away_score)) |>
  select(home_id, away_id, home_score, away_score, home_winner) |>
  left_join(team_conf |> rename(home_conf=conf_id), by=c("home_id"="team_id")) |>
  left_join(team_conf |> rename(away_conf=conf_id), by=c("away_id"="team_id")) |>
  filter(!is.na(home_conf), !is.na(away_conf), home_conf != away_conf)

conf_str <- bind_rows(
  nc_games |> select(conf_id=home_conf, margin=home_score, opp=away_score),
  nc_games |> mutate(margin=away_score, opp=home_score) |> select(conf_id=away_conf, margin, opp)
) |> group_by(conf_id) |>
  summarise(conf_strength=as.numeric(scale(mean(margin-opp, na.rm=TRUE))[1]), .groups="drop") |>
  mutate(conf_strength = (conf_strength - mean(conf_strength)) / sd(conf_strength))

raw_wp <- games_train |>
  group_by(team_id) |> summarise(rwp=mean(team_winner,na.rm=TRUE), .groups="drop")

ts2 <- ts1 |>
  left_join(
    games_train |> select(team_id, opponent_team_id) |>
      left_join(raw_wp, by=c("opponent_team_id"="team_id")) |>
      group_by(team_id) |> summarise(sos=mean(rwp,na.rm=TRUE), .groups="drop"),
    by="team_id"
  ) |>
  left_join(team_conf, by="team_id") |>
  left_join(conf_str, by="conf_id") |>
  mutate(
    sos=coalesce(sos, 0.5),
    conf_strength=coalesce(conf_strength, 0),
    adj_margin = avg_margin + (sos - 0.5)*20 + conf_strength*1.5
  )

join_matchups2 <- function(matchups, ts) {
  matchups |>
    left_join(ts |> rename_with(~paste0("h_",.), -team_id),
              by=c("home_team_id"="team_id")) |>
    left_join(ts |> rename_with(~paste0("a_",.), -team_id),
              by=c("away_team_id"="team_id")) |>
    mutate(
      d_adj_margin  = h_adj_margin    - a_adj_margin,
      d_win_pct     = h_win_pct       - a_win_pct,
      d_fg_pct      = h_avg_fg_pct    - a_avg_fg_pct,
      d_3pt_pct     = h_avg_3pt_pct   - a_avg_3pt_pct,
      d_ft_pct      = h_avg_ft_pct    - a_avg_ft_pct,
      d_off_reb     = h_avg_off_reb   - a_avg_off_reb,
      d_assists     = h_avg_assists   - a_avg_assists,
      d_turnovers   = h_avg_turnovers - a_avg_turnovers,
      d_blocks      = h_avg_blocks    - a_avg_blocks,
      d_sos         = h_sos           - a_sos,
      d_conf        = h_conf_strength - a_conf_strength
    )
}

feats2d <- c("d_adj_margin","d_win_pct","d_fg_pct","d_3pt_pct","d_ft_pct",
             "d_off_reb","d_assists","d_turnovers","d_blocks","d_sos","d_conf")

m2_train <- make_matchups(games_train) |> join_matchups2(ts2)
m2_test  <- make_matchups(games_test)  |> join_matchups2(ts2)
df2_tr   <- m2_train |> select(home_won, all_of(feats2d)) |> na.omit()
df2_te   <- m2_test  |> select(home_won, all_of(feats2d)) |> na.omit()

glm2 <- glm(as.formula(paste("home_won ~", paste(feats2d, collapse="+"))),
            data=df2_tr, family=binomial)
metrics(df2_tr$home_won, predict(glm2, df2_tr, type="response"), "Model 2 — in-sample")
metrics(df2_te$home_won, predict(glm2, df2_te, type="response"), "Model 2 — out-of-sample (Feb–Mar)")

# ── MODEL 3: Massey + Pace + Recency (current best) ──────────────────────────
cat("\n=== MODEL 3: + Massey ratings + Pace normalization + Recency weighting ===\n")

games_train_r <- games_train |>
  mutate(
    days_ago   = as.numeric(MAX_DATE - game_date),
    rec_weight = exp(-log(2)/60 * days_ago),
    poss       = pmax(field_goals_attempted - offensive_rebounds +
                        total_turnovers + 0.44*free_throws_attempted, 1),
    off_rtg    = team_score / poss * 100,
    def_rtg    = opponent_team_score / poss * 100,
    net_rtg    = off_rtg - def_rtg,
    ast_p100   = assists / poss * 100,
    orb_p100   = offensive_rebounds / poss * 100,
    to_p100    = total_turnovers / poss * 100,
    stl_p100   = steals / poss * 100,
    blk_p100   = blocks / poss * 100
  )

gp_tr <- games_train_r |> filter(team_home_away=="home") |>
  select(game_id, rec_weight, home_id=team_id, away_id=opponent_team_id, home_net_rtg=net_rtg) |>
  left_join(games_train_r |> filter(team_home_away=="away") |>
              select(game_id, away_net_rtg=net_rtg), by="game_id") |>
  mutate(pace_margin = home_net_rtg - away_net_rtg) |>
  filter(!is.na(pace_margin))

# Massey on training data
all_ids_tr <- sort(unique(c(gp_tr$home_id, gp_tr$away_id)))
n_tr <- length(all_ids_tr)
idx_tr <- setNames(seq_len(n_tr), as.character(all_ids_tr))
M3 <- matrix(0, n_tr, n_tr); p3 <- numeric(n_tr)
for (r in seq_len(nrow(gp_tr))) {
  i <- idx_tr[as.character(gp_tr$home_id[r])]
  j <- idx_tr[as.character(gp_tr$away_id[r])]
  w <- gp_tr$rec_weight[r]; m <- gp_tr$pace_margin[r]
  M3[i,i] <- M3[i,i]+w; M3[j,j] <- M3[j,j]+w
  M3[i,j] <- M3[i,j]-w; M3[j,i] <- M3[j,i]-w
  p3[i] <- p3[i]+w*m;    p3[j] <- p3[j]-w*m
}
M3[n_tr,] <- 1; p3[n_tr] <- 0
ratings3 <- tibble(team_id=all_ids_tr,
                   iter_rating=tryCatch(solve(M3,p3), error=function(e) rep(0,n_tr)))

ts3 <- games_train_r |>
  group_by(team_id) |>
  summarise(
    win_pct     = weighted.mean(as.numeric(team_winner), rec_weight, na.rm=TRUE),
    avg_off_rtg = weighted.mean(off_rtg,  rec_weight, na.rm=TRUE),
    avg_def_rtg = weighted.mean(def_rtg,  rec_weight, na.rm=TRUE),
    avg_fg_pct  = weighted.mean(field_goal_pct, rec_weight, na.rm=TRUE),
    avg_3pt_pct = weighted.mean(three_point_field_goal_pct, rec_weight, na.rm=TRUE),
    avg_ft_pct  = weighted.mean(free_throw_pct, rec_weight, na.rm=TRUE),
    avg_3pt_rate= weighted.mean(three_point_field_goals_attempted /
                                  pmax(field_goals_attempted,1), rec_weight, na.rm=TRUE),
    avg_orb_p100= weighted.mean(orb_p100, rec_weight, na.rm=TRUE),
    avg_to_p100 = weighted.mean(to_p100,  rec_weight, na.rm=TRUE),
    avg_ast_p100= weighted.mean(ast_p100, rec_weight, na.rm=TRUE),
    avg_stl_p100= weighted.mean(stl_p100, rec_weight, na.rm=TRUE),
    avg_blk_p100= weighted.mean(blk_p100, rec_weight, na.rm=TRUE),
    .groups="drop"
  ) |>
  left_join(ratings3, by="team_id") |>
  left_join(team_conf, by="team_id") |>
  left_join(conf_str |> select(conf_id, conf_strength), by="conf_id") |>
  mutate(iter_rating=coalesce(iter_rating,0), conf_strength=coalesce(conf_strength,0))

make_diff3 <- function(f1, f2) data.frame(
  d_iter_rating= f1$iter_rating   - f2$iter_rating,
  d_win_pct    = f1$win_pct       - f2$win_pct,
  d_off_rtg    = f1$avg_off_rtg   - f2$avg_off_rtg,
  d_def_rtg    = f1$avg_def_rtg   - f2$avg_def_rtg,
  d_fg_pct     = f1$avg_fg_pct    - f2$avg_fg_pct,
  d_3pt_pct    = f1$avg_3pt_pct   - f2$avg_3pt_pct,
  d_ft_pct     = f1$avg_ft_pct    - f2$avg_ft_pct,
  d_3pt_rate   = f1$avg_3pt_rate  - f2$avg_3pt_rate,
  d_orb_p100   = f1$avg_orb_p100  - f2$avg_orb_p100,
  d_to_p100    = f1$avg_to_p100   - f2$avg_to_p100,
  d_ast_p100   = f1$avg_ast_p100  - f2$avg_ast_p100,
  d_stl_p100   = f1$avg_stl_p100  - f2$avg_stl_p100,
  d_blk_p100   = f1$avg_blk_p100  - f2$avg_blk_p100,
  d_conf       = f1$conf_strength - f2$conf_strength
)

join_matchups3 <- function(matchups, ts) {
  ts_df <- as.data.frame(ts); rownames(ts_df) <- ts_df$team_id
  matchups |> rowwise() |> mutate(
    f1 = list(ts_df[as.character(home_team_id), , drop=FALSE]),
    f2 = list(ts_df[as.character(away_team_id), , drop=FALSE])
  ) |> ungroup() |>
    filter(sapply(f1, nrow)>0, sapply(f2, nrow)>0) |>
    mutate(diffs = mapply(function(a,b) make_diff3(a,b),
                          f1, f2, SIMPLIFY=FALSE)) |>
    tidyr::unnest_wider(diffs) |>
    select(-f1, -f2)
}

feats3d <- c("d_iter_rating","d_win_pct","d_off_rtg","d_def_rtg","d_fg_pct",
             "d_3pt_pct","d_ft_pct","d_3pt_rate","d_orb_p100","d_to_p100",
             "d_ast_p100","d_stl_p100","d_blk_p100","d_conf")

m3_train <- join_matchups3(make_matchups(games_train), ts3)
m3_test  <- join_matchups3(make_matchups(games_test),  ts3)
df3_tr <- m3_train |> select(home_won, all_of(feats3d)) |> na.omit()
df3_te <- m3_test  |> select(home_won, all_of(feats3d)) |> na.omit()

glm3 <- glm(as.formula(paste("home_won ~", paste(feats3d, collapse="+"))),
            data=df3_tr, family=binomial)
metrics(df3_tr$home_won, predict(glm3, df3_tr, type="response"), "Model 3 — in-sample")
metrics(df3_te$home_won, predict(glm3, df3_te, type="response"), "Model 3 — out-of-sample (Feb–Mar)")

# ── Baseline: always predict home team wins ───────────────────────────────────
cat("\n=== Baseline comparisons ===\n")
test_actual <- df1_te$home_won   # same rows across all models
metrics(test_actual, rep(mean(df1_tr$home_won), length(test_actual)), "Baseline: always predict home win")
metrics(test_actual, rep(0.5, length(test_actual)),                   "Baseline: always predict 50/50")

# ── Summary table ─────────────────────────────────────────────────────────────
cat("\n=== SUMMARY ===\n")
cat(sprintf("%-45s  %s  %s\n", "Model", "In-sample", "Out-of-sample"))
cat(strrep("-", 65), "\n")

compare <- function(label, glm, df_tr, df_te) {
  in_acc  <- mean((predict(glm, df_tr, type="response") > 0.5) == df_tr$home_won)
  out_acc <- mean((predict(glm, df_te, type="response") > 0.5) == df_te$home_won)
  cat(sprintf("%-45s  %5.1f%%    %5.1f%%\n", label, in_acc*100, out_acc*100))
}
compare("Model 1: Raw stats", glm1, df1_tr, df1_te)
compare("Model 2: + SOS + Conference", glm2, df2_tr, df2_te)
compare("Model 3: + Massey + Pace + Recency", glm3, df3_tr, df3_te)
