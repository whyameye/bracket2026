library(dplyr)
library(readr)

model      <- readRDS("data/logit_model.rds")
team_stats <- read_csv("data/team_stats_2026.csv", show_col_types = FALSE)

feats <- team_stats |>
  select(team_id, win_pct, iter_rating,
         avg_off_rtg, avg_def_rtg,
         avg_fg_pct, avg_3pt_pct, avg_ft_pct, avg_3pt_rate,
         avg_orb_p100, avg_to_p100, avg_ast_p100,
         avg_stl_p100, avg_blk_p100,
         conf_strength) |>
  as.data.frame()
rownames(feats) <- feats$team_id

make_diff <- function(f1, f2) {
  data.frame(
    d_iter_rating = f1$iter_rating   - f2$iter_rating,
    d_win_pct     = f1$win_pct       - f2$win_pct,
    d_off_rtg     = f1$avg_off_rtg   - f2$avg_off_rtg,
    d_def_rtg     = f1$avg_def_rtg   - f2$avg_def_rtg,
    d_fg_pct      = f1$avg_fg_pct    - f2$avg_fg_pct,
    d_3pt_pct     = f1$avg_3pt_pct   - f2$avg_3pt_pct,
    d_ft_pct      = f1$avg_ft_pct    - f2$avg_ft_pct,
    d_3pt_rate    = f1$avg_3pt_rate  - f2$avg_3pt_rate,
    d_orb_p100    = f1$avg_orb_p100  - f2$avg_orb_p100,
    d_to_p100     = f1$avg_to_p100   - f2$avg_to_p100,
    d_ast_p100    = f1$avg_ast_p100  - f2$avg_ast_p100,
    d_stl_p100    = f1$avg_stl_p100  - f2$avg_stl_p100,
    d_blk_p100    = f1$avg_blk_p100  - f2$avg_blk_p100,
    d_conf        = f1$conf_strength - f2$conf_strength
  )
}

win_prob <- function(id1, id2) {
  f1 <- feats[as.character(id1), , drop=FALSE]
  f2 <- feats[as.character(id2), , drop=FALSE]
  p_fwd <- predict(model, make_diff(f1, f2), type="response")
  p_rev <- 1 - predict(model, make_diff(f2, f1), type="response")
  (p_fwd + p_rev) / 2
}

# Returns winner deterministically (higher prob)
pick <- function(id1, id2) {
  p <- win_prob(id1, id2)
  if (p >= 0.5) id1 else id2
}

team_name <- function(id) {
  r <- team_stats[team_stats$team_id == id, "team_display_name", drop=TRUE]
  if (length(r) == 0) return(paste("ID", id))
  r[1]
}

# ── First Four (deterministic) ────────────────────────────────────────────────
first_four_games <- list(
  list(seed=11, t1=152,  t2=251,   slot="BYU"),       # NC State vs Texas
  list(seed=16, t1=47,   t2=2378,  slot="Michigan"),   # Howard vs UMBC
  list(seed=11, t1=2567, t2=193,   slot="Tennessee"),  # SMU vs Miami OH
  list(seed=16, t1=2329, t2=2504,  slot="Florida")     # Lehigh vs Prairie View
)

cat("=== FIRST FOUR (deterministic) ===\n")
ff <- list()
for (g in first_four_games) {
  w <- pick(g$t1, g$t2)
  p <- win_prob(g$t1, g$t2)
  fav_pct <- if (w == g$t1) round(p*100) else round((1-p)*100)
  cat(sprintf("  Seed %2d: %-28s (%d%% fav) → plays %s\n",
              g$seed, team_name(w), fav_pct, g$slot))
  ff[[g$slot]] <- w
}

# ── Bracket ───────────────────────────────────────────────────────────────────
regions <- list(
  East = rbind(
    c(150,  2561,              1, 16),
    c(194,  2628,              8,  9),
    c(2599, 2460,              5, 12),
    c(2305, 2856,              4, 13),
    c(97,   58,                6, 11),
    c(127,  2449,              3, 14),
    c(26,   2116,              7, 10),
    c(41,   231,               2, 15)
  ),
  South = rbind(
    c(57,   ff[["Florida"]],   1, 16),
    c(228,  2294,              8,  9),
    c(238,  2377,              5, 12),
    c(158,  2653,              4, 13),
    c(153,  2670,              6, 11),
    c(356,  219,               3, 14),
    c(2608, 245,               7, 10),
    c(248,  70,                2, 15)
  ),
  West = rbind(
    c(12,   112358,            1, 16),
    c(222,  328,               8,  9),
    c(275,  2272,              5, 12),
    c(8,    62,                4, 13),
    c(252,  ff[["BYU"]],       6, 11),
    c(2250, 338,               3, 14),
    c(2390, 142,               7, 10),
    c(2509, 2511,              2, 15)
  ),
  Midwest = rbind(
    c(130,  ff[["Michigan"]],  1, 16),
    c(61,   139,               8,  9),
    c(2641, 2006,              5, 12),
    c(333,  2275,              4, 13),
    c(2633, ff[["Tennessee"]], 6, 11),
    c(258,  2750,              3, 14),
    c(96,   2541,              7, 10),
    c(66,   2634,              2, 15)
  )
)

sim_region_det <- function(g) {
  w64 <- sapply(1:8, function(k) pick(g[k,1], g[k,2]))
  w32 <- c(pick(w64[1],w64[2]), pick(w64[3],w64[4]),
           pick(w64[5],w64[6]), pick(w64[7],w64[8]))
  w16 <- c(pick(w32[1],w32[2]), pick(w32[3],w32[4]))
  e8  <- pick(w16[1], w16[2])
  list(r64=w64, r32=w32, s16=w16, e8=e8)
}

cat("\n=== MODEL BRACKET PICKS (deterministic — always pick favorite) ===\n\n")

all_picks <- list()
for (rn in names(regions)) {
  res <- sim_region_det(regions[[rn]])
  all_picks[[rn]] <- res
  g <- regions[[rn]]

  cat(sprintf("── %s Region ──────────────────────────────\n", rn))
  cat("R64:\n")
  for (k in 1:8) {
    w <- res$r64[k]; lo <- if (w == g[k,1]) g[k,2] else g[k,1]
    p <- win_prob(g[k,1], g[k,2])
    wp <- if (w == g[k,1]) round(p*100) else round((1-p)*100)
    cat(sprintf("  (%d) %-28s def (%d) %-28s [%d%%]\n",
                g[k,3], team_name(w), g[k,4], team_name(lo), wp))
  }
  cat("R32:\n")
  for (k in 1:4) {
    w <- res$r32[k]; lo <- if (w == res$r64[2*k-1]) res$r64[2*k] else res$r64[2*k-1]
    p <- win_prob(res$r64[2*k-1], res$r64[2*k])
    wp <- if (w == res$r64[2*k-1]) round(p*100) else round((1-p)*100)
    cat(sprintf("  %-28s def %-28s [%d%%]\n", team_name(w), team_name(lo), wp))
  }
  cat("S16:\n")
  for (k in 1:2) {
    w <- res$s16[k]; lo <- if (w == res$r32[2*k-1]) res$r32[2*k] else res$r32[2*k-1]
    p <- win_prob(res$r32[2*k-1], res$r32[2*k])
    wp <- if (w == res$r32[2*k-1]) round(p*100) else round((1-p)*100)
    cat(sprintf("  %-28s def %-28s [%d%%]\n", team_name(w), team_name(lo), wp))
  }
  cat(sprintf("E8:  %-28s (def %-28s)\n\n",
              team_name(res$e8), team_name(if (res$e8==res$s16[1]) res$s16[2] else res$s16[1])))
}

# Final Four
ff1 <- pick(all_picks[["East"]]$e8,    all_picks[["South"]]$e8)
ff2 <- pick(all_picks[["Midwest"]]$e8, all_picks[["West"]]$e8)
champ <- pick(ff1, ff2)

cat("── Final Four ─────────────────────────────\n")
cat(sprintf("  East/South:    %-28s def %-28s\n",
            team_name(ff1),
            team_name(if (ff1==all_picks$East$e8) all_picks$South$e8 else all_picks$East$e8)))
cat(sprintf("  Midwest/West:  %-28s def %-28s\n",
            team_name(ff2),
            team_name(if (ff2==all_picks$Midwest$e8) all_picks$West$e8 else all_picks$Midwest$e8)))
cat(sprintf("\n── CHAMPION: %s ──\n", team_name(champ)))

# Save picks as CSV for PDF generation
picks_rows <- list()

for (rn in names(regions)) {
  res <- all_picks[[rn]]
  g <- regions[[rn]]
  for (k in 1:8) picks_rows[[length(picks_rows)+1]] <-
    data.frame(region=rn, round="R64", game=k, winner_id=res$r64[k],
               winner=team_name(res$r64[k]), stringsAsFactors=FALSE)
  for (k in 1:4) picks_rows[[length(picks_rows)+1]] <-
    data.frame(region=rn, round="R32", game=k, winner_id=res$r32[k],
               winner=team_name(res$r32[k]), stringsAsFactors=FALSE)
  for (k in 1:2) picks_rows[[length(picks_rows)+1]] <-
    data.frame(region=rn, round="S16", game=k, winner_id=res$s16[k],
               winner=team_name(res$s16[k]), stringsAsFactors=FALSE)
  picks_rows[[length(picks_rows)+1]] <-
    data.frame(region=rn, round="E8",  game=1, winner_id=res$e8,
               winner=team_name(res$e8), stringsAsFactors=FALSE)
}

picks_rows[[length(picks_rows)+1]] <-
  data.frame(region="FinalFour", round="F4", game=1, winner_id=ff1,
             winner=team_name(ff1), stringsAsFactors=FALSE)
picks_rows[[length(picks_rows)+1]] <-
  data.frame(region="FinalFour", round="F4", game=2, winner_id=ff2,
             winner=team_name(ff2), stringsAsFactors=FALSE)
picks_rows[[length(picks_rows)+1]] <-
  data.frame(region="Championship", round="CHAMP", game=1, winner_id=champ,
             winner=team_name(champ), stringsAsFactors=FALSE)

model_picks <- bind_rows(picks_rows)
write_csv(model_picks, "output/model_picks.csv")
cat("\nPicks saved to output/model_picks.csv\n")
