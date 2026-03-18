library(dplyr)
library(readr)

model      <- readRDS("data/logit_model.rds")
team_stats <- read_csv("data/team_stats_2026.csv", show_col_types = FALSE)

# ── Feature vector for a team ─────────────────────────────────────────────────
feats <- team_stats |>
  select(team_id, win_pct, iter_rating,
         avg_off_rtg, avg_def_rtg,
         avg_fg_pct, avg_3pt_pct, avg_ft_pct, avg_3pt_rate,
         avg_orb_p100, avg_to_p100, avg_ast_p100,
         avg_stl_p100, avg_blk_p100,
         conf_strength) |>
  as.data.frame()
rownames(feats) <- feats$team_id

# ── Precompute pairwise win probabilities ─────────────────────────────────────
# Compute feature differences explicitly to match model training names exactly.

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

win_prob_matrix <- function(ids, model, feats) {
  ids  <- as.character(ids)
  n    <- length(ids)
  mat  <- matrix(0.5, n, n, dimnames = list(ids, ids))

  pairs <- expand.grid(i = seq_len(n), j = seq_len(n)) |>
    filter(i < j)
  if (nrow(pairs) == 0) return(mat)

  id1 <- ids[pairs$i]; id2 <- ids[pairs$j]
  f1  <- feats[id1, , drop = FALSE]
  f2  <- feats[id2, , drop = FALSE]

  fwd <- make_diff(f1, f2)
  rev <- make_diff(f2, f1)

  p_fwd <- predict(model, fwd, type = "response")
  p_rev <- 1 - predict(model, rev, type = "response")
  p     <- (p_fwd + p_rev) / 2

  for (k in seq_len(nrow(pairs))) {
    mat[id1[k], id2[k]] <- p[k]
    mat[id2[k], id1[k]] <- 1 - p[k]
  }
  mat
}

# ── First Four ────────────────────────────────────────────────────────────────
first_four_games <- list(
  list(seed=11, t1=152,  t2=251,   slot="BYU"),       # NC State vs Texas
  list(seed=16, t1=47,   t2=2378,  slot="Michigan"),   # Howard vs UMBC
  list(seed=11, t1=2567, t2=193,   slot="Tennessee"),  # SMU vs Miami OH
  list(seed=16, t1=2329, t2=2504,  slot="Florida")     # Lehigh vs Prairie View
)

# Precompute FF win probs
ff_ids  <- unique(unlist(lapply(first_four_games, function(g) c(g$t1, g$t2))))
ff_probs <- win_prob_matrix(ff_ids, model, feats)

cat("=== FIRST FOUR ===\n")
team_name <- function(id) {
  r <- team_stats[team_stats$team_id == id, "team_display_name", drop=TRUE]
  if (length(r) == 0) return(paste("ID", id))
  r[1]
}

ff_winners <- setNames(vector("list", length(first_four_games)),
                       sapply(first_four_games, `[[`, "slot"))
for (g in first_four_games) {
  p  <- ff_probs[as.character(g$t1), as.character(g$t2)]
  w  <- if (runif(1) < p) g$t1 else g$t2
  lo <- if (w == g$t1) g$t2 else g$t1
  cat(sprintf("  Seed %d: %-28s def. %-28s (%d%% fav) → plays %s\n",
              g$seed, team_name(w), team_name(lo), round(p*100), g$slot))
  ff_winners[[g$slot]] <- w
}

# ── Bracket definition ────────────────────────────────────────────────────────
# Each region: 8 games as (id1, id2, seed1, seed2)
# Standard bracket pairs: 1v16, 8v9, 5v12, 4v13, 6v11, 3v14, 7v10, 2v15
# R32: (1/16 vs 8/9), (5/12 vs 4/13), (6/11 vs 3/14), (7/10 vs 2/15)
# S16: top half vs bottom half within each pairing
# E8:  two S16 winners per region
#
# CBS Sports bracket region assignments (correct):
# East:    Duke(1)+Louisville(6)    | South: Florida(1)+N.Carolina(6)
# West:    Arizona(1)+BYU(6)        | Midwest: Michigan(1)+Tennessee(6)
# Final Four: East vs South, West vs Midwest

make_bracket <- function(ff) {
  list(
    East = list(region="East", games=rbind(
      c(150,  2561, 1, 16),              # Duke vs Siena
      c(194,  2628, 8,  9),              # Ohio State vs TCU
      c(2599, 2460, 5, 12),              # St. John's vs Northern Iowa
      c(2305, 2856, 4, 13),              # Kansas vs Cal Baptist
      c(97,   58,   6, 11),              # Louisville vs South Florida
      c(127,  2449, 3, 14),              # Michigan State vs NDSU
      c(26,   2116, 7, 10),              # UCLA vs UCF
      c(41,   231,  2, 15)               # UConn vs Furman
    )),
    South = list(region="South", games=rbind(
      c(57,   ff[["Florida"]], 1, 16),   # Florida vs FF winner
      c(228,  2294, 8,  9),              # Clemson vs Iowa
      c(238,  2377, 5, 12),              # Vanderbilt vs McNeese
      c(158,  2653, 4, 13),              # Nebraska vs Troy
      c(153,  2670, 6, 11),              # North Carolina vs VCU
      c(356,  219,  3, 14),              # Illinois vs Pennsylvania
      c(2608, 245,  7, 10),              # Saint Mary's vs Texas A&M
      c(248,  70,   2, 15)               # Houston vs Idaho
    )),
    West = list(region="West", games=rbind(
      c(12,   112358, 1, 16),            # Arizona vs Long Island
      c(222,  328,   8,  9),             # Villanova vs Utah State
      c(275,  2272,  5, 12),             # Wisconsin vs High Point
      c(8,    62,    4, 13),             # Arkansas vs Hawai'i
      c(252,  ff[["BYU"]], 6, 11),       # BYU vs FF winner
      c(2250, 338,   3, 14),             # Gonzaga vs Kennesaw State
      c(2390, 142,   7, 10),             # Miami Hurricanes vs Missouri
      c(2509, 2511,  2, 15)              # Purdue vs Queens
    )),
    Midwest = list(region="Midwest", games=rbind(
      c(130,  ff[["Michigan"]], 1, 16),  # Michigan vs FF winner
      c(61,   139,   8,  9),             # Georgia vs Saint Louis
      c(2641, 2006,  5, 12),             # Texas Tech vs Akron
      c(333,  2275,  4, 13),             # Alabama vs Hofstra
      c(2633, ff[["Tennessee"]], 6, 11), # Tennessee vs FF winner
      c(258,  2750,  3, 14),             # Virginia vs Wright State
      c(96,   2541,  7, 10),             # Kentucky vs Santa Clara
      c(66,   2634,  2, 15)              # Iowa State vs Tennessee State
    ))
  )
}

bracket <- make_bracket(ff_winners)

# All tournament team IDs
all_ids <- unique(c(unlist(lapply(bracket, function(r) as.vector(r$games[, 1:2])))))
all_ids <- all_ids[all_ids > 0]

cat(sprintf("\nPrecomputing win probabilities for %d teams...\n", length(all_ids)))
wp <- win_prob_matrix(all_ids, model, feats)
cat("Done. Running 10,000 simulations...\n")

# ── Fast simulation using lookup matrix ───────────────────────────────────────
play <- function(id1, id2, wp) {
  p <- wp[as.character(id1), as.character(id2)]
  if (is.na(p)) p <- 0.5
  if (runif(1) < p) id1 else id2
}

sim_region <- function(reg, wp) {
  g  <- reg$games         # 8×4 matrix: [id1, id2, seed1, seed2]
  # R64
  w64 <- c(play(g[1,1],g[1,2],wp), play(g[2,1],g[2,2],wp),
           play(g[3,1],g[3,2],wp), play(g[4,1],g[4,2],wp),
           play(g[5,1],g[5,2],wp), play(g[6,1],g[6,2],wp),
           play(g[7,1],g[7,2],wp), play(g[8,1],g[8,2],wp))
  # R32 (1v2, 3v4, 5v6, 7v8)
  w32 <- c(play(w64[1],w64[2],wp), play(w64[3],w64[4],wp),
           play(w64[5],w64[6],wp), play(w64[7],w64[8],wp))
  # S16
  w16 <- c(play(w32[1],w32[2],wp), play(w32[3],w32[4],wp))
  # E8
  we8 <- play(w16[1], w16[2], wp)
  list(r64=w64, r32=w32, s16=w16, e8=we8)
}

# Accumulate counts
ids_chr   <- as.character(all_ids)
n_teams   <- length(ids_chr)
cnt       <- matrix(0L, nrow=n_teams, ncol=6,
                    dimnames=list(ids_chr, c("r64","r32","s16","e8","f4","champ")))

set.seed(2026)
N <- 10000
region_names <- names(bracket)

for (i in seq_len(N)) {
  res <- lapply(bracket, sim_region, wp=wp)

  for (rn in region_names) {
    r <- res[[rn]]
    for (id in as.character(r$r64)) cnt[id, "r64"]  <- cnt[id, "r64"]  + 1L
    for (id in as.character(r$r32)) cnt[id, "r32"]  <- cnt[id, "r32"]  + 1L
    for (id in as.character(r$s16)) cnt[id, "s16"]  <- cnt[id, "s16"]  + 1L
    cnt[as.character(r$e8), "e8"] <- cnt[as.character(r$e8), "e8"] + 1L
  }

  # Final Four
  e8_winners <- sapply(res, `[[`, "e8")
  ff1 <- play(e8_winners["East"],    e8_winners["South"],   wp)
  ff2 <- play(e8_winners["Midwest"], e8_winners["West"],    wp)
  cnt[as.character(ff1), "f4"]    <- cnt[as.character(ff1), "f4"]    + 1L
  cnt[as.character(ff2), "f4"]    <- cnt[as.character(ff2), "f4"]    + 1L
  champ <- play(ff1, ff2, wp)
  cnt[as.character(champ), "champ"] <- cnt[as.character(champ), "champ"] + 1L
}

# ── Results ───────────────────────────────────────────────────────────────────
results <- as.data.frame(cnt / N * 100) |>
  tibble::rownames_to_column("team_id") |>
  mutate(team_id = as.integer(team_id)) |>
  left_join(team_stats |> select(team_id, team_display_name, win_pct, avg_net_rtg),
            by = "team_id") |>
  filter(r64 >= 40) |>
  arrange(desc(champ))

write_csv(results, "output/bracket_probabilities.csv")

cat(sprintf("\n=== 2026 NCAA TOURNAMENT PREDICTIONS (%d sims) ===\n\n", N))
cat(sprintf("%-30s  %5s  %5s  %5s  %5s  %5s  %6s\n",
            "Team", "R64", "R32", "S16", "E8", "F4", "CHAMP"))
cat(strrep("-", 68), "\n")
for (i in seq_len(nrow(results))) {
  r <- results[i, ]
  cat(sprintf("%-30s  %4.0f%%  %4.0f%%  %4.0f%%  %4.0f%%  %4.0f%%  %5.1f%%\n",
              r$team_display_name, r$r64, r$r32, r$s16, r$e8, r$f4, r$champ))
}
