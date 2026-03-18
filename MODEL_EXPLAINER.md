# 2026 NCAA Tournament Bracket Model — How It Works

## Overview

This is a data-driven bracket prediction system built entirely from the 2025–26 men's college basketball season. It uses three years of modeling thinking compressed into one pipeline: pull real game data, build team quality ratings adjusted for schedule strength and tempo, train a logistic regression model on every game played this season, then simulate the 68-team bracket 10,000 times to produce win probabilities for each team at each round.

---

## Data Source

All game data comes from ESPN's API via the **`hoopR`** R package. We pulled every 2025–26 regular season and conference tournament game (6,194 games across 727 teams), including full box scores: points, field goals, rebounds, assists, turnovers, steals, blocks, free throws, possessions, and game dates.

---

## The Three Core Adjustments

Raw box score averages are misleading. A team that scores 90 points per game against cupcake opponents in a slow-tempo league looks better than a team scoring 75 in a fast, elite conference. We apply three corrections before building features.

### 1. Recency Weighting

Not all games are equally informative. A team's March form matters far more than their November form — rosters gel, coaches adjust, and injuries accumulate. We apply an **exponential decay weight** to every game:

```
weight = exp(−ln(2) / 60 × days_ago)
```

This gives games from 60 days ago **50% of the weight** of today's game, and games from 120 days ago **25%**. The season opener from November 3 carries roughly 22% weight compared to a March game. Every team statistic (win%, shooting, efficiency) is computed as a weighted mean using these weights.

### 2. Pace / Possession Normalization

Teams play at wildly different speeds. A team running 80 possessions per game will have higher raw counting stats than a team grinding through 65. We normalize everything to **per-100-possession** rates using the standard possession estimate:

```
possessions ≈ FGA − ORB + TOV + 0.44 × FTA
```

This converts raw points into **offensive efficiency** (points per 100 possessions) and **defensive efficiency** (points allowed per 100 possessions). A team's true quality is its **net rating** = offensive efficiency − defensive efficiency. Counting stats (rebounds, assists, turnovers, steals, blocks) are similarly converted to per-100-possession rates, removing tempo bias entirely.

### 3. Massey Matrix Ratings (Strength of Schedule)

Even pace-normalized stats are inflated if a team played mostly weak opponents. We solve the **Massey rating system** — a weighted least-squares problem used in BCS-era college football rankings — to produce one globally consistent rating for all 727 teams simultaneously.

For each game between teams *i* and *j*, we observe a pace-adjusted margin *m*. We want ratings *r* such that *r_i − r_j ≈ m* across all games. This is the normal equations:

```
M · r = p

M[i,i] = sum of recency weights for all team i games
M[i,j] = −sum of recency weights for games between i and j
p[i]   = recency-weighted sum of pace-adjusted margins for team i
```

With the constraint that ratings sum to zero (to make the system full rank), we solve this exactly via matrix inversion. The result: **every team's rating accounts for the quality of every opponent they've ever played, and every opponent's opponents, all the way down the chain**. Duke's rating reflects that they beat teams who beat other good teams. High Point's rating reflects that their wins came against teams who mostly lose to good opponents.

**Conference strength** is measured independently via inter-conference non-conference results: for each conference, we calculate their aggregate win% and point margin against teams from other conferences. This is added as a separate feature so the model can learn that a 20-point win in the SEC means something different from a 20-point win in the Big South.

---

## Model Features

For each head-to-head matchup, we compute the **difference** in each feature between the two teams (positive = home/team1 advantage):

| Feature | Description |
|---|---|
| `d_iter_rating` | Massey rating difference — the single most predictive feature |
| `d_win_pct` | Recency-weighted win% difference |
| `d_off_rtg` | Offensive efficiency difference (pts/100 poss) |
| `d_def_rtg` | Defensive efficiency difference (pts allowed/100 poss) |
| `d_fg_pct` | Field goal % difference |
| `d_3pt_pct` | Three-point % difference |
| `d_ft_pct` | Free throw % difference |
| `d_3pt_rate` | Three-point attempt rate (3PA/FGA) difference |
| `d_orb_p100` | Offensive rebounding rate difference |
| `d_to_p100` | Turnover rate difference |
| `d_ast_p100` | Assist rate difference |
| `d_stl_p100` | Steal rate difference |
| `d_blk_p100` | Block rate difference |
| `d_conf` | Conference strength difference |

---

## The Model: Logistic Regression

We train a **logistic regression** (binary classifier) on all 6,194 regular season matchups using the features above. The outcome is whether the home team won (1) or lost (0). Logistic regression estimates the log-odds of winning as a linear combination of features:

```
log(p / (1−p)) = β₀ + β₁·d_iter_rating + β₂·d_win_pct + ... + β₁₄·d_conf
```

The most significant predictors (p < 0.001):
- **`d_iter_rating`** — the Massey rating difference dominates
- **`d_win_pct`** — recency-weighted record
- **`d_def_rtg`** — defensive efficiency difference
- **`d_conf`** — conference strength

**In-sample accuracy: 82.1%** | **Out-of-sample accuracy (Feb–Mar holdout): 66.8%**

The gap between in-sample and out-of-sample is expected — the model sees the same data it trains on in-sample. The 66.8% out-of-sample figure represents genuine predictive power on games the model never saw during training. For reference, simply picking the home team every game gives 60.0% accuracy.

For **tournament prediction**, we remove home court advantage entirely by averaging forward and reverse predictions:

```
neutral_win_prob(A vs B) = average of:
  - P(A beats B) using A as "home"
  - 1 − P(B beats A) using B as "home"
```

---

## Bracket Simulation

With win probabilities for every possible matchup in hand, we simulate the full 68-team bracket **10,000 times**:

1. **First Four** (4 play-in games) are simulated first; winners fill the bracket.
2. The 64-team bracket is organized into 4 regions (East, South, West, Midwest).
3. Within each region, games are simulated round by round using the neutral-site win probabilities.
4. Final Four cross-regional matchups are simulated (East vs South, West vs Midwest).
5. Championship game is simulated.

After 10,000 simulations, each team's **advancement probability** at each round is the fraction of simulations where they reached that round. The **championship pick** (shown in the bracket document) is the team that wins the most simulations — i.e., the model's single best guess at the national champion.

Win probabilities are **precomputed** for all 2,016 possible tournament pairings before the simulation loop begins, making 10,000 simulations run in seconds rather than minutes.

---

## Model Accuracy vs. Alternatives

| Method | Out-of-sample accuracy |
|---|---|
| Always pick home team | 60.0% |
| Model v1: Raw stats only | 67.5% |
| Model v2: + SOS + Conference | 66.5%* |
| **Model v3: + Massey + Pace + Recency** | **66.8%** |

*v2 slightly underperforms v1 on raw accuracy but has a better Brier score (probability calibration), meaning its confidence levels are more honest. Model v3 is the best overall: best Brier score (0.2174), best log-loss (0.632), and slightly higher accuracy than v2.

---

## Key 2026 Findings

The Massey ratings for the tournament field, ranked:

| Rank | Team | Conference | Record | Massey Rating |
|---|---|---|---|---|
| 1 | Duke | ACC | 32–2 | 154 |
| 2 | Michigan | Big Ten | 31–3 | 149 |
| 3 | Arizona | Big 12 | 32–2 | 146 |
| 4 | Florida | SEC | 26–7 | 141 |
| 5 | Houston | Big 12 | 28–6 | 141 |
| 6 | Iowa State | Big 12 | 27–7 | 139 |
| 7 | Illinois | Big Ten | 24–8 | 138 |
| 8 | Purdue | Big Ten | 27–8 | 136 |

Duke's exceptional **defensive efficiency (97.1 pts allowed/100 possessions)** — the best in the tournament field — combined with the highest Massey rating makes them the model's strongest championship pick. Arizona's 32–2 record and Big 12 schedule (second-toughest conference by inter-conference margin) makes them a close second.

---

## Limitations

- **No injury or roster data.** If a key player is hurt, the model doesn't know.
- **Tournament is chaos.** Even the best model hits ~67% accuracy. One bad shooting night can eliminate any team.
- **The bracket structure matters.** Duke and Arizona being on opposite sides of the bracket means the model expects them in the championship — a single-game upset on either side changes everything.
- **Conference tournament recency.** The model includes conference tournament games with their actual dates, so a team that won their conference tournament late (e.g., Arkansas winning the SEC tourney on March 15) gets a modest late-season boost.

---

*Built with R, hoopR, ggplot2. Model trained on 6,194 games, 727 teams, 2025–26 season.*
