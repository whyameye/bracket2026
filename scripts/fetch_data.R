library(hoopR)
library(dplyr)
library(readr)

cat("Fetching 2025-26 men's basketball schedule/results...\n")

# Load full season game logs (team box scores)
mbb <- load_mbb_team_box(seasons = 2026)
cat("Team box scores:", nrow(mbb), "rows\n")
write_csv(mbb, "data/team_box_2026.csv")

# Load schedule (includes scores for completed games)
sched <- load_mbb_schedule(seasons = 2026)
cat("Schedule rows:", nrow(sched), "rows\n")
write_csv(sched, "data/schedule_2026.csv")

cat("Done.\n")
