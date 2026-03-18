library(dplyr)
library(readr)

matchups <- read_csv("data/matchups_2026.csv", show_col_types = FALSE)

features <- c("d_iter_rating", "d_win_pct",
              "d_off_rtg", "d_def_rtg",
              "d_fg_pct", "d_3pt_pct", "d_ft_pct", "d_3pt_rate",
              "d_orb_p100", "d_to_p100", "d_ast_p100",
              "d_stl_p100", "d_blk_p100",
              "d_conf")

train_df <- matchups |> select(home_won, all_of(features)) |> na.omit()
cat("Training rows:", nrow(train_df), "\n")

formula <- as.formula(paste("home_won ~", paste(features, collapse=" + ")))
model   <- glm(formula, data=train_df, family=binomial)

coef_tbl <- as.data.frame(summary(model)$coefficients) |>
  tibble::rownames_to_column("term") |>
  mutate(sig = case_when(`Pr(>|z|)` < 0.001 ~ "***",
                         `Pr(>|z|)` < 0.01  ~ "** ",
                         `Pr(>|z|)` < 0.05  ~ "*  ",
                         TRUE                ~ "   ")) |>
  select(term, Estimate, `Pr(>|z|)`, sig)

cat("\nModel coefficients:\n")
coef_tbl |> mutate(across(where(is.numeric), ~round(., 4))) |> as.data.frame() |> print()

preds <- ifelse(predict(model, train_df, type="response") > 0.5, 1, 0)
acc   <- mean(preds == train_df$home_won)
cat(sprintf("\nIn-sample accuracy: %.1f%%\n", acc * 100))

saveRDS(model, "data/logit_model.rds")
cat("Model saved.\n")
