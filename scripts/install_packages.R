install.packages(
  c("tidyverse", "hoopR", "ggplot2", "glue", "janitor", "jsonlite"),
  repos = "https://cloud.r-project.org",
  dependencies = TRUE
)

# hoopR may need sportsdataverse repo
if (!requireNamespace("hoopR", quietly = TRUE)) {
  install.packages("hoopR", repos = c("https://sportsdataverse.r-universe.dev", "https://cloud.r-project.org"))
}

cat("All packages installed.\n")
