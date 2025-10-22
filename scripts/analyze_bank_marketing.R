if (!requireNamespace("tidyverse", quietly = TRUE)) install.packages("tidyverse", repos = "https://cloud.r-project.org")
if (!requireNamespace("readr", quietly = TRUE)) install.packages("readr", repos = "https://cloud.r-project.org")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2", repos = "https://cloud.r-project.org")
if (!requireNamespace("scales", quietly = TRUE)) install.packages("scales", repos = "https://cloud.r-project.org")

suppressPackageStartupMessages({
  library(tidyverse)
  library(readr)
  library(ggplot2)
  library(scales)
})

# Paths
data_path <- file.path("..", "Bank Case.csv")
output_dir <- file.path("..", "outputs")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# Load data
bank <- read_csv(data_path, show_col_types = FALSE)

# Basic cleaning
bank <- bank %>%
  mutate(
    across(c(job, marital, education, default, housing, loan, contact, month, day_of_week, y), as.factor)
  )

# 1) Overall subscription rate
overall_rate <- bank %>% summarize(rate = mean(y == "yes"))
write_csv(overall_rate, file.path(output_dir, "overall_rate.csv"))

# 2) Subscription rate by job
by_job <- bank %>% group_by(job) %>% summarize(rate = mean(y == "yes"), n = n()) %>% arrange(desc(rate))
write_csv(by_job, file.path(output_dir, "rate_by_job.csv"))
ggplot(by_job, aes(x = reorder(job, rate), y = rate, fill = job)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_y_continuous(labels = percent_format()) +
  labs(title = "Subscription Rate by Job", x = "Job", y = "Rate") +
  theme_minimal()
ggsave(file.path(output_dir, "rate_by_job.png"), width = 8, height = 6, dpi = 150)

# 3) Duration vs success
ggplot(bank, aes(x = duration, y = as.numeric(y == "yes"))) +
  geom_smooth(method = "loess", se = TRUE, color = "steelblue") +
  labs(title = "Call Duration vs Success Probability", x = "Duration (sec)", y = "Success Probability (smoothed)") +
  theme_minimal()
ggsave(file.path(output_dir, "duration_vs_success.png"), width = 7, height = 5, dpi = 150)

# 4) Month and weekday effects
by_month <- bank %>% group_by(month) %>% summarize(rate = mean(y == "yes"), n = n())
write_csv(by_month, file.path(output_dir, "rate_by_month.csv"))
ggplot(by_month, aes(month, rate, group = 1)) +
  geom_line() + geom_point() +
  scale_y_continuous(labels = percent_format()) +
  labs(title = "Subscription Rate by Month", x = "Month", y = "Rate") +
  theme_minimal()
ggsave(file.path(output_dir, "rate_by_month.png"), width = 7, height = 5, dpi = 150)

by_dow <- bank %>% group_by(day_of_week) %>% summarize(rate = mean(y == "yes"), n = n())
write_csv(by_dow, file.path(output_dir, "rate_by_day_of_week.csv"))
ggplot(by_dow, aes(day_of_week, rate, group = 1)) +
  geom_line() + geom_point() +
  scale_y_continuous(labels = percent_format()) +
  labs(title = "Subscription Rate by Day of Week", x = "Day", y = "Rate") +
  theme_minimal()
ggsave(file.path(output_dir, "rate_by_day_of_week.png"), width = 7, height = 5, dpi = 150)

# 5) Risk flags (default/housing/loan) vs success
risk_long <- bank %>%
  mutate(
    default_yes = default == "yes",
    housing_yes = housing == "yes",
    loan_yes = loan == "yes"
  ) %>%
  select(y, default_yes, housing_yes, loan_yes) %>%
  pivot_longer(cols = c(default_yes, housing_yes, loan_yes), names_to = "flag", values_to = "is_yes")

risk_summary <- risk_long %>% group_by(flag, is_yes) %>% summarize(rate = mean(y == "yes"), n = n(), .groups = 'drop')
write_csv(risk_summary, file.path(output_dir, "rate_by_risk_flags.csv"))
ggplot(risk_summary %>% filter(is_yes %in% c(TRUE, FALSE)), aes(x = flag, y = rate, fill = is_yes)) +
  geom_col(position = position_dodge(width = 0.7)) +
  scale_y_continuous(labels = percent_format()) +
  scale_fill_manual(values = c("gray70", "tomato"), name = "Flag is 'yes'") +
  labs(title = "Subscription Rate by Risk Flags", x = "Flag", y = "Rate") +
  theme_minimal()
ggsave(file.path(output_dir, "rate_by_risk_flags.png"), width = 7, height = 5, dpi = 150)

# 6) Education vs success
by_education <- bank %>% group_by(education) %>% summarize(rate = mean(y == "yes"), n = n()) %>% arrange(desc(rate))
write_csv(by_education, file.path(output_dir, "rate_by_education.csv"))
ggplot(by_education, aes(x = reorder(education, rate), y = rate, fill = education)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_y_continuous(labels = percent_format()) +
  labs(title = "Subscription Rate by Education", x = "Education", y = "Rate") +
  theme_minimal()
ggsave(file.path(output_dir, "rate_by_education.png"), width = 8, height = 6, dpi = 150)

# Save a quick text summary of key insights
insights_txt <- file.path(output_dir, "insights.txt")
capture.output({
  cat("Overall subscription rate:\n")
  print(overall_rate)
  cat("\nTop jobs by rate:\n")
  print(head(by_job, 5))
  cat("\nBest months by rate:\n")
  print(by_month %>% arrange(desc(rate)) %>% head(5))
  cat("\nEducation by rate (top 5):\n")
  print(head(by_education, 5))
}, file = insights_txt)

message("Analysis complete. Outputs written to ", normalizePath(output_dir))

