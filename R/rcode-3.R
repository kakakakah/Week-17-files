# R/02_eda.R
# Descriptive statistics and EDA charts for the HPD 311 project.
# Inputs : data/processed/cleaned.csv, data/processed/daily_counts.csv
# Outputs: outputs/tables/*.csv and outputs/figures/*.png

# ---- Settings ----
DATA_PATH  <- file.path("data", "processed", "cleaned.csv")
DAILY_PATH <- file.path("data", "processed", "daily_counts.csv")
FIG_DIR    <- file.path("outputs", "figures")
TAB_DIR    <- file.path("outputs", "tables")
SOURCE_TXT <- "Source: NYC Open Data, 311 Service Requests (HPD), created in 2023."

for (pkg in c("readr", "ggplot2")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package '", pkg, "' is required. Run: install.packages(\"", pkg, "\")",
         call. = FALSE)
  }
}
for (f in c(DATA_PATH, DAILY_PATH)) {
  if (!file.exists(f)) {
    stop("Input file not found: ", f, "\nRun R/01_clean.R first.", call. = FALSE)
  }
}
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TAB_DIR, recursive = TRUE, showWarnings = FALSE)
library(ggplot2)

# ---- Load ----
d     <- readr::read_csv(DATA_PATH,  show_col_types = FALSE, progress = FALSE)
daily <- readr::read_csv(DAILY_PATH, show_col_types = FALSE, progress = FALSE)

required <- c("complaint_type", "borough", "open_data_channel_type",
              "hours_to_close", "log_hours", "closed_within_7d",
              "created_day", "created_weekday", "daily_volume")
missing_cols <- setdiff(required, names(d))
if (length(missing_cols) > 0) {
  stop("Missing columns in cleaned.csv: ", paste(missing_cols, collapse = ", "),
       call. = FALSE)
}
if (!all(c("date", "n_requests") %in% names(daily))) {
  stop("daily_counts.csv must have columns: date, n_requests", call. = FALSE)
}
n_obs <- nrow(d)
n_txt <- format(n_obs, big.mark = ",")
message("Loaded ", n_txt, " sampled requests and ", nrow(daily), " daily counts.")

# ---- A. Descriptive statistics ----
summ <- function(x) {
  c(n = length(x), mean = mean(x), sd = sd(x), median = median(x),
    q1 = quantile(x, 0.25, names = FALSE), q3 = quantile(x, 0.75, names = FALSE),
    p95 = quantile(x, 0.95, names = FALSE), p99 = quantile(x, 0.99, names = FALSE),
    max = max(x))
}
overall <- as.data.frame(t(sapply(
  list(hours_to_close = d$hours_to_close, log_hours = d$log_hours,
       daily_requests = daily$n_requests), summ)))
overall <- cbind(variable = rownames(overall), round(overall, 2))
readr::write_csv(overall, file.path(TAB_DIR, "descriptive_overall.csv"))
print(overall, row.names = FALSE)

group_summary <- function(df, g) {
  out <- do.call(rbind, lapply(split(df, df[[g]]), function(s) {
    data.frame(group = as.character(s[[g]][1]), n = nrow(s),
               median_hours = round(median(s$hours_to_close), 1),
               mean_hours   = round(mean(s$hours_to_close), 1),
               pct_closed_7d = round(100 * mean(s$closed_within_7d), 1),
               stringsAsFactors = FALSE)
  }))
  names(out)[1] <- g
  rownames(out) <- NULL
  out[order(out$median_hours), ]
}
by_type    <- group_summary(d, "complaint_type")
by_borough <- group_summary(d, "borough")
by_channel <- group_summary(d, "open_data_channel_type")
by_weekday <- group_summary(d, "created_weekday")
readr::write_csv(by_type,    file.path(TAB_DIR, "summary_by_complaint_type.csv"))
readr::write_csv(by_borough, file.path(TAB_DIR, "summary_by_borough.csv"))
readr::write_csv(by_channel, file.path(TAB_DIR, "summary_by_channel.csv"))
readr::write_csv(by_weekday, file.path(TAB_DIR, "summary_by_weekday.csv"))
cat("\nBy complaint type:\n");  print(by_type,    row.names = FALSE)
cat("\nBy borough:\n");         print(by_borough, row.names = FALSE)
cat("\nBy channel:\n");         print(by_channel, row.names = FALSE)

# ---- Figure 1: distribution of time to close ----
hour_breaks <- c(1, 6, 24, 72, 168, 720, 4320)
hour_labels <- c("1 hour", "6 hours", "1 day", "3 days", "7 days", "30 days", "180 days")
med_log <- median(d$log_hours)
p1 <- ggplot(d, aes(x = log_hours)) +
  geom_histogram(bins = 50, fill = "#3182BD", color = "white") +
  geom_vline(xintercept = med_log, linetype = "dashed", color = "#D95F02") +
  scale_x_continuous(breaks = log1p(hour_breaks), labels = hour_labels) +
  labs(title = "Time to Close a Request Is Strongly Right-Skewed",
       subtitle = sprintf("Dashed line = median (%.1f hours). Axis is on a log scale.",
                          median(d$hours_to_close)),
       x = "Time to close (log scale)", y = "Number of requests",
       caption = paste0(SOURCE_TXT, " Sample n = ", n_txt, ".")) +
  theme_minimal(base_size = 13)
print(p1)
ggsave(file.path(FIG_DIR, "fig1_time_to_close_distribution.png"),
       p1, width = 8, height = 5, dpi = 200)

# ---- Figure 2: median time to close by complaint type ----
ct <- by_type
ct$median_days <- ct$median_hours / 24
ct$complaint_type <- factor(ct$complaint_type,
                            levels = ct$complaint_type[order(ct$median_days)])
p2 <- ggplot(ct, aes(x = complaint_type, y = median_days)) +
  geom_col(fill = "#3182BD", width = 0.7) +
  geom_text(aes(label = sprintf("%.1f", median_days)), hjust = -0.15, size = 3.6) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(title = "Median Time to Close Differs a Lot by Complaint Type",
       subtitle = "Bars start at zero. Values are median days.",
       x = NULL, y = "Median days to close",
       caption = paste0(SOURCE_TXT, " Sample n = ", n_txt, ".")) +
  theme_minimal(base_size = 13)
print(p2)
ggsave(file.path(FIG_DIR, "fig2_median_days_by_complaint_type.png"),
       p2, width = 8, height = 5.5, dpi = 200)

# ---- Figure 3: share closed within 7 days by borough ----
bb <- by_borough
bb$borough <- factor(bb$borough, levels = bb$borough[order(-bb$pct_closed_7d)])
p3 <- ggplot(bb, aes(x = borough, y = pct_closed_7d)) +
  geom_col(fill = "#2CA25F", width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%%", pct_closed_7d)), vjust = -0.5, size = 3.8) +
  scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.02))) +
  labs(title = "Share of Requests Closed Within 7 Days, by Borough",
       subtitle = "Bars start at zero.",
       x = NULL, y = "Closed within 7 days (%)",
       caption = paste0(SOURCE_TXT, " Sample n = ", n_txt, ".")) +
  theme_minimal(base_size = 13)
print(p3)
ggsave(file.path(FIG_DIR, "fig3_pct_closed_7d_by_borough.png"),
       p3, width = 8, height = 5, dpi = 200)

# ---- Figure 4: relationship between daily volume and closure time ----
day_stats <- aggregate(cbind(log_hours, daily_volume) ~ created_day, data = d,
                       FUN = median)
day_stats <- day_stats[order(day_stats$created_day), ]
rho <- suppressWarnings(cor(day_stats$daily_volume, day_stats$log_hours,
                            method = "spearman"))
p4 <- ggplot(day_stats, aes(x = daily_volume, y = log_hours)) +
  geom_point(alpha = 0.6, color = "#3182BD") +
  geom_smooth(method = "lm", se = TRUE, color = "#D95F02", linewidth = 1,
              formula = y ~ x) +
  scale_y_continuous(breaks = log1p(c(24, 72, 168, 720)),
                     labels = c("1 day", "3 days", "7 days", "30 days")) +
  labs(title = "Busier Days Show Faster Median Closure Times",
       subtitle = sprintf("Each point is one day (median of sampled requests). Spearman rho = %.2f", rho),
       x = "Requests created that day", y = "Median time to close (log scale)",
       caption = paste0("Association only, not causal. Busy winter days include more heat complaints, which close faster.\n",
                        SOURCE_TXT)) +
  theme_minimal(base_size = 13)
print(p4)
ggsave(file.path(FIG_DIR, "fig4_daily_volume_vs_closure_time.png"),
       p4, width = 8, height = 5, dpi = 200)

# ---- Figure 5: daily request counts over time ----
daily$date <- as.Date(daily$date)
daily$ma7  <- as.numeric(stats::filter(daily$n_requests, rep(1 / 7, 7), sides = 2))
p5 <- ggplot(daily, aes(x = date)) +
  geom_line(aes(y = n_requests), color = "grey70") +
  geom_line(aes(y = ma7), color = "#D95F02", linewidth = 1.1, na.rm = TRUE) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b %Y") +
  scale_y_continuous(limits = c(0, NA)) +
  labs(title = "Daily HPD Requests Rise Sharply in Fall and Winter",
       subtitle = "Grey = daily count. Orange = 7-day moving average.",
       x = NULL, y = "Requests created per day",
       caption = paste0(SOURCE_TXT, " All ", nrow(daily), " days.")) +
  theme_minimal(base_size = 13)
print(p5)
ggsave(file.path(FIG_DIR, "fig5_daily_requests_over_time.png"),
       p5, width = 9, height = 5, dpi = 200)

# ---- Figure 6: weekday pattern ----
daily$weekday <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[
  as.POSIXlt(daily$date)$wday + 1]
wd <- aggregate(n_requests ~ weekday, data = daily, FUN = mean)
wd$weekday <- factor(wd$weekday, levels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"))
wd <- wd[order(wd$weekday), ]
readr::write_csv(wd, file.path(TAB_DIR, "mean_daily_requests_by_weekday.csv"))
p6 <- ggplot(wd, aes(x = weekday, y = n_requests)) +
  geom_col(fill = "#3182BD", width = 0.6) +
  geom_text(aes(label = round(n_requests)), vjust = -0.5, size = 3.8) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Fewer Requests Are Created on Weekends",
       subtitle = "Mean requests per day by day of week. Bars start at zero.",
       x = NULL, y = "Mean requests per day",
       caption = paste0(SOURCE_TXT, " All ", nrow(daily), " days.")) +
  theme_minimal(base_size = 13)
print(p6)
ggsave(file.path(FIG_DIR, "fig6_requests_by_weekday.png"),
       p6, width = 8, height = 5, dpi = 200)

message("EDA done. Figures in ", FIG_DIR, "; tables in ", TAB_DIR)