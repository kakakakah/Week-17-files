# R/01_clean.R
# Cleans the raw HPD 311 file. The raw file is only read, never changed.
# Outputs in data/processed/:
#   cleaned_full.csv         all valid closed requests (large, not committed)
#   cleaned.csv              random sample (this is the file you submit)
#   daily_counts.csv         requests created per day (for the time-series)
#   data_quality_summary.csv
#   data_dictionary.csv

# ---- Settings ----
RAW_PATH   <- file.path("data", "raw", "hpd_311_2023_raw.csv")
OUT_DIR    <- file.path("data", "processed")
SAMPLE_N   <- 50000
SEED       <- 2026
CUTOFF_HRS <- 7 * 24     # target: closed within 7 days

if (!requireNamespace("readr", quietly = TRUE)) {
  stop("Package 'readr' is required. Run: install.packages(\"readr\")",
       call. = FALSE)
}
if (!file.exists(RAW_PATH)) {
  stop("Raw file not found: ", RAW_PATH,
       "\nRun R/00_download.R first.", call. = FALSE)
}
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
set.seed(SEED)

# ---- Load (everything as text first) ----
raw <- readr::read_csv(
  RAW_PATH,
  col_types = readr::cols(.default = readr::col_character()),
  na = c("", "NA"), progress = FALSE
)
required <- c("unique_key", "created_date", "closed_date", "complaint_type",
              "status", "borough", "location_type", "open_data_channel_type")
missing_cols <- setdiff(required, names(raw))
if (length(missing_cols) > 0) {
  stop("Required columns missing from raw file: ",
       paste(missing_cols, collapse = ", "), call. = FALSE)
}

# ---- Quality log helper ----
quality <- data.frame(check = character(), rows = integer(),
                      action = character(), stringsAsFactors = FALSE)
log_check <- function(check, rows, action) {
  quality[nrow(quality) + 1, ] <<- list(check, as.integer(rows), action)
  message(sprintf("%-48s %8d  %s", check, as.integer(rows), action))
}
log_check("Raw rows", nrow(raw), "none")

# ---- Rule 1: remove duplicate request IDs ----
dups <- duplicated(raw$unique_key)
log_check("Duplicate unique_key", sum(dups), "removed")
d <- raw[!dups, ]

# ---- Rule 2: parse timestamps ----
# Clock times are used as published. UTC is used only to avoid daylight
# saving gaps. Durations can be off by at most 1 hour around DST changes.
parse_ts <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
d$created_ts <- parse_ts(d$created_date)
d$closed_ts  <- parse_ts(d$closed_date)
bad_created  <- is.na(d$created_ts)
log_check("Unparseable created_date", sum(bad_created), "removed")
d <- d[!bad_created, ]
log_check("Unparseable closed_date (text present)",
          sum(is.na(d$closed_ts) & !is.na(d$closed_date)), "treated as missing")

# ---- Rule 3: standardize text ----
text_cols <- c("complaint_type", "status", "borough", "location_type",
               "open_data_channel_type")
n_types_before <- length(unique(d$complaint_type))
for (v in text_cols) d[[v]] <- toupper(trimws(d[[v]]))
message("complaint_type levels: ", n_types_before, " -> ",
        length(unique(d$complaint_type)), " after standardizing case")

# ---- Daily counts for the time-series (all valid created rows) ----
d$created_day <- as.Date(d$created_ts)
all_days <- seq(min(d$created_day), max(d$created_day), by = "day")
cnt <- table(factor(as.character(d$created_day),
                    levels = as.character(all_days)))
daily <- data.frame(date = all_days, n_requests = as.integer(cnt))
log_check("Days with zero requests", sum(daily$n_requests == 0),
          "none (kept in daily_counts)")
readr::write_csv(daily, file.path(OUT_DIR, "daily_counts.csv"))

# ---- Rule 4: exclusions for the analysis dataset ----
no_close <- is.na(d$closed_ts)
log_check("Missing closed_date (still open)", sum(no_close),
          "excluded from analysis dataset")
d <- d[!no_close, ]

d$hours_to_close <- as.numeric(difftime(d$closed_ts, d$created_ts, units = "hours"))
neg <- d$hours_to_close < 0
log_check("Negative time to close", sum(neg), "excluded")
d <- d[!neg, ]

unsp <- d$borough == "UNSPECIFIED"
log_check("Borough UNSPECIFIED", sum(unsp), "excluded")
d <- d[!unsp, ]

log_check("Zero time to close", sum(d$hours_to_close == 0),
          "kept; model uses log1p")

d$log_hours <- log1p(d$hours_to_close)
q     <- quantile(d$log_hours, c(0.25, 0.75))
fence <- q[2] + 1.5 * (q[2] - q[1])
log_check("Outliers above IQR fence on log1p(hours)",
          sum(d$log_hours > fence), "kept; analysis is on log scale")

# ---- Derived variables ----
lt <- as.POSIXlt(d$created_ts)
d$closed_within_7d <- as.integer(d$hours_to_close <= CUTOFF_HRS)
d$created_hour     <- lt$hour
d$created_weekday  <- c("Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat")[lt$wday + 1]
d$is_weekend       <- as.integer(lt$wday %in% c(0, 6))
d$created_month    <- lt$mon + 1
d$heat_season      <- as.integer(d$created_month %in% c(10, 11, 12, 1, 2, 3, 4, 5))
d$daily_volume     <- daily$n_requests[match(d$created_day, daily$date)]

clean <- data.frame(
  unique_key             = d$unique_key,
  created_at             = format(d$created_ts, "%Y-%m-%d %H:%M:%S"),
  closed_at              = format(d$closed_ts,  "%Y-%m-%d %H:%M:%S"),
  created_day            = format(d$created_day),
  complaint_type         = d$complaint_type,
  status                 = d$status,
  borough                = d$borough,
  location_type          = d$location_type,
  open_data_channel_type = d$open_data_channel_type,
  hours_to_close         = round(d$hours_to_close, 4),
  log_hours              = round(d$log_hours, 6),
  closed_within_7d       = d$closed_within_7d,
  created_hour           = d$created_hour,
  created_weekday        = d$created_weekday,
  is_weekend             = d$is_weekend,
  created_month          = d$created_month,
  heat_season            = d$heat_season,
  daily_volume           = d$daily_volume,
  stringsAsFactors = FALSE
)
log_check("Final analysis rows", nrow(clean), "saved")

# ---- Save: full file and sample ----
idx <- sort(sample(nrow(clean), min(SAMPLE_N, nrow(clean))))
sample_df <- clean[idx, ]
readr::write_csv(sample_df, file.path(OUT_DIR, "cleaned.csv"))
log_check("Sample rows (cleaned.csv)", nrow(sample_df),
          paste("random sample, seed", SEED))

readr::write_csv(quality, file.path(OUT_DIR, "data_quality_summary.csv"))

# ---- Data dictionary ----
dictionary <- data.frame(
  variable = c("unique_key", "created_at", "closed_at", "created_day",
               "complaint_type", "status", "borough", "location_type",
               "open_data_channel_type", "hours_to_close", "log_hours",
               "closed_within_7d", "created_hour", "created_weekday",
               "is_weekend", "created_month", "heat_season", "daily_volume"),
  type = c("text", "datetime", "datetime", "date",
           "category", "category", "category", "category",
           "category", "numeric (hours)", "numeric",
           "binary 0/1", "integer 0-23", "category",
           "binary 0/1", "integer 1-12", "binary 0/1", "integer"),
  description = c(
    "NYC 311 request ID (public identifier, not personal data)",
    "Date and time the request was created (clock time as published)",
    "Date and time the request was closed",
    "Calendar date of created_at",
    "Problem category, converted to uppercase",
    "Request status. Do not use as a predictor: it is set at closure",
    "NYC borough",
    "Type of location of the problem",
    "How the request was submitted: PHONE, ONLINE or MOBILE",
    "closed_at minus created_at, in hours",
    "log(1 + hours_to_close); outcome for regression",
    "1 if hours_to_close <= 168 (7 days), else 0; classification target",
    "Hour of day the request was created",
    "Day of week the request was created",
    "1 if created on Saturday or Sunday",
    "Month the request was created",
    "1 if created Oct to May (assumed NYC heat season)",
    "Number of HPD requests created that day; covariate for ANCOVA"),
  origin = c("source", "source", "source", "derived",
             "source, uppercased", "source, uppercased", "source, uppercased",
             "source, uppercased", "source, uppercased", "derived", "derived",
             "derived", "derived", "derived", "derived", "derived", "derived",
             "derived"),
  stringsAsFactors = FALSE
)
readr::write_csv(dictionary, file.path(OUT_DIR, "data_dictionary.csv"))

message("Done. Class balance (closed_within_7d): ",
        paste(names(table(clean$closed_within_7d)),
              round(prop.table(table(clean$closed_within_7d)), 3),
              sep = " = ", collapse = ", "))