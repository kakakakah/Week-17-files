# R/00_download.R
# Downloads NYC 311 requests (one agency, fixed date window) from NYC Open Data.
# Source: https://data.cityofnewyork.us/resource/erm2-nwe9
# Raw file is saved once and never overwritten.

# ---- Settings ----
AGENCY      <- "HPD"
START_DATE  <- "2023-01-01"
END_DATE    <- "2023-12-31"
PAGE_SIZE   <- 50000
MAX_ROWS    <- 1000000   # safety stop (expected: about 687,000 rows)
MAX_TRIES   <- 4
BASE_URL    <- "https://data.cityofnewyork.us/resource/erm2-nwe9.csv"
RAW_PATH    <- file.path("data", "raw", "hpd_311_2023_raw.csv")
LOG_PATH    <- file.path("data", "raw", "download_log.txt")

options(timeout = 300)   # seconds per request (default is 60)

if (!requireNamespace("readr", quietly = TRUE)) {
  stop("Package 'readr' is required. Run: install.packages(\"readr\")",
       call. = FALSE)
}

# Optional: set SODA_APP_TOKEN as an environment variable to avoid throttling
APP_TOKEN <- Sys.getenv("SODA_APP_TOKEN", unset = "")

# Columns we want. No addresses or coordinates (privacy).
WANTED_COLS <- c(
  "unique_key", "created_date", "closed_date", "agency",
  "complaint_type", "status", "borough",
  "location_type", "open_data_channel_type"
)
REQUIRED_COLS <- c("unique_key", "created_date", "closed_date",
                   "agency", "complaint_type", "borough")

# ---- Helpers ----
build_url <- function(params) {
  if (nzchar(APP_TOKEN)) params[["$$app_token"]] <- APP_TOKEN
  enc <- vapply(params, function(x) URLencode(as.character(x), reserved = TRUE),
                character(1))
  paste0(BASE_URL, "?", paste(names(enc), enc, sep = "=", collapse = "&"))
}

fetch_csv <- function(url) {
  last_err <- NULL
  for (i in seq_len(MAX_TRIES)) {
    res <- tryCatch(
      read.csv(url, colClasses = "character", na.strings = c("", "NA"),
               stringsAsFactors = FALSE),
      error = function(e) e
    )
    if (is.data.frame(res)) return(res)
    last_err <- conditionMessage(res)
    message("Attempt ", i, " of ", MAX_TRIES, " failed. Retrying...")
    Sys.sleep(5 * i)
  }
  stop("Download failed after ", MAX_TRIES, " tries.\n",
       "Check your internet connection and the URL.\n",
       "Details: ", last_err, call. = FALSE)
}

# ---- Main ----
dir.create(dirname(RAW_PATH), recursive = TRUE, showWarnings = FALSE)

if (file.exists(RAW_PATH)) {
  message("Raw file already exists: ", RAW_PATH,
          ". Delete it to download again.")
} else {

  # Step 1: check that required columns exist
  probe <- fetch_csv(build_url(list(`$limit` = 1)))
  missing_required <- setdiff(REQUIRED_COLS, names(probe))
  if (length(missing_required) > 0) {
    stop("These required columns are missing from the source: ",
         paste(missing_required, collapse = ", "),
         "\nThe dataset schema may have changed. Check the data dictionary.",
         call. = FALSE)
  }
  select_cols <- intersect(WANTED_COLS, names(probe))
  message("Columns to download: ", paste(select_cols, collapse = ", "))

  # Step 2: download one month at a time
  month_starts <- seq(as.Date(START_DATE), as.Date(END_DATE), by = "month")
  month_ends   <- seq(month_starts[1], by = "month",
                      length.out = length(month_starts) + 1)[-1]
  fmt <- function(d) format(d, "%Y-%m-%dT00:00:00")

  filter_text <- sprintf(
    "agency='%s' AND created_date >= '%s' AND created_date < '%s'",
    AGENCY, fmt(month_starts[1]), fmt(tail(month_ends, 1))
  )

  pages      <- list()
  total_rows <- 0
  for (m in seq_along(month_starts)) {
    month_where <- sprintf(
      "agency='%s' AND created_date >= '%s' AND created_date < '%s'",
      AGENCY, fmt(month_starts[m]), fmt(month_ends[m])
    )
    offset <- 0
    repeat {
      url <- build_url(list(
        `$select` = paste(select_cols, collapse = ","),
        `$where`  = month_where,
        `$order`  = ":id",
        `$limit`  = PAGE_SIZE,
        `$offset` = offset
      ))
      page <- fetch_csv(url)
      if (nrow(page) == 0) break
      pages[[length(pages) + 1]] <- page
      offset     <- offset + nrow(page)
      total_rows <- total_rows + nrow(page)
      if (nrow(page) < PAGE_SIZE) break
    }
    message(format(month_starts[m], "%Y-%m"), " done. Total rows so far: ",
            total_rows)
    if (total_rows >= MAX_ROWS) {
      warning("MAX_ROWS reached. Download stopped early.")
      break
    }
  }

  if (length(pages) == 0) {
    stop("No rows returned. Check AGENCY and the date window.", call. = FALSE)
  }
  raw <- do.call(rbind, pages)

  # Step 3: basic checks, then save
  if (anyDuplicated(raw$unique_key) > 0) {
    warning("Duplicate unique_key values found in download. Handle in cleaning.")
  }
  readr::write_csv(raw, RAW_PATH, na = "")

  size_mb <- round(file.size(RAW_PATH) / 1e6, 1)
  if (size_mb > 100) {
    warning("Raw file is ", size_mb, " MB (over 100 MB). Do not commit it to GitHub.")
  }

  writeLines(c(
    paste("Source:", BASE_URL),
    paste("Filter:", filter_text),
    paste("Rows:", nrow(raw)),
    paste("File size (MB):", size_mb),
    paste("Columns:", paste(names(raw), collapse = ", ")),
    paste("Downloaded at:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    paste("R version:", R.version.string)
  ), LOG_PATH)

  message("Saved ", nrow(raw), " rows (", size_mb, " MB) to ", RAW_PATH)
}