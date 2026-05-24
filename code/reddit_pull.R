# =============================================================================
# reddit_pull.R
# Pull Reddit posts + comments mentioning Coke Zero / Pepsi Zero from two
# time windows for a difference-in-differences analysis.
# API: https://api.pullpush.io
# =============================================================================

library(httr2)
library(jsonlite)
library(dplyr)
library(readr)

# Output path (data/ sits alongside code/)
output_path <- "/Users/jiyamakhija/Downloads/mgt159-project/coke_case_workspace/data/coke_pepsi_reddit_all.csv"

# =============================================================================
# Configuration
# =============================================================================

windows <- list(
  "2017_rebrand" = list(
    after  = as.integer(as.POSIXct("2017-01-01", tz = "UTC")),
    before = as.integer(as.POSIXct("2018-01-01", tz = "UTC"))
  ),
  "2021_reformulation" = list(
    after  = as.integer(as.POSIXct("2021-01-01", tz = "UTC")),
    before = as.integer(as.POSIXct("2022-01-01", tz = "UTC"))
  )
)

treatment_terms <- c("coke zero", "cokezero", "coca cola zero")
control_terms   <- c("pepsi zero", "pepsizero", "pepsi max", "pepsimax")

endpoints <- list(
  post    = "https://api.pullpush.io/reddit/search/submission/",
  comment = "https://api.pullpush.io/reddit/search/comment/"
)

# =============================================================================
# Helpers
# =============================================================================

`%||%` <- function(x, y) if (is.null(x) || (length(x) == 1L && is.na(x))) y else x

# Fetch a single request with exponential backoff on transient errors.
# Returns the httr2 response on success, NULL after exhausting retries or on
# a non-transient error.
fetch_with_retry <- function(req, max_attempts = 6L) {
  backoff_secs    <- c(30, 60, 120, 240, 480, 600)
  transient_codes <- c(429L, 500L, 502L, 503L, 504L)

  for (attempt in seq_len(max_attempts)) {

    resp <- tryCatch(
      req_perform(req),
      error = function(e) structure(list(msg = conditionMessage(e)), class = "fetch_error")
    )

    # ---- network-level error (no response at all) --------------------------
    if (inherits(resp, "fetch_error")) {
      sleep_s <- backoff_secs[min(attempt, length(backoff_secs))]
      cat(sprintf("    [retry %d/%d] network error: %s — waiting %ds\n",
                  attempt, max_attempts, resp$msg, sleep_s))
      if (attempt < max_attempts) { Sys.sleep(sleep_s); next } else return(NULL)
    }

    status <- resp_status(resp)

    # ---- success ------------------------------------------------------------
    if (status == 200L) return(resp)

    # ---- transient HTTP error -----------------------------------------------
    if (status %in% transient_codes) {
      sleep_s <- backoff_secs[min(attempt, length(backoff_secs))]
      cat(sprintf("    [retry %d/%d] HTTP %d — waiting %ds\n",
                  attempt, max_attempts, status, sleep_s))
      if (attempt < max_attempts) { Sys.sleep(sleep_s); next } else return(NULL)
    }

    # ---- non-transient HTTP error -------------------------------------------
    cat(sprintf("    Non-transient HTTP %d — skipping page.\n", status))
    return(NULL)
  }

  NULL
}

# Parse one API response into a tidy tibble row per item.
parse_items <- function(items, type_label) {
  lapply(items, function(item) {
    if (type_label == "post") {
      tibble(
        id          = as.character(item$id          %||% NA_character_),
        type        = "post",
        subreddit   = as.character(item$subreddit   %||% NA_character_),
        author      = as.character(item$author      %||% NA_character_),
        title       = as.character(item$title       %||% NA_character_),
        text        = as.character(item$selftext     %||% NA_character_),
        score       = as.integer(  item$score       %||% NA_integer_),
        comments    = as.integer(  item$num_comments %||% NA_integer_),
        created_utc = as.integer(  item$created_utc %||% NA_integer_)
      )
    } else {
      tibble(
        id          = as.character(item$id          %||% NA_character_),
        type        = "comment",
        subreddit   = as.character(item$subreddit   %||% NA_character_),
        author      = as.character(item$author      %||% NA_character_),
        title       = "",
        text        = as.character(item$body        %||% NA_character_),
        score       = as.integer(  item$score       %||% NA_integer_),
        comments    = 0L,
        created_utc = as.integer(  item$created_utc %||% NA_integer_)
      )
    }
  })
}

# =============================================================================
# Core pull function — one (term x endpoint x window) with full pagination
# =============================================================================

pull_items <- function(term, endpoint_url, type_label,
                       after_ts, before_ts, window_name, group_label) {

  cat(sprintf("\n  [%s | %-9s | %-7s] q = \"%s\"\n",
              window_name, type_label, group_label, term))

  after_cursor <- after_ts
  all_rows     <- list()
  page         <- 0L

  repeat {
    page <- page + 1L

    req <- request(endpoint_url) |>
      req_url_query(
        q         = term,
        after     = after_cursor,
        before    = before_ts,
        size      = 100L,
        sort      = "asc",
        sort_type = "created_utc"
      ) |>
      req_timeout(30) |>
      req_headers("User-Agent" = "coke-zero-did-study/1.0 (academic research)")

    resp <- fetch_with_retry(req)

    if (is.null(resp)) {
      cat(sprintf("    page %d: abandoned after retries.\n", page))
      break
    }

    parsed <- tryCatch(
      resp_body_json(resp, simplifyVector = FALSE),
      error = function(e) {
        cat(sprintf("    page %d: JSON parse error — %s\n", page, conditionMessage(e)))
        NULL
      }
    )
    if (is.null(parsed)) break

    items <- parsed$data
    n     <- length(items)

    if (is.null(items) || n == 0L) {
      cat(sprintf("    page %d: 0 items — done.\n", page))
      break
    }

    rows     <- parse_items(items, type_label)
    page_tbl <- bind_rows(rows)
    cat(sprintf("    page %d: %d items\n", page, nrow(page_tbl)))
    all_rows <- c(all_rows, list(page_tbl))

    last_ts <- max(page_tbl$created_utc, na.rm = TRUE)
    if (is.na(last_ts) || last_ts <= after_cursor) {
      cat("    cursor did not advance — stopping.\n")
      break
    }
    after_cursor <- last_ts

    Sys.sleep(1.5)
  }

  total <- sum(vapply(all_rows, nrow, integer(1L)))
  cat(sprintf("  => %d items total for \"%s\" / %s / %s\n",
              total, term, type_label, window_name))

  if (total == 0L) return(NULL)

  bind_rows(all_rows) |>
    mutate(term = term, group = group_label, window = window_name)
}

# =============================================================================
# Main loop
# =============================================================================

t_start      <- proc.time()
all_data     <- list()
window_names <- names(windows)

for (w_idx in seq_along(window_names)) {
  win_name <- window_names[[w_idx]]
  win      <- windows[[win_name]]

  cat(sprintf("\n%s\n======== Window: %s ========\n%s\n",
              strrep("=", 60), win_name, strrep("=", 60)))

  term_groups <- list(
    list(terms = treatment_terms, group = "treatment"),
    list(terms = control_terms,   group = "control")
  )

  for (tg in term_groups) {
    for (term in tg$terms) {
      for (ep_name in names(endpoints)) {
        chunk <- pull_items(
          term         = term,
          endpoint_url = endpoints[[ep_name]],
          type_label   = ep_name,
          after_ts     = win$after,
          before_ts    = win$before,
          window_name  = win_name,
          group_label  = tg$group
        )
        if (!is.null(chunk)) all_data <- c(all_data, list(chunk))
      }
    }
  }

  if (w_idx < length(window_names)) {
    cat("\n--- 60-second pause between windows ---\n")
    Sys.sleep(60)
  }
}

# =============================================================================
# Combine, deduplicate, write
# =============================================================================

cat(sprintf("\n%s\nFinalising...\n%s\n", strrep("-", 60), strrep("-", 60)))

if (length(all_data) == 0L) {
  stop("No data collected. Check your internet connection and the PullPush API status.")
}

combined <- bind_rows(all_data) |>
  distinct(id, type, .keep_all = TRUE)

cat(sprintf("Unique records after deduplication: %d\n\n", nrow(combined)))

print(
  combined |>
    count(window, group, type) |>
    arrange(window, group, type)
)

write_csv(combined, output_path)
cat(sprintf("\nOutput written to:\n  %s\n", output_path))

elapsed <- proc.time() - t_start
cat(sprintf("\nTotal wall-clock time: %.1f minutes\n", elapsed["elapsed"] / 60))
