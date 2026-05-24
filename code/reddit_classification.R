library(tidyverse)
library(httr2)
library(here)
if (!requireNamespace("furrr", quietly = TRUE)) install.packages("furrr")
library(furrr)

# ── Config ─────────────────────────────────────────────────────────────────────
tiny_mode  <- TRUE   # TRUE = run on 5 rows only; FALSE = full production run
test_mode  <- TRUE
N_WORKERS  <- 9
MAX_CHARS  <- 1500
BATCH_SIZE <- 1000

input_path  <- here("data", "coke_pepsi_reddit_trimmed.csv")
output_path <- here("data", "coke_pepsi_reddit_extracted.csv")
test_path   <- here("data", "reddit_extracted_test500.csv")
active_out  <- if (test_mode) test_path else output_path

# ── API key ────────────────────────────────────────────────────────────────────
api_key <- Sys.getenv("OPENAI_API_KEY")
if (nchar(api_key) == 0) stop("OPENAI_API_KEY not set. Run readRenviron('~/.Renviron').")

# ── Load corpus ────────────────────────────────────────────────────────────────
corpus <- read_csv(input_path, show_col_types = FALSE)

if (tiny_mode) {
  set.seed(7)
  corpus <- corpus |>
    filter(str_detect(tolower(text), "hate|terrible|awful|disgusting|gross|changed|reformul|tastes? (bad|different|worse|off)|ruined|too sweet")) |>
    slice_sample(n = 50)
  cat(sprintf("Mode: TINY | Rows: %d\n", nrow(corpus)))
} else if (test_mode) {
  set.seed(42)
  corpus <- slice_sample(corpus, n = min(500, nrow(corpus)))
  cat(sprintf("Mode: TEST-500 | Rows: %d | Output: %s\n", nrow(corpus), active_out))
} else {
  cat(sprintf("Mode: FULL | Rows: %d | Output: %s\n", nrow(corpus), active_out))
}

# ── Tiny mode: classify 5 rows directly and print, then stop ──────────────────
if (tiny_mode) {
  log_path <- here("data", "tiny_mode_log.txt")
  sink(log_path, split = TRUE)  # split = TRUE: output goes to both console and file

  corpus <- corpus |> mutate(is_complaint = NA, complaint_subject = NA_character_)
  t0 <- proc.time()
  for (i in seq_len(nrow(corpus))) {
    res <- classify_complaint(corpus$text[[i]], corpus$group[[i]])
    corpus$is_complaint[[i]]      <- res$is_complaint
    corpus$complaint_subject[[i]] <- res$complaint_subject
    cat(sprintf("--- Row %d ---\nTEXT:\n%s\nis_complaint:      %s\ncomplaint_subject: %s\n\n",
                i, corpus$text[[i]], res$is_complaint, res$complaint_subject))
  }
  cat(sprintf("Done in %.1f s\n", (proc.time() - t0)[["elapsed"]]))

  sink()  # close log
  cat(sprintf("Log saved to: %s\n", log_path))
  stop("tiny_mode complete — set tiny_mode <- FALSE to run full pipeline.", call. = FALSE)
}

# ── Initialize output columns ──────────────────────────────────────────────────
corpus <- corpus |>
  mutate(is_complaint = NA, complaint_subject = NA_character_)

# ── Checkpoint: load already-classified rows ───────────────────────────────────
if (file.exists(active_out)) {
  ckpt <- read_csv(active_out, show_col_types = FALSE) |>
    filter(!is.na(is_complaint)) |>
    select(id, is_complaint, complaint_subject)

  corpus <- corpus |>
    left_join(ckpt, by = "id", suffix = c("", "_ckpt")) |>
    mutate(
      is_complaint      = coalesce(is_complaint_ckpt,      is_complaint),
      complaint_subject = coalesce(complaint_subject_ckpt, complaint_subject)
    ) |>
    select(-ends_with("_ckpt"))

  cat(sprintf("Checkpoint loaded: %d already classified, %d remaining\n",
              sum(!is.na(corpus$is_complaint)),
              sum(is.na(corpus$is_complaint))))
}

# ── Pre-fill junk rows (no API call) ──────────────────────────────────────────
junk_mask <- is.na(corpus$text) |
             str_trim(corpus$text) %in% c("[removed]", "[deleted]", "") |
             nchar(str_trim(coalesce(corpus$text, ""))) < 10

newly_junk <- junk_mask & is.na(corpus$is_complaint)
corpus$is_complaint[newly_junk]      <- FALSE
corpus$complaint_subject[newly_junk] <- "none"
cat(sprintf("Pre-filled %d junk rows as non-complaints (no API call)\n", sum(newly_junk)))

# ── Rows still needing classification ─────────────────────────────────────────
to_do_idx <- which(is.na(corpus$is_complaint))
cat(sprintf("Rows queued for API: %d\n", length(to_do_idx)))

# ── Cost estimate ──────────────────────────────────────────────────────────────
if (length(to_do_idx) > 0) {
  n       <- length(to_do_idx)
  avg_tok <- mean(nchar(corpus$text[to_do_idx]), na.rm = TRUE) / 4
  est_cost <- (n * (avg_tok + 800)) / 1e6 * 0.25 +
              (n * 30)              / 1e6 * 2.00
  cat(sprintf(
    "Cost estimate: %d rows | avg input ~%.0f tok | ~$%.4f\n",
    n, avg_tok + 800, est_cost
  ))
  go <- readline("Proceed? (y/n): ")
  if (tolower(trimws(go)) != "y") stop("Run aborted by user.")
}

# ── Shared objects ─────────────────────────────────────────────────────────────
system_prompt <- paste0(
  "You are a sentiment classifier for beverage product complaints. ",
  "A complaint is any negative opinion or criticism directed specifically at the focal beverage. ",
  "Neutral mentions, recipes, factual questions, ingredient lists, and praise of other brands ",
  "do NOT count. If in doubt, classify as not a complaint."
)

complaint_schema <- list(
  type = "json_schema",
  json_schema = list(
    name   = "complaint_response",
    strict = TRUE,
    schema = list(
      type       = "object",
      properties = list(
        is_complaint      = list(type = "boolean"),
        complaint_subject = list(type = "string")
      ),
      required             = list("is_complaint", "complaint_subject"),
      additionalProperties = FALSE
    )
  )
)

# ── Classify function ──────────────────────────────────────────────────────────
classify_complaint <- function(text, group) {
  beverage <- if (group == "treatment") "Coke Zero" else "Pepsi Zero/Max"
  delays   <- c(30, 60, 120, 240, 480, 480)

  for (attempt in seq_along(delays)) {
    result <- tryCatch({
      resp <-
        request("https://api.openai.com/v1/chat/completions") |>
        req_headers(Authorization = paste("Bearer", api_key)) |>
        req_body_json(list(
          model       = "gpt-4o-mini",
          temperature = 0,
          messages = list(
            list(role = "system", content = system_prompt),
            list(role = "user",   content = paste0(
              "Focal beverage: ", beverage, "\n\n",
              "Step 1 — Determine is_complaint:\n",
              "Set is_complaint = TRUE if the post contains a negative opinion or criticism directed specifically at the focal beverage.\n",
              "Set is_complaint = FALSE for neutral mentions, recipes, factual questions, ingredient lists, or praise of other brands.\n",
              "is_complaint is determined solely by the sentiment — do NOT let complaint_subject extraction influence this label.\n\n",
              "Step 2 — Extract complaint_subject:\n",
              "- If is_complaint = TRUE: extract the shortest, most concise verbatim phrase from the post text that captures the core problem. Do not extract full sentences. Do not paraphrase.\n",
              "- If is_complaint = TRUE but no clean verbatim phrase exists, set complaint_subject = \"none\".\n",
              "- If is_complaint = FALSE, set complaint_subject = \"none\".\n\n",
              "Text: ", str_trunc(text, MAX_CHARS, ellipsis = "")
            ))
          ),
          response_format = complaint_schema
        )) |>
        req_timeout(45) |>
        req_error(is_error = \(r) FALSE) |>
        req_perform()

      status <- resp_status(resp)

      if (status %in% c(429L, 500L, 502L, 503L, 504L)) {
        Sys.sleep(delays[attempt])
        NULL
      } else if (status == 200L) {
        jsonlite::fromJSON(resp_body_json(resp)$choices[[1]]$message$content)
      } else {
        list(is_complaint = NA, complaint_subject = "none")
      }
    }, error = function(e) {
      Sys.sleep(delays[attempt])
      NULL
    })

    if (!is.null(result)) return(result)
  }

  list(is_complaint = NA, complaint_subject = "none")
}

# ── Parallel batch loop with checkpointing ─────────────────────────────────────
if (length(to_do_idx) > 0) {
  plan(multisession, workers = N_WORKERS)
  t0 <- proc.time()

  batch_starts <- seq(1, length(to_do_idx), by = BATCH_SIZE)
  n_batches    <- length(batch_starts)

  for (bi in seq_along(batch_starts)) {
    start <- batch_starts[bi]
    end   <- min(start + BATCH_SIZE - 1, length(to_do_idx))
    idx   <- to_do_idx[start:end]

    cat(sprintf("[Batch %d/%d] classifying rows %d–%d of queue...\n",
                bi, n_batches, start, end))

    batch_results <- future_map2(
      corpus$text[idx], corpus$group[idx], classify_complaint,
      .options = furrr_options(seed = TRUE)
    )

    corpus$is_complaint[idx]      <- map_lgl(batch_results, \(x) x$is_complaint      %||% NA)
    corpus$complaint_subject[idx] <- map_chr(batch_results, \(x) x$complaint_subject %||% NA_character_)

    write_csv(corpus, active_out)
    cat(sprintf("[Batch %d/%d] done — %d/%d total classified\n",
                bi, n_batches, sum(!is.na(corpus$is_complaint)), nrow(corpus)))
  }

  plan(sequential)
}

# ── Retry pass for any remaining NA rows ───────────────────────────────────────
failed_idx <- which(is.na(corpus$is_complaint))

if (length(failed_idx) > 0) {
  cat(sprintf("\nRetry pass: %d failed rows...\n", length(failed_idx)))

  plan(multisession, workers = N_WORKERS)

  retry_results <- future_map2(
    corpus$text[failed_idx], corpus$group[failed_idx], classify_complaint,
    .options = furrr_options(seed = TRUE)
  )

  plan(sequential)

  corpus$is_complaint[failed_idx]      <- map_lgl(retry_results, \(x) x$is_complaint      %||% NA)
  corpus$complaint_subject[failed_idx] <- map_chr(retry_results, \(x) x$complaint_subject %||% NA_character_)

  recovered <- sum(!is.na(corpus$is_complaint[failed_idx]))
  cat(sprintf("Retry recovered %d / %d failed rows\n", recovered, length(failed_idx)))

  write_csv(corpus, active_out)
}

# ── Test mode failure guard ────────────────────────────────────────────────────
if (test_mode) {
  fail_rate <- sum(is.na(corpus$is_complaint)) / nrow(corpus)
  if (fail_rate > 0.05) {
    stop(sprintf(
      paste0("Failure rate %.1f%% exceeds 5%% threshold. ",
             "Debug before running full corpus."),
      fail_rate * 100
    ))
  }
}

# ── Spot check: 20 random complaints ──────────────────────────────────────────
complaints <- corpus |> filter(is_complaint == TRUE)
if (nrow(complaints) > 0) {
  cat("\n── Spot check: 20 random complaints ──\n")
  set.seed(99)
  complaints |>
    slice_sample(n = min(20, nrow(complaints))) |>
    select(text, complaint_subject) |>
    print(width = Inf)
}

# ── Final summary ──────────────────────────────────────────────────────────────
elapsed      <- (proc.time() - t0)[["elapsed"]]
n_total      <- nrow(corpus)
n_complaints <- sum(corpus$is_complaint == TRUE,  na.rm = TRUE)
n_not        <- sum(corpus$is_complaint == FALSE, na.rm = TRUE)
n_failed     <- sum(is.na(corpus$is_complaint))
n_quoted     <- sum(corpus$is_complaint == TRUE & nchar(corpus$complaint_subject) > 0, na.rm = TRUE)
n_classified <- n_complaints + n_not
avg_tok      <- mean(nchar(corpus$text), na.rm = TRUE) / 4
actual_cost  <- (n_classified * (avg_tok + 800)) / 1e6 * 0.25 +
                (n_classified * 30)              / 1e6 * 2.00

cat("\n══ Run complete ══════════════════════════════\n")
cat(sprintf("  Total rows:              %d\n",      n_total))
cat(sprintf("  Complaints (TRUE):       %d\n",      n_complaints))
cat(sprintf("  Non-complaints (FALSE):  %d\n",      n_not))
cat(sprintf("  Failed / NA:             %d\n",      n_failed))
cat(sprintf("  Complaint share:         %.1f%%\n",  100 * n_complaints / max(n_classified, 1)))
cat(sprintf("  With quote extracted:    %d\n",      n_quoted))
cat(sprintf("  Wall-clock time:         %.1f s\n",  elapsed))
cat(sprintf("  Actual cost estimate:    ~$%.4f\n",  actual_cost))
cat(sprintf("  Output saved to:         %s\n",      active_out))
