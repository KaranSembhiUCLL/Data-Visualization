# ---------------------------------------------------------------------------
# added.R - "How does it work in practice when a new food is added?"
#   1. new foods (typed in or scanned) are checked at once against all
#      approved foods, with the same model and the same rules, and join the
#      list of foods to check. They are saved in added_foods.csv.
#   2. online values: the app looks up new foods on Open Food Facts in the
#      background (fetch_online.R) and saves them in online_values.rds, so the
#      dietitian sees them the next time the app is used.
# ---------------------------------------------------------------------------

ADDED_FILE  <- "added_foods.csv"
ONLINE_FILE <- "online_values.rds"
TEXT_FIELDS <- c("name", "brands", "barcode", "categories", "remarks")
NUM_FIELDS  <- c("energy", "protein", "fat", "saturated_fatty_acid", "carbohydrates",
                 "sugar", "dietary_fiber", "salt", "categories")

# one cleaned row, built with the same functions as the Excel files (R/clean.R)
make_row <- function(d, dataset, id, values) {
  r <- d[1, , drop = FALSE]
  for (cn in names(r)) if (!is.list(r[[cn]])) r[[cn]] <- r[[cn]][NA_integer_]
  for (k in intersect(names(values), names(r))) {
    v <- values[[k]]
    r[[k]] <- if (is.numeric(r[[k]])) suppressWarnings(as.numeric(v)) else if (is.na(v) || !nzchar(trimws(v))) NA_character_ else trimws(v)
  }
  r$id <- id; r$active <- 0L
  r$cat_list <- split_categories(r$categories)
  if (dataset == "text") {
    r$name_norm <- normalise_text(r$name); r$brand_norm <- normalise_text(r$brands)
    r$remarks_norm <- normalise_text(r$remarks)
    if ("name_search" %in% names(r)) r$name_search <- r$name_norm
    if ("brands_search" %in% names(r)) r$brands_search <- r$brand_norm
    r$barcode_list <- split_barcodes(r$barcode)
    r$label <- ifelse(is.na(r$brands), r$name, paste0(r$name, " · ", r$brands))
  } else {
    r$salt_filled <- r$salt
    r$label <- sprintf("%s · %s kcal", id, ifelse(is.na(r$energy), "?", round(r$energy)))
  }
  r
}

next_id <- function(d, dataset) {
  n <- suppressWarnings(max(as.integer(substring(d$id, 2)), na.rm = TRUE))
  sprintf("%s%04d", if (dataset == "text") "T" else "N", n + 1)
}

# score new rows against the approved foods (the same code as for the Excel files)
score_rows <- function(d, rows, dataset, model) {
  both <- rbind(rows, d[d$active == 1, ])
  s <- if (dataset == "text") text_similarity(both, model) else numeric_similarity(both)
  s$best <- best_matches(s); s$shared <- NULL
  s
}

# adds rows to DATA and SIM (globals) so every output sees them
add_rows <- function(dataset, rows) {
  s <- score_rows(DATA[[dataset]], rows, dataset, MODEL)
  DATA[[dataset]] <<- rbind(DATA[[dataset]], rows)
  S <- SIM[[dataset]]
  S$score <- rbind(S$score, s$score)
  if (!is.null(S$barcode)) S$barcode <- rbind(S$barcode, s$barcode)
  S$best <- rbind(S$best, s$best)
  SIM[[dataset]] <<- S
  if (dataset == "numeric") {
    QUALITY <<- quality_issues(DATA$numeric)
    WRONG_IDS <<- unique(QUALITY$id[QUALITY$severity %in% c("Impossible", "Suspicious")])
  }
  invisible(rows$id)
}

load_added <- function() {
  if (!file.exists(ADDED_FILE)) return(NULL)
  tryCatch(utils::read.csv(ADDED_FILE, colClasses = "character"), error = function(e) NULL)
}
save_added <- function(dataset, id, values) {
  old <- load_added()
  row <- as.data.frame(c(list(dataset = dataset, id = id, time = format(Sys.time(), "%Y-%m-%d %H:%M")),
                         as.list(values[intersect(names(values), c(TEXT_FIELDS, NUM_FIELDS))])),
                       stringsAsFactors = FALSE)
  bind <- function(a, b) { for (cn in setdiff(names(b), names(a))) a[[cn]] <- NA_character_
                           for (cn in setdiff(names(a), names(b))) b[[cn]] <- NA_character_
                           rbind(a, b[names(a)]) }
  all <- if (is.null(old)) row else bind(old, row)
  utils::write.csv(all, ADDED_FILE, row.names = FALSE)
}
# at start-up: put back the foods that were added before
restore_added <- function() {
  a <- load_added(); if (is.null(a) || !nrow(a)) return(invisible())
  for (ds in c("text", "numeric")) {
    x <- a[a$dataset == ds & !(a$id %in% DATA[[ds]]$id), , drop = FALSE]
    if (!nrow(x)) next
    rows <- do.call(rbind, lapply(seq_len(nrow(x)), function(i)
      make_row(DATA[[ds]], ds, x$id[i], as.list(x[i, setdiff(names(x), c("dataset", "id", "time")), drop = FALSE]))))
    add_rows(ds, rows)
  }
}

# ---- online values ----------------------------------------------------------
# list: id -> list(res = lookup result or NULL (= nothing found), time = "...")
read_online <- function() {
  if (!file.exists(ONLINE_FILE)) return(list())
  tryCatch(readRDS(ONLINE_FILE), error = function(e) list())
}
save_online <- function(id, res) {
  o <- read_online()                      # read again: the background job may have written
  o[[id]] <- list(res = res, time = format(Sys.time(), "%Y-%m-%d %H:%M"))
  tmp <- paste0(ONLINE_FILE, ".tmp"); saveRDS(o, tmp); file.rename(tmp, ONLINE_FILE)
}
online_found <- function(o) names(o)[vapply(o, function(x) !is.null(x$res), logical(1))]

# is the background job busy? (the lock file holds its process id)
fetch_running <- function(lock = "online_fetch.lock") {
  if (!file.exists(lock)) return(FALSE)
  pid <- suppressWarnings(as.integer(readLines(lock, warn = FALSE)[1]))
  alive <- !is.na(pid) && isTRUE(tools::pskill(pid, 0))     # signal 0 = only "are you there?"
  if (!alive) unlink(lock)                                   # left over from a job that was stopped
  alive
}

# Starts fetch_online.R in the background (its own R process), unless it is
# already running or there is nothing left to look up.
start_online_fetch <- function() {
  if (nzchar(Sys.getenv("FOODCHECK_NO_FETCH"))) return(invisible(FALSE))
  if (fetch_running()) return(invisible(FALSE))
  todo <- setdiff(DATA$text$id[DATA$text$active == 0], names(read_online()))
  if (!length(todo)) return(invisible(FALSE))
  system2(file.path(R.home("bin"), "Rscript"), "fetch_online.R", wait = FALSE,
          stdout = "online_fetch.log", stderr = "online_fetch.log")
  invisible(TRUE)
}
