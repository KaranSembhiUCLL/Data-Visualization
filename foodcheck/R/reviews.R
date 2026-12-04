open_review_store <- function() {
  Sys.getenv("FOODCHECK_REVIEW_DIR", tools::R_user_dir("FoodCheck", "data"))
}

event_files <- function(store, dataset, kind) {
  list.files(file.path(store, dataset, kind), pattern = "\\.rds$", full.names = TRUE)
}

write_event <- function(store, dataset, item, kind, value) {
  stopifnot(dataset %in% c("text", "numeric"), grepl("^[A-Za-z0-9-]+$", item),
            kind %in% c("submission", "review", "enrichment", "fill"))
  created <- Sys.time()
  dir <- file.path(store, dataset, kind)
  if (kind == "enrichment") dir <- file.path(dir, item)
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(dir)) stop("Unable to create the local review directory.")
  tmp <- tempfile(pattern = ".pending-", tmpdir = dir)
  on.exit(unlink(tmp))
  saveRDS(list(item = item, kind = kind, value = value, date = created), tmp)
  if (kind %in% c("enrichment", "fill")) {  # several per product: one file per event, oldest first
    name <- paste0(format(created, "%Y%m%d%H%M%OS6", tz = "UTC"), "-", basename(tmp), ".rds")
    if (!file.rename(tmp, file.path(dir, name))) stop("Unable to save the nutrition proposal.")
    return(TRUE)
  }
  # Publish a complete event atomically. An existing item file wins a concurrent save.
  path <- file.path(dir, paste0(item, ".rds"))
  if (suppressWarnings(file.link(tmp, path))) return(TRUE)
  if (file.exists(path)) return(FALSE)
  stop("Unable to save the review event. Use a local drive that supports hard links.")
}

load_queue_changes <- function(store, dataset) {
  paths <- c(event_files(store, dataset, "submission"), event_files(store, dataset, "fill"),
             event_files(store, dataset, "review"))
  rows <- lapply(paths, readRDS)
  list(item = vapply(rows, `[[`, "", "item"), kind = vapply(rows, `[[`, "", "kind"),
       value = lapply(rows, `[[`, "value"))
}

latest_proposal <- function(store, dataset, item) {
  paths <- list.files(file.path(store, dataset, "enrichment", item), pattern = "\\.rds$", full.names = TRUE)
  if (!length(paths)) return(NULL)
  row <- readRDS(tail(paths, 1))
  list(values = row$value, date = format(row$date, "%Y-%m-%d", tz = "UTC"))
}

queue_data <- function(original, dataset, events) {
  d <- original
  for (row in events$value[events$kind == "submission"]) d <- rbind(d, row)
  # fields filled in from the online lookup (text file): latest value wins
  fills <- which(events$kind == "fill")
  if (length(fills)) {
    rows <- integer()
    for (i in fills) {
      row <- match(events$item[[i]], d$id)
      if (is.na(row)) next
      d[[events$value[[i]]$field]][row] <- events$value[[i]]$value
      rows <- c(rows, row)
    }
    rows <- unique(rows)
    if (length(rows) && dataset == "text") d[rows, ] <- prepare_text(d[rows, ])
  }
  reviews <- which(events$kind == "review")
  if (!length(reviews)) return(d)
  for (i in reviews) {
    review <- events$value[[i]]
    row <- match(events$item[[i]], d$id)
    if (is.na(row)) next
    if (review$outcome == "new") {
      d$active[row] <- 1L
      if (dataset == "numeric") {
        d[row, names(review$values)] <- as.list(review$values)
        d$salt_filled[row] <- if (is.na(d$salt[row])) d$sodium[row] / 400 else d$salt[row]
      }
    } else {
      d$active[row] <- NA_integer_
    }
  }
  d[!is.na(d$active), ]
}

# Everything done in the app (both datasets), newest first: one row per saved event.
HISTORY_ACTIONS <- c(submission = "Added submission", fill = "Filled in a field", enrichment = "Looked up online",
                     duplicate = "Linked as copy", new = "Accepted as new", reject = "Rejected")
work_history <- function(store, originals) {
  empty <- data.frame(time = as.POSIXct(character()), dataset = character(), product = character(), id = character(),
                      action = character(), details = character(), stringsAsFactors = FALSE)
  rows <- list()
  for (ds in names(originals)) {
    kinds <- c("submission", "fill", "review", "enrichment")
    paths <- c(unlist(lapply(kinds[1:3], function(k) event_files(store, ds, k))),
               list.files(file.path(store, ds, "enrichment"), pattern = "\\.rds$", full.names = TRUE, recursive = TRUE))
    if (!length(paths)) next
    events <- lapply(paths, readRDS)
    d <- originals[[ds]]
    subs <- Filter(function(e) e$kind == "submission", events)
    labels <- setNames(d$label, d$id)
    for (e in subs) labels[e$item] <- e$value$label %||% e$item
    title <- function(id) if (is.null(id) || is.na(id)) "" else unname(labels[id] %|NA|% id)
    for (e in events) {
      v <- e$value
      key <- if (e$kind == "review") v$outcome else e$kind
      details <- switch(key,
        duplicate = paste("Same as:", title(v$candidate)),
        reject = paste("Reason:", v$reason %||% ""),
        new = if (!is.null(v$source) && !is.na(v$source)) paste("Source:", v$source) else "",
        fill = sprintf("%s = %s", v$field, v$value),
        enrichment = if (is.list(v) && !is.null(v$url)) paste("Source:", v$url) else "",
        "")
      rows[[length(rows) + 1L]] <- data.frame(time = e$date, dataset = DATASET_LABELS[[ds]], product = title(e$item),
        id = e$item, action = unname(HISTORY_ACTIONS[key] %|NA|% key), details = details, stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(empty)
  out <- do.call(rbind, rows)
  out[order(out$time, decreasing = TRUE), , drop = FALSE]
}
DATASET_LABELS <- c(text = "Product details", numeric = "Nutrient profiles")
`%|NA|%` <- function(x, y) if (length(x) == 0 || is.na(x)) y else x

submitted_row <- function(original, dataset, values, category) {
  row <- original[NA_integer_, , drop = FALSE]
  row[, names(values)] <- as.list(values)
  row$categories <- category
  row$active <- 0L
  prefix <- if (dataset == "text") "TX" else "NX"
  row$id <- paste0(prefix, basename(tempfile(pattern = "-")))
  if (dataset == "text") prepare_text(row) else prepare_numeric(row)
}

check_nutrition <- function(values) {
  row <- as.data.frame(as.list(values))
  row$active <- 0L
  row$id <- "review"
  row$salt_filled <- if (is.na(row$salt)) row$sodium / 400 else row$salt
  flags <- quality_issues(row)
  flags[flags$severity %in% c("Impossible", "Missing"), ]
}
