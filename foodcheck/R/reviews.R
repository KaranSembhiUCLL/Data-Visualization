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
