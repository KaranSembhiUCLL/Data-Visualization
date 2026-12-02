# ---------------------------------------------------------------------------
# quality.R - Q7: missing or impossible nutritional values (numeric file)
# ---------------------------------------------------------------------------

# Nutrients a label must have (EU "big 7"). Starch, fibre and sodium are
# optional on labels, so a missing value there is not an error.
REQUIRED <- c("energy", "fat", "saturated_fatty_acid", "carbohydrates",
              "sugar", "protein", "salt")
GRAM_FIELDS <- c("protein", "fat", "saturated_fatty_acid", "carbohydrates",
                 "sugar", "starch", "dietary_fiber", "salt")
QUALITY_LABELS <- c(Missing = "Missing", Suspicious = "Suspicious", Impossible = "Invalid")
QUALITY_TONES <- c(Missing = "verify", Suspicious = "suspicious", Impossible = "invalid")

quality_issues <- function(d) {
  p <- d[d$active == 0, ]
  out <- list()
  add <- function(rows, nutrient, issue, severity, value = NA_real_) {
    if (!length(rows)) return()
    out[[length(out) + 1]] <<- data.frame(
      id = p$id[rows], nutrient = nutrient, value = value, issue = issue,
      severity = severity, stringsAsFactors = FALSE)
  }
  for (f in REQUIRED) {
    miss <- is.na(p[[f]])
    if (f == "salt") miss <- is.na(p$salt_filled)
    add(which(miss), f, "Missing (required on EU labels)", "Missing")
  }
  for (f in c("energy", GRAM_FIELDS, "sodium")) {
    r <- which(p[[f]] < 0)
    add(r, f, "Negative nutrient value", "Impossible", p[[f]][r])
  }
  for (f in GRAM_FIELDS) {
    r <- which(p[[f]] > 100)
    add(r, f, "More than 100 g per 100 g", "Impossible", p[[f]][r])
  }
  r <- which(p$energy > 900)
  add(r, "energy", "Above 900 kcal (pure fat is ~900)", "Impossible", p$energy[r])
  r <- which(p$saturated_fatty_acid > p$fat + 0.1)
  add(r, "saturated_fatty_acid", "Saturated fat higher than total fat", "Impossible", p$saturated_fatty_acid[r])
  r <- which(p$sugar > p$carbohydrates + 0.1)
  add(r, "sugar", "Sugar higher than carbohydrates", "Impossible", p$sugar[r])
  macro <- rowSums(cbind(p$protein, p$fat, p$carbohydrates, p$dietary_fiber, p$salt_filled), na.rm = TRUE)
  r <- which(macro > 105)
  add(r, "carbohydrates", sprintf("Macros add up to %.0f g per 100 g", macro[r]), "Impossible", macro[r])
  # energy check: 4 kcal/g protein & carbs, 9 fat, 2 fibre
  calc <- 4 * p$protein + 9 * p$fat + 4 * p$carbohydrates + 2 * ifelse(is.na(p$dietary_fiber), 0, p$dietary_fiber)
  gap <- abs(calc - p$energy)
  r <- which(!is.na(gap) & gap > 60 & gap > 0.25 * pmax(p$energy, calc))
  add(r, "energy", sprintf("Energy %.0f kcal but macros give %.0f kcal", p$energy[r], calc[r]), "Suspicious", p$energy[r])
  if (!length(out)) {
    return(data.frame(id = character(), nutrient = character(), value = numeric(),
                      issue = character(), severity = character()))
  }
  res <- do.call(rbind, out)
  res$severity <- factor(res$severity, c("Impossible", "Suspicious", "Missing"))
  res[order(res$severity, res$id), ]
}

quality_overview <- function(flags) {
  affected <- unique(flags[c("id", "nutrient")])
  totals <- table(affected$nutrient)
  nutrients <- names(totals)[order(-as.integer(totals), NUTRIENTS[names(totals)])]
  by_issue <- unique(flags[c("id", "nutrient", "severity")])
  table(nutrient = factor(by_issue$nutrient, levels = nutrients),
        issue = factor(by_issue$severity, levels = names(QUALITY_LABELS)))
}

# ---- Text file: checks on the product details (one row per product and issue) ----
TEXT_ISSUES <- c(
  barcode_dup = "Same barcode as another new product",
  barcode_bad = "Barcode looks wrong",
  no_barcode  = "No barcode",
  no_brand    = "No brand",
  no_category = "No category",
  short_name  = "Very short name"
)
TEXT_ISSUE_TONES <- c(barcode_dup = "match", barcode_bad = "invalid", no_barcode = "verify",
                      no_brand = "verify", no_category = "neutral", short_name = "suspicious")

text_quality_issues <- function(d) {
  p <- d[d$active == 0, ]
  codes <- p$barcode_list
  has_code <- lengths(codes) > 0
  valid <- vapply(codes, function(x) any(nchar(x) %in% c(8, 12, 13, 14)), logical(1))
  shared <- unlist(codes)[duplicated(unlist(codes))]
  checks <- list(
    barcode_dup = vapply(codes, function(x) any(x %in% shared), logical(1)),
    barcode_bad = has_code & !valid,
    no_barcode = !has_code,
    no_brand = is.na(p$brands) | !nzchar(trimws(p$brands)),
    no_category = vapply(p$cat_list, function(x) all(x == "Uncategorised"), logical(1)),
    short_name = !is.na(p$name) & nchar(gsub("[^[:alpha:]]", "", p$name)) < 4)
  out <- do.call(rbind, lapply(names(checks), function(k)
    if (any(checks[[k]])) data.frame(id = p$id[checks[[k]]], issue = k, stringsAsFactors = FALSE)))
  if (is.null(out)) data.frame(id = character(), issue = character()) else out
}
