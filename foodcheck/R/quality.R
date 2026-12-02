# ---------------------------------------------------------------------------
# quality.R - missing or impossible nutritional values (numeric file)
# Every problem gets a plain sentence that a dietitian (or a child) gets.
# ---------------------------------------------------------------------------

# Nutrients a label must have (EU "big 7"). Starch, fibre and sodium are
# optional on labels, so a missing value there is not an error.
REQUIRED <- c("energy", "fat", "saturated_fatty_acid", "carbohydrates",
              "sugar", "protein", "salt")
GRAM_FIELDS <- c("protein", "fat", "saturated_fatty_acid", "carbohydrates",
                 "sugar", "starch", "dietary_fiber", "salt")

quality_issues <- function(d) {
  p <- d[d$active == 0, ]
  out <- list()
  add <- function(rows, nutrient, issue, severity, value = NA_real_) {
    if (!length(rows)) return()
    out[[length(out) + 1]] <<- data.frame(
      id = p$id[rows], nutrient = nutrient, value = value, issue = issue,
      severity = severity, stringsAsFactors = FALSE)
  }
  nm <- function(f) tolower(NUTRIENTS[[f]])
  for (f in REQUIRED) {
    miss <- if (f == "salt") is.na(p$salt_filled) else is.na(p[[f]])
    add(which(miss), f, "Missing", "Missing")
  }
  for (f in GRAM_FIELDS) {
    r <- which(p[[f]] > 100)
    add(r, f, sprintf("It says %s g of %s in 100 g of food. That can't be: 100 g of food can't hold more than 100 g of anything.",
                      fmt(p[[f]][r]), nm(f)), "Impossible", p[[f]][r])
  }
  r <- which(p$energy > 900)
  add(r, "energy", sprintf("It says %s kcal in 100 g. Even pure oil only has about 900.", fmt(p$energy[r], 0)),
      "Impossible", p$energy[r])
  r <- which(p$saturated_fatty_acid > p$fat + 0.1)
  add(r, "saturated_fatty_acid", "There is more saturated fat than fat. That can't be: saturated fat is a part of fat.",
      "Impossible", p$saturated_fatty_acid[r])
  r <- which(p$sugar > p$carbohydrates + 0.1)
  add(r, "sugar", "There is more sugar than carbs. That can't be: sugar is a part of carbs.",
      "Impossible", p$sugar[r])
  macro <- rowSums(cbind(p$protein, p$fat, p$carbohydrates, p$dietary_fiber, p$salt_filled), na.rm = TRUE)
  r <- which(macro > 105)
  add(r, "carbohydrates", sprintf("Everything together weighs %s g, but the food is only 100 g.", fmt(macro[r], 0)),
      "Impossible", macro[r])
  # energy check: 4 kcal/g protein & carbs, 9 fat, 2 fibre
  calc <- 4 * p$protein + 9 * p$fat + 4 * p$carbohydrates + 2 * ifelse(is.na(p$dietary_fiber), 0, p$dietary_fiber)
  gap <- abs(calc - p$energy)
  r <- which(!is.na(gap) & gap > 60 & gap > 0.25 * pmax(p$energy, calc))
  add(r, "energy", sprintf("It says %s kcal, but its fat, carbs and protein add up to about %s kcal.",
                           fmt(p$energy[r], 0), fmt(calc[r], 0)), "Suspicious", p$energy[r])
  if (!length(out)) {
    return(data.frame(id = character(), nutrient = character(), value = numeric(),
                      issue = character(), severity = character()))
  }
  res <- do.call(rbind, out)
  res$severity <- factor(res$severity, c("Impossible", "Suspicious", "Missing"))
  res[order(res$severity, res$id), ]
}
