# ---------------------------------------------------------------------------
# helpers.R - small helpers for the dashboard: words, numbers, decisions file
# ---------------------------------------------------------------------------

fmt <- function(x, d = 1) ifelse(is.na(x), "—", formatC(x, format = "f", digits = d, big.mark = ","))
pct <- function(x) ifelse(is.na(x), "—", paste0(round(100 * x), "%"))
esc <- function(x) htmltools::htmlEscape(ifelse(is.na(x), "", x))
cap <- function(x) ifelse(is.na(x) | x == "", x, paste0(toupper(substr(x, 1, 1)), substring(x, 2)))

# What the app thinks, in plain words (status) and what the dietitian did (decision)
STATUS <- list(
  copy  = list(label = "Could be a copy",    icon = "\U0001F4CB", tile = "Could be a copy"),
  new   = list(label = "Looks new",          icon = "✨",     tile = "New foods"),
  wrong = list(label = "Numbers look wrong", icon = "⚠️", tile = "Wrong numbers"),
  info  = list(label = "Not enough info",    icon = "❓",     tile = "Not enough info")
)
DECISION <- c(copy = "Same food – copied its values", new = "New food – added", wrong = "Wrong – removed")

# Readable name of a product (numeric products have no name, only numbers)
food_title <- function(d, ids, dataset) {
  r <- d[match(ids, d$id), ]
  if (dataset == "text") ifelse(is.na(r$name), "(no name)", r$name)
  else paste0("Food ", sub("^N0*", "#", r$id), " · ", ifelse(is.na(r$energy), "? kcal", paste0(round(r$energy), " kcal")))
}
food_sub <- function(d, ids, dataset) {
  r <- d[match(ids, d$id), ]
  if (dataset == "text") return(ifelse(is.na(r$brands), "no brand", r$brands))
  shelf <- vapply(r$cat_list, function(c) if ("Uncategorised" %in% c) "no shelf" else cap(c[1]), "")
  g <- function(v, w) ifelse(is.na(v), paste0("? ", w), paste0(fmt(v, 0), " g ", w))
  paste(shelf, g(r$protein, "protein"), g(r$fat, "fat"), g(r$carbohydrates, "carbs"), sep = " · ")
}

# Decisions are saved in decisions.csv, so work is not lost when the app closes.
DECISIONS_FILE <- "decisions.csv"
empty_decisions <- function() data.frame(dataset = character(), id = character(), decision = character(),
                                         match_id = character(), time = character(), stringsAsFactors = FALSE)
load_decisions <- function() {
  if (!file.exists(DECISIONS_FILE)) return(empty_decisions())
  d <- tryCatch(utils::read.csv(DECISIONS_FILE, colClasses = "character"), error = function(e) empty_decisions())
  if (!all(names(empty_decisions()) %in% names(d))) return(empty_decisions())
  d[names(empty_decisions())]
}
save_decisions <- function(d) utils::write.csv(d, DECISIONS_FILE, row.names = FALSE)

# D3 output helpers (JS side in www/charts.js)
d3Output <- function(id, kind, height = "320px") {
  shiny::div(id = id, class = paste0("d3-", kind), style = paste0("width:100%;height:", height))
}
renderD3 <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  func <- shiny::exprToFunction(expr, env, quoted = TRUE)
  shiny::createRenderFunction(func, function(value, session, name, ...) value)
}

# Progress ring (inline SVG), like the calorie ring in a food diary app
ring_svg <- function(done, total, size = 150, stroke = 13) {
  r <- (size - stroke) / 2; c <- 2 * pi * r
  f <- if (total > 0) done / total else 0
  sprintf(paste0(
    '<svg class="ring" viewBox="0 0 %1$d %1$d" width="%1$d" height="%1$d" role="img" aria-label="%5$d of %6$d checked">',
    '<circle cx="%2$.1f" cy="%2$.1f" r="%3$.1f" class="ring-bg" stroke-width="%7$d"/>',
    '<circle cx="%2$.1f" cy="%2$.1f" r="%3$.1f" class="ring-fg" stroke-width="%7$d" stroke-dasharray="%4$.2f %8$.2f" transform="rotate(-90 %2$.1f %2$.1f)"/>',
    '<text x="50%%" y="47%%" class="ring-num">%9$d</text><text x="50%%" y="64%%" class="ring-lab">left to check</text></svg>'),
    size, size / 2, r, c * f, done, total, stroke, c, total - done)
}

# "How strict?" -> the score from which a product counts as a copy
STRICTNESS <- list(
  # model probability; normal = same false-alarm rate as the old 0.8 rule
  text    = c(easy = 0.20, normal = 0.35, strict = 0.50),
  numeric = c(easy = 0.90, normal = 0.95, strict = 0.98)    # nutrient likeness
)

# Heavy results are saved in cache/ and reused while the data and code stay the same.
cached <- function(name, depends, expr) {
  key <- substr(paste(tools::md5sum(depends), collapse = ""), 1, 400)
  key <- digest_key(key)
  dir.create("cache", showWarnings = FALSE)
  path <- file.path("cache", paste0(name, "_", key, ".rds"))
  if (file.exists(path)) return(readRDS(path))
  old <- list.files("cache", paste0("^", name, "_.*\\.rds$"), full.names = TRUE)
  unlink(old)
  value <- force(expr)
  saveRDS(value, path)
  value
}
digest_key <- function(s) {
  f <- tempfile(); writeLines(s, f); on.exit(unlink(f))
  substr(unname(tools::md5sum(f)), 1, 12)
}

# ---- "Why does the app think this?" (text file) ----------------------------
# The model is a plain sum, so we can show it as points (x10 to get round numbers):
#   points = 10 x weight x clue      chance = plogis(start + total / 10)
# Same clues as R/model.R pair_features() / R/similarity.R, so the sum matches the score.
match_points <- function(model, P, C) {
  b <- model$coef
  sim <- function(x, y, ...) { s <- stringdist::stringsim(.nz(x), .nz(y), ...); ifelse(is.na(s), 0, s) }
  name <- max(sim(P$name_norm, C$name_norm, method = "cosine", q = 3),
              sim(P$name_norm, C$remarks_norm, method = "cosine", q = 3))
  brand <- if (is.na(P$brand_norm) || is.na(C$brand_norm)) NA
           else stringdist::stringsim(P$brand_norm, C$brand_norm, method = "jw", p = 0.1)
  cats <- c(P$cat_list[[1]], C$cat_list[[1]])
  shelf <- if ("Uncategorised" %in% cats) NA else as.numeric(any(P$cat_list[[1]] %in% C$cat_list[[1]]))
  pts <- c(name  = 10 * b[["name"]] * name,
           brand = 10 * if (is.na(brand)) b[["brand_missing"]] else b[["brand"]] * brand,
           shelf = 10 * if (is.na(shelf)) b[["cat_missing"]] else b[["cat_same"]] * shelf)
  list(points = pts, clue = c(name = name, brand = brand, shelf = shelf),
       max = 10 * (b[["name"]] + b[["brand"]] + max(b[["cat_same"]], b[["cat_missing"]])),
       chance = unname(plogis(b[["(Intercept)"]] + sum(pts) / 10)))
}
points_needed <- function(model, th) 10 * (qlogis(th) - model$coef[["(Intercept)"]])

# ---- "Can we trust it?" -------------------------------------------------------
# Known copies = 117 pairs of approved foods with the same barcode.
# Scores are cross-validated (5 folds), so the model never saw the pair it scores.
model_proof <- function(model, th, old_th = 0.8) {
  now <- model$known >= th; old <- model$known_old >= old_th; n <- length(now)
  b <- sum(now & !old); c <- sum(!now & old)          # pairs where the two rules disagree
  ci <- stats::binom.test(sum(now), n)$conf.int
  list(n = n, found = sum(now), old = sum(old), lo = ci[1], hi = ci[2], b = b, c = c,
       p = if (b + c > 0) stats::binom.test(b, b + c)$p.value else 1,   # exact McNemar test
       fa = mean(model$false_alarm >= th), fa_old = mean(model$false_alarm_old >= old_th),
       n_neg = length(model$false_alarm))
}
p_words <- function(p) if (p < 0.001) "p < 0.001" else sprintf("p = %.2f", p)
