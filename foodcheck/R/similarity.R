# ---------------------------------------------------------------------------
# similarity.R - one definition of "similar" per dataset
# Both return a list with a pending x active score matrix (0-1).
# ---------------------------------------------------------------------------

# TEXT dataset -------------------------------------------------------------
# score = 1                       if a barcode is shared (surely the same food)
#       = model probability       otherwise (see model.R), from:
#   name  = cosine similarity of character 3-grams (robust to word order and
#           small typos), best of the active product's name and French name
#   brand = Jaro-Winkler similarity (NA if a brand is missing)
#   category = do they share a category (unknown if one has none)
text_similarity <- function(d, model) {
  p <- d[d$active == 0, ]
  a <- d[d$active == 1, ]
  pn <- .nz(p$name_norm); an <- .nz(a$name_norm); ar <- .nz(a$remarks_norm)
  name_sim <- stringdist::stringsimmatrix(pn, an, method = "cosine", q = 3)
  rem_sim  <- stringdist::stringsimmatrix(pn, ar, method = "cosine", q = 3)
  name_sim[is.na(name_sim)] <- 0; rem_sim[is.na(rem_sim)] <- 0
  name_sim <- pmax(name_sim, rem_sim)

  # brand similarity on unique brands only (much cheaper), then expand
  ub_p <- unique(na.omit(p$brand_norm)); ub_a <- unique(na.omit(a$brand_norm))
  bsim_u <- stringdist::stringsimmatrix(ub_p, ub_a, method = "jw", p = 0.1)
  brand_sim <- matrix(NA_real_, nrow(p), nrow(a))
  ip <- match(p$brand_norm, ub_p); ia <- match(a$brand_norm, ub_a)
  okp <- which(!is.na(ip)); oka <- which(!is.na(ia))
  if (length(okp) && length(oka))   # (a single new food without a brand has nothing to compare)
    brand_sim[okp, oka] <- bsim_u[ip[okp], ia[oka], drop = FALSE]

  # category: shared / different / unknown
  a_unc <- vapply(a$cat_list, function(c) "Uncategorised" %in% c, logical(1))
  cat_missing <- matrix(as.numeric(a_unc), nrow(p), nrow(a), byrow = TRUE)
  cat_same <- matrix(0, nrow(p), nrow(a))
  for (i in seq_len(nrow(p))) {
    pc <- p$cat_list[[i]]
    if ("Uncategorised" %in% pc) { cat_missing[i, ] <- 1; next }
    cat_same[i, ] <- vapply(a$cat_list, function(c) any(c %in% pc), logical(1)) & !a_unc
  }

  score <- predict_match(model, name_sim, brand_sim, cat_same, cat_missing)

  # shared barcode = same product, whatever the name says
  code_owner <- rep(seq_len(nrow(a)), lengths(a$barcode_list))
  codes_a <- unlist(a$barcode_list)
  barcode_hit <- matrix(FALSE, nrow(p), nrow(a))
  for (i in seq_len(nrow(p))) {
    hits <- code_owner[codes_a %in% p$barcode_list[[i]]]
    if (length(hits)) barcode_hit[i, hits] <- TRUE
  }
  score[barcode_hit] <- 1

  dimnames(score) <- dimnames(barcode_hit) <- list(p$id, a$id)
  list(score = score, barcode = barcode_hit, pending_ids = p$id, active_ids = a$id)
}

# NUMERIC dataset ----------------------------------------------------------
# Nutrients are skewed (most salt values < 1 g, a few at 40 g), so every
# nutrient is log1p-transformed and divided by its spread among active
# products. Distance = root-mean-square difference over the nutrients both
# products have (at least MIN_SHARED). Similarity = exp(-distance), so
# identical profiles score 1 and the score halves at distance 0.69.
NUM_FEATURES <- c("energy", "protein", "fat", "saturated_fatty_acid",
                  "carbohydrates", "sugar", "dietary_fiber", "salt_filled")
MIN_SHARED <- 5

numeric_similarity <- function(d) {
  p <- d[d$active == 0, ]
  a <- d[d$active == 1, ]
  sumsq <- matrix(0, nrow(p), nrow(a)); n <- matrix(0L, nrow(p), nrow(a))
  for (f in NUM_FEATURES) {
    xa <- log1p(pmax(a[[f]], 0)); xp <- log1p(pmax(p[[f]], 0))
    s <- sd(xa, na.rm = TRUE)
    diff2 <- outer(xp / s, xa / s, "-")^2
    ok <- !is.na(diff2)
    sumsq[ok] <- sumsq[ok] + diff2[ok]
    n <- n + ok
  }
  dist <- sqrt(sumsq / pmax(n, 1))
  score <- exp(-dist)
  score[n < MIN_SHARED] <- 0
  dimnames(score) <- list(p$id, a$id)
  list(score = score, shared = n, pending_ids = p$id, active_ids = a$id)
}

# Best match per pending product
best_matches <- function(sim) {
  s <- sim$score
  j <- max.col(s, ties.method = "first")
  out <- data.frame(id = rownames(s), best_id = colnames(s)[j],
             best_score = s[cbind(seq_len(nrow(s)), j)],
             barcode_match = if (!is.null(sim$barcode)) rowSums(sim$barcode) > 0 else FALSE,
             comparable = TRUE, stringsAsFactors = FALSE)
  if (!is.null(sim$shared)) {
    # numeric: a product with fewer than MIN_SHARED nutrients cannot be compared
    out$comparable <- apply(sim$shared, 1, max) >= MIN_SHARED
    out$best_score[!out$comparable] <- NA
    out$best_id[!out$comparable] <- NA
  }
  out
}
