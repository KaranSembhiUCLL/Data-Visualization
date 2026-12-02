# ---------------------------------------------------------------------------
# model.R - a model that LEARNS how much name, brand and category matter
# (text file only). Before, we picked the weights 0.8 / 0.2 ourselves.
#
# Examples to learn from (no manual labels needed):
#   duplicate     = pairs of active products that share a barcode (117)
#   not duplicate = for each of those products, the active products with the
#                   most similar name (or same brand) but a DIFFERENT barcode,
#                   plus random pairs.
# Model: logistic regression -> a probability "same product" between 0 and 1.
# ---------------------------------------------------------------------------

MODEL_FORMULA <- y ~ name + brand + brand_missing + cat_same + cat_missing

.nz <- function(x) ifelse(is.na(x), "", x)

# similarity features for pairs (i[k], j[k]) of rows of data frames A and B
pair_features <- function(A, i, B, j) {
  name <- pmax(
    stringdist::stringsim(.nz(A$name_norm[i]), .nz(B$name_norm[j]), method = "cosine", q = 3),
    stringdist::stringsim(.nz(A$name_norm[i]), .nz(B$remarks_norm[j]), method = "cosine", q = 3),
    stringdist::stringsim(.nz(A$remarks_norm[i]), .nz(B$name_norm[j]), method = "cosine", q = 3),
    na.rm = TRUE)
  name[is.na(name)] <- 0
  brand <- stringdist::stringsim(A$brand_norm[i], B$brand_norm[j], method = "jw", p = 0.1)
  cat <- mapply(function(x, y) if ("Uncategorised" %in% c(x, y)) NA else as.numeric(any(x %in% y)),
                A$cat_list[i], B$cat_list[j])
  data.frame(name = name, brand = ifelse(is.na(brand), 0, brand),
             brand_missing = as.numeric(is.na(brand)),
             cat_same = ifelse(is.na(cat), 0, cat), cat_missing = as.numeric(is.na(cat)))
}

train_match_model <- function(d, seed = 42) {
  set.seed(seed)
  a <- d[d$active == 1, ]
  codes <- unlist(a$barcode_list); owner <- rep(seq_len(nrow(a)), lengths(a$barcode_list))
  dup <- unique(codes[duplicated(codes)])
  pos <- t(vapply(dup, function(c) { o <- unique(owner[codes == c]); c(o[1], o[2]) }, numeric(2)))
  pos <- pos[!is.na(pos[, 2]), , drop = FALSE]

  # hard negatives: look-alikes with a different (known) barcode
  has_code <- lengths(a$barcode_list) > 0
  an <- .nz(a$name_norm)
  neg <- do.call(rbind, lapply(unique(pos[, 1]), function(i) {
    s <- stringdist::stringsim(an[i], an, method = "cosine", q = 3)
    ok <- has_code & !vapply(a$barcode_list, function(b) any(b %in% a$barcode_list[[i]]), logical(1))
    s[!ok] <- -1
    by_name <- order(-s)[1:3]
    same_brand <- which(ok & !is.na(a$brand_norm) & a$brand_norm %in% a$brand_norm[i])
    by_brand <- head(same_brand[order(-s[same_brand])], 2)
    cbind(i, unique(c(by_name, by_brand)))
  }))
  rnd <- cbind(sample(nrow(a), 600, TRUE), sample(nrow(a), 600, TRUE))
  rnd <- rnd[rnd[, 1] != rnd[, 2], ]

  D <- rbind(cbind(pair_features(a, pos[, 1], a, pos[, 2]), y = 1),
             cbind(pair_features(a, neg[, 1], a, neg[, 2]), y = 0),
             cbind(pair_features(a, rnd[, 1], a, rnd[, 2]), y = 0))
  fit <- glm(MODEL_FORMULA, family = binomial, data = D)

  # honest check: 5-fold cross-validation, compared with the old fixed rule
  fold <- sample(rep(1:5, length.out = nrow(D))); cv <- numeric(nrow(D))
  for (k in 1:5) {
    m <- glm(MODEL_FORMULA, family = binomial, data = D[fold != k, ])
    cv[fold == k] <- predict(m, D[fold == k, ], type = "response")
  }
  old <- ifelse(D$brand_missing == 1, D$name, 0.8 * D$name + 0.2 * D$brand)
  list(coef = coef(fit), n_pos = sum(D$y == 1), n_neg = sum(D$y == 0),
       known = cv[D$y == 1],                    # cross-validated prob. of the known duplicates
       known_old = old[D$y == 1],               # old fixed-rule score of the same pairs
       false_alarm = cv[D$y == 0], false_alarm_old = old[D$y == 0])
}

# probability "same product" from feature matrices (same shape)
predict_match <- function(model, name, brand, cat_same, cat_missing) {
  b <- model$coef
  lin <- b["(Intercept)"] + b["name"] * name +
    b["brand"] * ifelse(is.na(brand), 0, brand) + b["brand_missing"] * is.na(brand) +
    b["cat_same"] * cat_same + b["cat_missing"] * cat_missing
  out <- plogis(lin); dim(out) <- dim(name); out
}
