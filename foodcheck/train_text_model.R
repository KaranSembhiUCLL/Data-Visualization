# Run from this directory: Rscript train_text_model.R
source("R/clean.R")
source("R/similarity.R")
source("R/model.R")

text <- load_text("data/text_food.xlsx")
active <- text[text$active == 1 & lengths(text$barcode_list) == 1, ]
codes <- vapply(active$barcode_list, `[[`, "", 1)
eligible <- split(seq_len(nrow(active)), codes)
positive_codes <- names(eligible)[lengths(eligible) >= 2]
set.seed(2026)
# Grouped 5-fold cross-validation: every barcode group sits in exactly one fold,
# so a pair is always scored by a model that never saw that product.
codes_all <- names(eligible)
fold_of <- setNames(sample(rep(1:5, length.out = length(codes_all))), codes_all)

sample_pairs <- function(pool) {
  groups <- eligible[intersect(pool, positive_codes)]
  rows <- unlist(eligible[pool], use.names = FALSE)
  anchors <- vapply(groups, `[[`, 1L, 1)
  positive <- vapply(groups, `[[`, 1L, 2)
  queries <- active[anchors, ]
  candidate <- active[setdiff(rows, anchors), ]
  queries$active <- 0L
  displayed <- rbind(queries, candidate)
  sim <- text_similarity(displayed)
  overlap <- category_overlap(queries$cat_list, candidate$cat_list)
  result <- lapply(seq_along(anchors), function(i) {
    known <- match(active$id[positive[i]], candidate$id)
    other <- which(!sim$barcode[i, ])
    hard <- head(other[order(sim$score[i, other], decreasing = TRUE)], 4)
    random <- sample(setdiff(other, hard), 4)
    j <- c(known, hard, random)
    cbind(pair_features(sim$name[i, j], sim$brand[i, j], overlap[i, j]),
          baseline = ifelse(is.na(sim$brand[i, j]), sim$name[i, j],
                            .8 * sim$name[i, j] + .2 * sim$brand[i, j]),
          duplicate = c(1L, rep(0L, length(j) - 1L)))
  })
  do.call(rbind, result)
}

fit_pairs <- function(pairs) glm(duplicate ~ name + brand + category, data = pairs,
                                 family = binomial(), model = FALSE, y = FALSE)
cv <- do.call(rbind, lapply(1:5, function(k) {
  train <- sample_pairs(codes_all[fold_of != k])
  test <- sample_pairs(codes_all[fold_of == k])
  data.frame(fold = k, duplicate = test$duplicate, baseline = test$baseline,
             learned = unname(predict(fit_pairs(train), test, type = "response")))
}))
all_pairs <- sample_pairs(codes_all)
fit <- fit_pairs(all_pairs)
holdout <- cv
stopifnot(fit$converged, all(is.finite(coef(fit))), sum(holdout$duplicate) > 0)
# The artifact carries a compact fitted model and the cross-validated scores of every pair.
fit$data <- NULL
fit$residuals <- fit$fitted.values <- fit$effects <- fit$linear.predictors <- NULL
fit$weights <- fit$prior.weights <- NULL
dir.create("models", showWarnings = FALSE)
saveRDS(list(fit = fit, holdout = holdout, cv = cv, training_pairs = nrow(all_pairs)), "models/text_match.rds")
print(coef(fit))
print(table(holdout$duplicate))
