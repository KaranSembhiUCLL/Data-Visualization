# The learned model ranks text candidates. Barcode matches remain a separate rule.
pair_features <- function(name, brand, category) {
  data.frame(name = as.vector(name),
             brand = as.vector(ifelse(is.na(brand), name, brand)),
             category = as.vector(category))
}

category_overlap <- function(pending, active) {
  active <- lapply(active, setdiff, "Uncategorised")
  index <- split(rep(seq_along(active), lengths(active)), unlist(active))
  overlap <- matrix(FALSE, length(pending), length(active))
  for (i in seq_along(pending)) {
    categories <- setdiff(pending[[i]], "Uncategorised")
    overlap[i, unlist(index[categories], use.names = FALSE)] <- TRUE
  }
  overlap
}

learned_similarity <- function(sim, d, model) {
  pending <- d[d$active == 0, ]
  active <- d[d$active == 1, ]
  overlap <- category_overlap(pending$cat_list, active$cat_list)
  dimnames(overlap) <- dimnames(sim$score)
  features <- pair_features(sim$name, sim$brand, overlap)
  score <- matrix(stats::predict(model$fit, features, type = "response"),
                  nrow(sim$score), ncol(sim$score), dimnames = dimnames(sim$score))
  score[sim$barcode] <- 1
  sim$score <- score
  sim$category <- overlap
  sim
}

# ---- How sure is the app? -------------------------------------------------------
# cv = cross-validated scores of known copies (same barcode) and non-copies.
# Both methods are tested on the SAME known copies, so we use a paired test (exact McNemar).
trust_stats <- function(cv, method, th, other, other_th) {
  copy <- cv$duplicate == 1
  now <- cv[[method]][copy] >= th
  old <- cv[[other]][copy] >= other_th
  only_now <- sum(now & !old); only_old <- sum(!now & old)
  ci <- stats::binom.test(sum(now), length(now))$conf.int
  list(n = length(now), found = sum(now), lo = ci[1], hi = ci[2],
       other_found = sum(old), only_now = only_now, only_old = only_old,
       p = if (only_now + only_old > 0) stats::binom.test(only_now, only_now + only_old)$p.value else 1,
       false_alarm = mean(cv[[method]][!copy] >= th),
       other_false_alarm = mean(cv[[other]][!copy] >= other_th),
       negatives = sum(!copy))
}

format_p <- function(p) if (p < .001) "p < 0.001" else sprintf("p = %.2f", p)
