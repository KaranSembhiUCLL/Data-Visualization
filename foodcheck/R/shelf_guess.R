# ---------------------------------------------------------------------------
# shelf_guess.R - 80% of the new foods have no shelf (category), so the app
# guesses one, separately for each file:
#   text file    : from the NAME    (the 5 approved foods with the most alike name)
#   numeric file : from the NUMBERS (the 5 approved foods with the most alike numbers)
# The 5 look-alikes vote for their shelf; a closer look-alike counts more
# (k-nearest-neighbour classifier). The guess is shown only when at least 60%
# of the vote agrees, and always as a guess: the dietitian decides.
# It is NOT used by the copy model: the guess comes from the name, so the name
# would then count twice.
# ---------------------------------------------------------------------------

GUESS_K      <- 5      # look-alikes that vote
GUESS_AGREE  <- 0.6    # share of the vote needed before the app shows a guess
GUESS_TEST_N <- 400    # approved foods used to test the guess
GUESS_SEED   <- 8

has_shelf   <- function(cat_list) vapply(cat_list, function(c) !("Uncategorised" %in% c), logical(1))
first_shelf <- function(cat_list) vapply(cat_list, `[`, character(1), 1)

# name likeness: the same clue as the copy model (3-grams, best of name / French name)
name_likeness <- function(p, a) {
  s1 <- stringdist::stringsimmatrix(.nz(p$name_norm), .nz(a$name_norm), method = "cosine", q = 3)
  s2 <- stringdist::stringsimmatrix(.nz(p$name_norm), .nz(a$remarks_norm), method = "cosine", q = 3)
  s1[is.na(s1)] <- 0; s2[is.na(s2)] <- 0
  pmax(s1, s2)
}

# S: rows x approved-foods likeness; shelf: shelf of every approved food (columns)
vote_shelf <- function(S, shelf) {
  k <- min(GUESS_K, ncol(S))
  res <- lapply(seq_len(nrow(S)), function(i) {
    nb <- order(S[i, ], decreasing = TRUE)[seq_len(k)]
    w <- S[i, nb]; ok <- is.finite(w) & w > 0
    if (!any(ok)) return(list(NA_character_, NA_real_, NA_integer_))
    nb <- nb[ok]; w <- w[ok]
    v <- tapply(w, shelf[nb], sum)
    g <- names(v)[which.max(v)]
    list(g, max(v) / sum(v), sum(shelf[nb] == g))
  })
  data.frame(guess = vapply(res, `[[`, "", 1), agree = vapply(res, `[[`, 0, 2),
             n_same = vapply(res, `[[`, 0L, 3), stringsAsFactors = FALSE)
}

# guesses for the new foods without a shelf (or only for `ids`)
# score: the numeric file's new x approved likeness (SIM$numeric$score)
guess_shelves <- function(d, dataset, score = NULL, ids = NULL) {
  a <- d[d$active == 1 & has_shelf(d$cat_list), ]
  p <- d[d$active == 0 & !has_shelf(d$cat_list), ]
  if (!is.null(ids)) p <- p[p$id %in% ids, ]
  if (!nrow(p)) return(data.frame(id = character(), guess = character(), agree = numeric(),
                                  n_same = integer(), show = logical(), stringsAsFactors = FALSE))
  S <- if (dataset == "text") name_likeness(p, a) else score[p$id, a$id, drop = FALSE]
  v <- vote_shelf(S, first_shelf(a$cat_list))
  v$id <- p$id
  v$show <- !is.na(v$guess) & v$agree >= GUESS_AGREE
  v[c("id", "guess", "agree", "n_same", "show")]
}

# Honest test: approved foods (their shelf is known) get a guess as if they were new.
# A food's own copies may not vote, or the test would be too easy:
#   text file: the food itself + approved foods with the same barcode
#   numeric  : the food itself + approved foods with exactly the same numbers
test_shelf_guess <- function(d, dataset) {
  A <- d[d$active == 1, ]
  a <- A[has_shelf(A$cat_list), ]
  set.seed(GUESS_SEED)
  pick <- sample(nrow(a), min(GUESS_TEST_N, nrow(a)))
  q <- a[pick, ]
  if (dataset == "text") {
    S <- name_likeness(q, a)
    owner <- rep(seq_len(nrow(a)), lengths(a$barcode_list)); codes <- unlist(a$barcode_list)
    for (i in seq_along(pick)) S[i, c(pick[i], owner[codes %in% q$barcode_list[[i]]])] <- -Inf
  } else {
    qq <- q; qq$active <- 0L; qq$id <- sprintf("Q%04d", seq_along(pick))
    S <- numeric_similarity(rbind(qq, A))$score[, a$id, drop = FALSE]   # same likeness as for new foods
    S[cbind(seq_along(pick), pick)] <- -Inf
    S[S >= 1 - 1e-12] <- -Inf
  }
  v <- vote_shelf(S, first_shelf(a$cat_list))
  right <- mapply(function(g, c) !is.na(g) && g %in% c, v$guess, q$cat_list)
  shown <- !is.na(v$guess) & v$agree >= GUESS_AGREE
  top <- names(sort(table(first_shelf(a$cat_list)), decreasing = TRUE))[1]
  list(n = length(pick), shown = sum(shown), right = sum(right[shown]),
       right_all = mean(right[!is.na(v$guess)]),
       baseline = mean(vapply(q$cat_list, function(c) top %in% c, logical(1))))
}

# everything at start-up (saved in cache/)
build_shelf_guess <- function(data, sim) {
  list(guess = list(text = guess_shelves(data$text, "text"),
                    numeric = guess_shelves(data$numeric, "numeric", sim$numeric$score)),
       test = list(text = test_shelf_guess(data$text, "text"),
                   numeric = test_shelf_guess(data$numeric, "numeric")))
}

# guesses for one file, also for foods added after start-up (computed once, then kept)
shelf_guesses <- function(dataset) {
  g <- SHELF$guess[[dataset]]; d <- DATA[[dataset]]
  miss <- setdiff(d$id[d$active == 0 & !has_shelf(d$cat_list)], g$id)
  if (length(miss)) {
    g <- rbind(g, guess_shelves(d, dataset, SIM[[dataset]]$score, miss))
    SHELF$guess[[dataset]] <<- g
  }
  g
}
