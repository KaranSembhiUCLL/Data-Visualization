# ---------------------------------------------------------------------------
# tradeoff.R - "How strict?" for the numeric file: both sides of the choice
# The numeric file has no names or barcodes, so there are no known copies to
# test on. We make test copies ourselves:
#   copies found : an approved food is typed in again, every number up to 5% off
#                  and then rounded the way an EU label rounds it. Found = the
#                  copy scores at or above the line against its original.
#   false alarms : other approved foods, compared with all OTHER approved foods.
#                  A false alarm = its best look-alike is at or above the line.
#                  Some of these are real copies (316 rows share exactly the same
#                  numbers), so the real false-alarm rate is a bit lower.
# Scores come from numeric_similarity(), the same code as for the new foods.
# ---------------------------------------------------------------------------

TRADEOFF_N     <- 300      # test copies, and approved foods for the false alarms
TRADEOFF_NOISE <- 0.05     # a food typed in again differs by up to +-5%
TRADEOFF_SEED  <- 8        # fixed, so the numbers are the same every run

# EU label rounding (guidance on tolerances, 2012)
label_round <- function(x, f) {
  if (f == "energy") return(round(x))
  if (f == "salt_filled") return(ifelse(x >= 1, round(x, 1), ifelse(x < 0.0125, 0, round(x, 2))))
  small <- if (f == "saturated_fatty_acid") 0.1 else 0.5
  ifelse(x >= 10, round(x), ifelse(x < small, 0, round(x, 1)))
}

tradeoff_numeric <- function(d) {
  A <- d[d$active == 1, ]
  ok <- which(rowSums(!is.na(A[NUM_FEATURES])) >= MIN_SHARED)
  set.seed(TRADEOFF_SEED)
  pick <- sample(ok, TRADEOFF_N)
  as_new <- function(rows, prefix) { rows$active <- 0L; rows$id <- sprintf("%s%04d", prefix, seq_len(nrow(rows))); rows }

  copy <- as_new(A[pick, ], "C")
  for (f in NUM_FEATURES)
    copy[[f]] <- label_round(copy[[f]] * runif(TRADEOFF_N, 1 - TRADEOFF_NOISE, 1 + TRADEOFF_NOISE), f)
  found <- numeric_similarity(rbind(copy, A))$score[cbind(seq_len(TRADEOFF_N), pick)]

  other <- sample(setdiff(ok, pick), TRADEOFF_N)
  s <- numeric_similarity(rbind(as_new(A[other, ], "F"), A))$score
  s[cbind(seq_len(TRADEOFF_N), other)] <- -Inf          # a food is not its own look-alike
  list(found = found, alarm = apply(s, 1, max))
}

# numbers for one line (threshold)
tradeoff_at <- function(tr, th) {
  hit <- tr$found >= th - 1e-9
  ci <- stats::binom.test(sum(hit), length(hit))$conf.int
  list(n = length(hit), found = sum(hit), lo = ci[1], hi = ci[2],
       fa = mean(tr$alarm >= th - 1e-9), n_neg = length(tr$alarm))
}
