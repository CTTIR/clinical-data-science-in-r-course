source("r/course.R")
options(warn = 2)

# Direct pair comparisons independently define the AUC, including half-weight ties.
for (scores in list(c(1, 1, 3, 2, 4, 4), c(9, 2, 3, 1, 7, 2), rep(0, 6))) {
  outcome <- c(0, 1, 0, 1, 0, 1)
  differences <- outer(scores[outcome == 1], scores[outcome == 0], "-")
  expected <- mean((differences > 0) + 0.5 * (differences == 0))
  stopifnot(isTRUE(all.equal(auc_rank(scores, outcome), expected)))
}

# The pair count exceeds the integer limit without requiring a large pair matrix.
outcome <- rep(0:1, each = 50000)
stopifnot(auc_rank(outcome, outcome) == 1,
          auc_rank(1 - outcome, outcome) == 0,
          auc_rank(rep(1, length(outcome)), outcome) == 0.5)
cat("AUC direct-pair, tied-score and large-count checks passed.\n")
