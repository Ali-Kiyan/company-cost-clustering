# Run from the project root: Rscript tests/test_functions.R
library(cluster)
source("R/functions.R")
set.seed(1)

# Three well-separated groups of 10, and one shapeless cloud of 30
truth = rep(1:3, each = 10)
groups = matrix(rnorm(60, sd = 0.3), 30) + 5 * cbind(truth == 2, truth == 3)
cloud = matrix(rnorm(60), 30)

# every method recovers the planted groups
for (f in methods) stopifnot(all(rowSums(table(truth, f(groups, 3)) > 0) == 1))

# planted groups are stable, and always land together or always apart
stopifnot(all(stability(groups, methods$kmeans, 3, B = 50)$jaccard == 1))
together = consensus(groups, methods$kmeans, 3, B = 50)
stopifnot(isSymmetric(together), all(together == outer(truth, truth, "==")))

# real groups get the lowest possible p, a cloud with no groups does not
stopifnot(null.test(groups, methods$kmeans, B = 99)$p == 0.01)
stopifnot(null.test(cloud, methods$kmeans, B = 99)$p > 0.05)

share = drivers(cbind(groups, noise = rnorm(30)), truth)
stopifnot(share[1] > 0.9, share[3] < 0.3)

cat("all tests passed\n")
