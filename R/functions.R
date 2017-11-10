# Functions used by Clustering.R. Each takes a scaled numeric matrix x

# Clustering methods returning one cluster number per row
methods = list(
  complete = function(x, k) cutree(hclust(dist(x), "complete"), k),
  average  = function(x, k) cutree(hclust(dist(x), "average"), k),
  ward     = function(x, k) cutree(hclust(dist(x), "ward.D2"), k),
  kmeans   = function(x, k) kmeans(x, k, nstart = 50)$cluster,
  pam      = function(x, k) pam(x, k)$clustering)

# Mean best-match Jaccard overlap: near 1 = stable, below about 0.6 = not a reliable group.
# Runs where none of a cluster's members were drawn are skipped.
stability = function(x, f, k, B = 500) {
  full = f(x, k)
  runs = replicate(B, {
    keep = sample(nrow(x), round(0.8 * nrow(x)))
    sub = f(x[keep, ], k)
    sapply(1:k, function(i) {
      a = which(full[keep] == i)
      if (length(a) == 0) return(NA)
      max(sapply(1:k, function(j) { b = which(sub == j); length(intersect(a, b)) / length(union(a, b)) }))
    })
  })
  data.frame(size = as.vector(table(full)), jaccard = round(rowMeans(runs, na.rm = TRUE), 2))
}

consensus = function(x, f, k, B = 500) {
  both = same = matrix(0, nrow(x), nrow(x), dimnames = list(rownames(x), rownames(x)))
  for (b in 1:B) {
    keep = sample(nrow(x), round(0.8 * nrow(x)))
    cl = f(x[keep, ], k)
    both[keep, keep] = both[keep, keep] + 1
    same[keep, keep] = same[keep, keep] + outer(cl, cl, "==")
  }
  same / both
}

# Compares the best silhouette with scores from simulated single-group data.
# A small p suggests real clusters. Simulating twice (a double bootstrap)
# corrects p, which otherwise comes out too large with so few rows.
null.test = function(x, f, ks = 2:6, B = 1000) {
  sils = function(x) sapply(ks, function(k) mean(silhouette(f(x, k), dist(x))[, 3]))
  draw = function(x) scale(matrix(rnorm(length(x)), nrow(x)) %*% chol(cov(x)))
  observed = sils(x)
  null = replicate(B, { z = draw(x); c(max(sils(z)), max(sils(draw(z)))) })
  tail.share = function(cutoff) (1 + sum(null[1, ] >= cutoff)) / (B + 1)
  list(k = ks[which.max(observed)], silhouette = max(observed), p.plain = tail.share(max(observed)),
       p = tail.share(quantile(null[2, ], 1 - tail.share(max(observed)))))
}

# Share of each variable's variance that lies between the clusters (0 = none, 1 = all)
drivers = function(x, cl) apply(x, 2, function(v) summary(lm(v ~ factor(cl)))$r.squared)
