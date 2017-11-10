
dataset <- read.csv("costpercompany.csv", header =T, strip.white = T)
library(cluster)
source("R/functions.R")
pairs(dataset[,-1])
plot(dataset$Fcost~ dataset$Sales, data=dataset)
with(dataset,text(dataset$Fcost ~ dataset$Sales,labels=dataset$Company,pos=4,cex=0.6))
#normalization
normal = dataset[,-c(1,1)]
means = apply(normal,2,mean)
sds = apply(normal,2,sd)
nor = scale(normal,center = means,scale=sds)
#calculating Euclidean Distance
distance = dist(nor)
distance
print(distance,digits = 3)
dataset.hclust = hclust(distance)
plot(dataset.hclust,labels = dataset$Company,main='Default from hclust')
#aliging from zero
plot(dataset.hclust,labels = dataset$Company,hang = -1)
dataset.avhclust<-hclust(distance,method = "average")
plot(dataset.avhclust,labels = dataset$Company,hang= -1)
member.c = cutree(dataset.hclust,3)
member.c 
member.a =cutree(dataset.avhclust,3)
table(member.c,member.a)
#on the scaled data: unscaled, Sales would dominate the clusters
set.seed(42)
kc <- kmeans(nor,3,nstart = 50)
kc$cluster
kc$centers
plot(dataset$Sales~ dataset$Fcost, data = dataset)
#colorful
plot(dataset$Sales~ dataset$Fcost, data= dataset,col=kc$cluster)

# ---- Validation ----
rownames(nor) = dataset$Company

# How well each linkage keeps the original distances (cophenetic correlation)
linkages = c("complete","average","single","ward.D2")
cophenetic.cor = sapply(linkages, function(m) cor(distance, cophenetic(hclust(distance, m))))
print(round(cophenetic.cor, 3))

# Mean silhouette per method (higher is better)
ks = 2:8
sil = sapply(methods, function(f) sapply(ks, function(k) mean(silhouette(f(nor, k), distance)[, 3])))
rownames(sil) = ks
print(round(sil, 3))

gap = clusGap(nor, kmeans, K.max = 8, B = 500, nstart = 25, verbose = FALSE)
print(gap, method = "firstSEmax")

print(stability(nor, methods$kmeans, 3))

# Summary figure: the choice of k, and the clusters on the first two principal components
pca = prcomp(nor)
share = round(100 * summary(pca)$importance[2, 1:2])
shade = c("#257de0", "#f47230", "#00b894")[rank(-table(kc$cluster), ties.method = "first")][kc$cluster]
dir.create("figures", showWarnings = FALSE)
png("figures/summary.png", width = 2000, height = 900, res = 170)
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1), bty = "l", las = 1)
plot(gap, main = "Gap statistic (bars: 1 SE)", xlab = "Number of clusters k", ylab = "Gap",
     ylim = range(gap$Tab[, "gap"] + gap$Tab[, "SE.sim"], gap$Tab[, "gap"] - gap$Tab[, "SE.sim"]),
     arrowArgs = list(col = "grey50", length = 1/16, angle = 90, code = 3))
plot(pca$x[, 1:2], pch = 19, col = shade, main = "k-means, k = 3",
     xlab = paste0("PC1 (", share[1], "%)"), ylab = paste0("PC2 (", share[2], "%)"))
main.group = kc$cluster == which.max(table(kc$cluster))
text(pca$x[!main.group, 1:2], labels = dataset$Company[!main.group], cex = 0.75,
     pos = ifelse(pca$x[!main.group, 1] > 0, 2, 4))
text(mean(pca$x[main.group, 1]), max(pca$x[, 2]), cex = 0.75, pos = 2, offset = 2.5,
     labels = paste("main group:", sum(main.group), "companies"))
invisible(dev.off())

# Variables separating the clusters
print(round(sort(drivers(nor, kc$cluster), decreasing = TRUE), 2))

# All companies, then the main group alone
main = scale(normal[main.group, ])
tests = rbind(all = unlist(null.test(nor, methods$kmeans)), main = unlist(null.test(main, methods$kmeans)))
print(round(tests, 3))

# Consensus figure: how often each pair of companies clusters together
together = consensus(nor, methods$kmeans, 3)
ord = hclust(as.dist(1 - together), "average")$order
blues = colorRampPalette(c("#f3f6fa", "#257de0", "#0b2f5c"))(50)
png("figures/consensus.png", width = 1500, height = 1300, res = 170)
layout(matrix(1:2, 1), widths = c(8, 1))
par(mar = c(6, 6, 3, 1), las = 2)
image(together[ord, ord], axes = FALSE, zlim = 0:1, col = blues, main = "How often each pair clusters together")
for (side in 1:2) axis(side, seq(0, 1, length.out = nrow(nor)), dataset$Company[ord], cex.axis = 0.7, tick = FALSE, line = -0.8)
par(mar = c(6, 0, 3, 3))
image(1, seq(0, 1, length.out = 50), t(1:50), axes = FALSE, col = blues, xlab = "", ylab = "")
axis(4, 0:4 / 4, paste0(0:4 * 25, "%"), cex.axis = 0.7, tick = FALSE, line = -0.8)
invisible(dev.off())
