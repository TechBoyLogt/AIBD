
library(factoextra)   # elbow, silhouette and cluster plots
library(cluster)      # silhouette score


#Reading the scaled data (mean 0, sd 1)
data <- readRDS("data_clean_scaled.rds")

#Selecting the ratios for profitability, debt and cash, without the bankrupt column
X <- data[, c("roa_a_before_interest_and_pct_after_tax",
              "persistent_eps_in_the_last_four_seasons",
              "retained_earnings_to_total_assets",
              "debt_ratio_pct",
              "working_capital_to_total_assets",
              "cash_flow_to_total_assets")]
colnames(X) <- c("ROA", "EPS", "Retained earnings", "Debt ratio",
                 "Working capital", "Cash flow")

#Capping outliers at -3 and 3 sd so they don't get their own cluster
X[X > 3]  <- 3
X[X < -3] <- -3


set.seed(123)

#Elbow method to choose the number of clusters
png("Plots/week 4 (26 nov)/clustering/clustering elbow.png", width = 900, height = 600, res = 120)
fviz_nbclust(X, kmeans, method = "wss", k.max = 8, nstart = 20, iter.max = 50)
dev.off()

#Silhouette method, higher is better
png("Plots/week 4 (26 nov)/clustering/clustering silhouette.png", width = 900, height = 600, res = 120)
fviz_nbclust(X, kmeans, method = "silhouette", k.max = 8, nstart = 20, iter.max = 50)
dev.off()


#K-means with 4 clusters
#k = 2 scores slightly higher but only splits good vs bad firms
km <- kmeans(X, centers = 4, nstart = 20, iter.max = 50)
km$size

#Average ratios per cluster (in sd from the average firm)
round(km$centers, 2)

#Silhouette score of the final model
mean(silhouette(km$cluster, dist(X))[, "sil_width"])


#Bankrupt firms per cluster
table(Cluster = km$cluster, Bankrupt = data$bankrupt)
bankrupt_pct <- round(100 * prop.table(table(km$cluster, data$bankrupt), 1)[, "Yes"], 1)
bankrupt_pct


#Cluster plot
png("Plots/week 4 (26 nov)/clustering/clustering clusters.png", width = 1000, height = 700, res = 120)
fviz_cluster(km, data = X, geom = "point", main = "K-means clusters of firms")
dev.off()

#Profile of each cluster
png("Plots/week 4 (26 nov)/clustering/clustering profiles.png", width = 1100, height = 700, res = 120)
barplot(t(km$centers), beside = TRUE,
        names.arg = paste("Cluster", 1:4),
        col = c("darkgreen", "green", "orange", "red", "purple", "steelblue"),
        ylab = "Average value (sd from average firm)",
        main = "What each cluster looks like")
abline(h = 0)
legend("bottomleft", legend = colnames(X), cex = 0.7,
       fill = c("darkgreen", "green", "orange", "red", "purple", "steelblue"))
dev.off()

#Bankruptcy rate per cluster, dashed line = all firms
png("Plots/week 4 (26 nov)/clustering/clustering bankruptcy rate.png", width = 900, height = 600, res = 120)
bp <- barplot(bankrupt_pct, names.arg = paste("Cluster", 1:4), col = "red",
              ylim = c(0, 20), ylab = "Bankrupt firms (%)",
              main = "Share of bankrupt firms per cluster")
text(bp, bankrupt_pct, labels = paste0(bankrupt_pct, "%"), pos = 3)
abline(h = 100 * mean(data$bankrupt == "Yes"), lty = 2)
dev.off()

