library(tidyverse)
library(factoextra)
library(cluster)

#All plots of this script are saved in this folder
plot_dir <- "Plots/kmeans_clustering_assignment"
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

#Data is already scaled (mean 0, sd 1)
data <- readRDS("data_clean_scaled.rds")

#Ratios for profitability, debt and cash
firms <- data.frame(ROA               = data$roa_a_before_interest_and_pct_after_tax,
                    EPS               = data$persistent_eps_in_the_last_four_seasons,
                    Retained_earnings = data$retained_earnings_to_total_assets,
                    Debt_ratio        = data$debt_ratio_pct,
                    Working_capital   = data$working_capital_to_total_assets,
                    Cash_flow         = data$cash_flow_to_total_assets)
head(firms)
round(cor(firms), 2)   # highly correlated ratios say roughly the same thing

#Cap outliers at -3 and 3 sd so they don't form their own cluster
firms[firms > 3]  <- 3
firms[firms < -3] <- -3


#Elbow plot (WSS) to choose k
set.seed(42)
p_elbow <- fviz_nbclust(firms, kmeans, method = "wss", k.max = 10) +
  geom_vline(xintercept = 4, linetype = 2) +
  labs(title = "Elbow plot: choosing the number of clusters",
       x = "Number of clusters (k)", y = "Within sum of squares (WSS)")
p_elbow
ggsave(file.path(plot_dir, "1 elbow plot.png"), p_elbow,
       width = 7, height = 4.5, dpi = 200)


#K-means with 4 clusters
set.seed(42)
km <- kmeans(firms, centers = 4, nstart = 25)
km$size
round(km$centers, 2)   # average ratio per cluster, 0 = average firm

#Names based on km$centers above (check these again if you change the seed)
cluster_names <- c("1 Leveraged", "2 Low debt", "3 Distressed", "4 Strong")


#Clusters plotted on a 2D map
km_named <- km
km_named$cluster <- cluster_names[km$cluster]
p_map <- fviz_cluster(km_named, data = firms, geom = "point",
                      main = "K-means clusters of firms (k = 4)") +
  labs(x = "Dim1: profitability, financial health (50.6%)",
       y = "Dim2: liquidity vs debt (20.2%)")
p_map
ggsave(file.path(plot_dir, "2 cluster map pca.png"), p_map,
       width = 7, height = 5, dpi = 200)


#Two ratios at a time, big dots are the cluster centres
df <- firms
df$cluster <- factor(cluster_names[km$cluster])
centers <- as.data.frame(km$centers)
centers$cluster <- factor(cluster_names)

p_roa_debt <- ggplot(df, aes(x = ROA, y = Debt_ratio, colour = cluster)) +
  geom_point(alpha = 0.4) +
  geom_point(data = centers, size = 10, alpha = 0.5) +
  geom_label(data = centers, aes(label = cluster), colour = "black", size = 3) +
  labs(title = "Clusters: profitability vs debt",
       x = "Return on assets (std. from average)", y = "Debt ratio (std. from average)",
       colour = "Cluster") +
  theme_minimal()
p_roa_debt
ggsave(file.path(plot_dir, "3 profitability vs debt.png"), p_roa_debt,
       width = 7, height = 5, dpi = 200, bg = "white")

p_wc_cf <- ggplot(df, aes(x = Working_capital, y = Cash_flow, colour = cluster)) +
  geom_point(alpha = 0.4) +
  geom_point(data = centers, size = 10, alpha = 0.5) +
  geom_label(data = centers, aes(label = cluster), colour = "black", size = 3) +
  labs(title = "Clusters: working capital vs cash flow",
       x = "Working capital / total assets (std. from average)",
       y = "Cash flow / total assets (std. from average)",
       colour = "Cluster") +
  theme_minimal()
p_wc_cf
ggsave(file.path(plot_dir, "4 working capital vs cash flow.png"), p_wc_cf,
       width = 7, height = 5, dpi = 200, bg = "white")


#Which cluster is the risky one?
counts <- table(Cluster = cluster_names[km$cluster], Bankrupt = data$bankrupt)
counts
round(100 * prop.table(counts, 1), 1)   # % bankrupt within each cluster

#Share of all firms vs share of all bankruptcies per cluster
shares <- rbind(Firms        = 100 * rowSums(counts) / sum(counts),
                Bankruptcies = 100 * counts[, "Yes"] / sum(counts[, "Yes"]))

#Base R plot, so it is drawn twice: once on screen and once into the png file
draw_shares <- function() {
  bp <- barplot(shares, beside = TRUE, col = c("grey70", "red"), ylim = c(0, 100),
                xlab = "Cluster", ylab = "Percentage (%)",
                main = "Share of all firms vs share of all bankruptcies")
  text(bp, shares, paste0(round(shares), "%"), pos = 3)
  legend("topleft", legend = c("Share of firms", "Share of bankruptcies"),
         fill = c("grey70", "red"))
}
draw_shares()
png(file.path(plot_dir, "5 share of firms vs bankruptcies.png"),
    width = 7, height = 4.5, units = "in", res = 200)
draw_shares()
dev.off()
