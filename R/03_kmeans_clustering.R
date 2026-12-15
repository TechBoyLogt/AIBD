#K-means clustering (Lab 4): Figure 2, Figures A4-A7 and Table A1
library(tidyverse)
library(factoextra)
library(cluster)
source("R/00_setup.R")

#Data is already scaled (mean 0, sd 1), made by 01_data_preparation.R
data <- readRDS("data/data_clean_scaled.rds")

#Ratios for profitability, debt and cash (why these six: Table A3 in 02_exploratory_analysis.R)
firms <- data.frame(ROA               = data$roa_a_before_interest_and_pct_after_tax,
                    EPS               = data$persistent_eps_in_the_last_four_seasons,
                    Retained_earnings = data$retained_earnings_to_total_assets,
                    Debt_ratio        = data$debt_ratio_pct,
                    Working_capital   = data$working_capital_to_total_assets,
                    Cash_flow         = data$cash_flow_to_total_assets)
head(firms)
round(cor(firms), 2)   # highly correlated ratios say roughly the same thing

#Cap outliers at -3 and 3 sd so they don't form their own cluster
sum(firms > 3 | firms < -3)   # 449 values are capped
firms[firms > 3]  <- 3
firms[firms < -3] <- -3


#Figure A4: elbow plot (WSS) to choose k, the chosen k = 4 is marked in red
set.seed(42)
p_elbow <- fviz_nbclust(firms, kmeans, method = "wss", k.max = 10,
                        linecolor = col_dark) +
  geom_vline(xintercept = 4, linetype = 2, colour = col_bankrupt) +
  labs(title = "Elbow plot: choosing the number of clusters",
       x = "Number of clusters (k)", y = "Within sum of squares (WSS)")
p_elbow <- p_elbow +
  geom_point(data = filter(p_elbow$data, clusters == "4"), aes(x = clusters, y = y),
             colour = col_bankrupt, size = 3)
save_gg_plot("Figure A4 - elbow plot.png", p_elbow, width = 6.5, height = 4.17)


#K-means with 4 clusters
set.seed(42)
km <- kmeans(firms, centers = 4, nstart = 25)
km$size
round(km$centers, 2)   # average ratio per cluster, 0 = average firm

#Names based on km$centers above (check these again if you change the seed)
cluster_names <- c("1 Leveraged", "2 Low debt", "3 Distressed", "4 Strong")

#One colour per cluster: the risky cluster red, the healthy one highlighted, the rest grey
cluster_colours <- c("1 Leveraged"  = col_dark,
                     "2 Low debt"   = col_running,
                     "3 Distressed" = col_bankrupt,
                     "4 Strong"     = col_highlight)


#Figure A6: clusters on the first two principal components
km_named <- km
km_named$cluster <- cluster_names[km$cluster]
p_map <- fviz_cluster(km_named, data = firms, geom = "point",
                      palette = unname(cluster_colours), ggtheme = theme_minimal(),
                      main = "K-means clusters of firms (k = 4)") +
  labs(x = "Dim1: profitability, financial health (50.6%)",
       y = "Dim2: liquidity vs debt (20.2%)",
       colour = "Cluster", fill = "Cluster", shape = "Cluster")
save_gg_plot("Figure A6 - cluster map pca.png", p_map, width = 7, height = 5)


#Figures A5 and A7: two ratios at a time, big dots are the cluster centres
df <- firms
df$cluster <- factor(cluster_names[km$cluster])
df <- arrange(df, cluster == "3 Distressed")   # draw the risky cluster on top
centers <- as.data.frame(km$centers)
centers$cluster <- factor(cluster_names)

p_roa_debt <- ggplot(df, aes(x = ROA, y = Debt_ratio, colour = cluster)) +
  geom_point(alpha = 0.4) +
  geom_point(data = centers, size = 10, alpha = 0.5) +
  geom_label(data = centers, aes(label = cluster), colour = "black", size = 3) +
  scale_colour_manual(values = cluster_colours) +
  labs(title = "Clusters: profitability vs debt",
       x = "Return on assets (std. from average)", y = "Debt ratio (std. from average)",
       colour = "Cluster") +
  theme_minimal()
save_gg_plot("Figure A5 - profitability vs debt.png", p_roa_debt, width = 7, height = 5)

p_wc_cf <- ggplot(df, aes(x = Working_capital, y = Cash_flow, colour = cluster)) +
  geom_point(alpha = 0.4) +
  geom_point(data = centers, size = 10, alpha = 0.5) +
  geom_label(data = centers, aes(label = cluster), colour = "black", size = 3) +
  scale_colour_manual(values = cluster_colours) +
  labs(title = "Clusters: working capital vs cash flow",
       x = "Working capital / total assets (std. from average)",
       y = "Cash flow / total assets (std. from average)",
       colour = "Cluster") +
  theme_minimal()
save_gg_plot("Figure A7 - working capital vs cash flow.png", p_wc_cf, width = 7, height = 5)


#Table A1: which cluster is the risky one?
counts <- table(Cluster = cluster_names[km$cluster], Bankrupt = data$bankrupt)
counts
round(100 * prop.table(counts, 1), 1)   # % bankrupt within each cluster

#Figure 2: share of all firms vs share of all bankruptcies per cluster
shares <- rbind(Firms        = 100 * rowSums(counts) / sum(counts),
                Bankruptcies = 100 * counts[, "Yes"] / sum(counts[, "Yes"]))

save_base_plot("Figure 2 - share of firms vs bankruptcies.png", width = 6.5, height = 3.36, function() {
  par(mar = c(4, 4, 3, 1))
  bp <- barplot(shares, beside = TRUE, col = c(col_running, col_bankrupt), ylim = c(0, 100),
                xlab = "Cluster", ylab = "Percentage (%)",
                main = "Share of all firms vs share of all bankruptcies")
  text(bp, shares, paste0(round(shares), "%"), pos = 3)
  legend("topleft", legend = c("Share of firms", "Share of bankruptcies"),
         fill = c(col_running, col_bankrupt))
  par(mar = c(5, 4, 4, 2))
})
