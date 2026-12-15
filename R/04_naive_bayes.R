#Naive Bayes classifier (Lab 5): Figure 3, Figures A8-A9 and Table A2
#Run this line once if the packages are not installed yet
#install.packages(c("tidyverse", "e1071", "pROC"))
library(tidyverse)
library(e1071)        # naiveBayes()
library(pROC)         # ROC curve and AUC
source("R/00_setup.R")

#Same scaled data and same six ratios as the k-means clustering (see Table A3)
data <- readRDS("data/data_clean_scaled.rds")
firms <- data.frame(bankrupt          = data$bankrupt,
                    ROA               = data$roa_a_before_interest_and_pct_after_tax,
                    EPS               = data$persistent_eps_in_the_last_four_seasons,
                    Retained_earnings = data$retained_earnings_to_total_assets,
                    Debt_ratio        = data$debt_ratio_pct,
                    Working_capital   = data$working_capital_to_total_assets,
                    Cash_flow         = data$cash_flow_to_total_assets)
ratios <- names(firms)[-1]
table(firms$bankrupt)   # 6,599 running vs 220 bankrupt


#80/20 train/test split, done separately per class so both keep ~3% bankrupt
set.seed(123)
yes_rows <- which(firms$bankrupt == "Yes")
no_rows  <- which(firms$bankrupt == "No")
train_rows <- c(sample(yes_rows, round(0.8 * length(yes_rows))),
                sample(no_rows,  round(0.8 * length(no_rows))))
train <- firms[train_rows, ]
test  <- firms[-train_rows, ]
table(test$bankrupt)    # 1,320 running vs 44 bankrupt


#Turn each ratio into Low/Medium/High, cut-offs from the training set only
for (r in ratios) {
  cutoffs    <- quantile(train[[r]], c(1/3, 2/3))
  train[[r]] <- cut(train[[r]], breaks = c(-Inf, cutoffs, Inf),
                    labels = c("Low", "Medium", "High"))
  test[[r]]  <- cut(test[[r]],  breaks = c(-Inf, cutoffs, Inf),
                    labels = c("Low", "Medium", "High"))
}


#Train the model: prior and likelihood tables (Table A2)
nb <- naiveBayes(bankrupt ~ ., data = train)
nb$apriori                   # counts per class, used for the prior
lapply(nb$tables, round, 2)  # likelihood tables, each row adds up to 1


#Predict the test set
pred  <- predict(nb, test)                           # class label
score <- predict(nb, test, type = "raw")[, "Yes"]    # probability score for bankrupt

#Confusion matrix and diagnostics (positive class = bankrupt)
conf_matrix <- table(Actual = test$bankrupt, Predicted = pred)
conf_matrix
TP <- conf_matrix["Yes", "Yes"]    # bankrupt, predicted bankrupt (caught)
FN <- conf_matrix["Yes", "No"]     # bankrupt, predicted running  (missed)
FP <- conf_matrix["No",  "Yes"]    # running, predicted bankrupt  (false alarm)
TN <- conf_matrix["No",  "No"]     # running, predicted running

accuracy  <- (TP + TN) / sum(conf_matrix)
baseline  <- mean(test$bankrupt == "No")   # always predicting "No"
recall    <- TP / (TP + FN)       # = TPR, share of bankrupt firms caught
precision <- TP / (TP + FP)       # share of warnings that were right
FPR       <- FP / (FP + TN)       # share of running firms wrongly flagged
FNR       <- FN / (TP + FN)       # share of bankrupt firms missed

scores <- round(c(accuracy = accuracy, baseline = baseline, recall = recall,
                  precision = precision, FPR = FPR, FNR = FNR), 3)
scores


#Figure 3: performance scores compared with always guessing "No"
#Base R barplot, same style as Figures 1 and 2 (grey = baseline, red = model)
score_pct <- 100 * scores
save_base_plot("Figure 3 - naive bayes performance.png", width = 7, height = 3.34, function() {
  par(mar = c(4, 4, 3, 1))
  bp <- barplot(score_pct,
                names.arg = c("Accuracy", "Baseline\n(always \"No\")", "Recall\n(TPR)",
                              "Precision", "FPR", "FNR"),
                col = ifelse(names(score_pct) == "baseline", col_running, col_bankrupt),
                ylim = c(0, 100),
                ylab = "Percentage (%)",
                main = "Naive Bayes performance on the test set",
                cex.names = 0.8, padj = 0.5)
  text(bp, score_pct, paste0(round(score_pct), "%"), pos = 3, xpd = TRUE)
  par(mar = c(5, 4, 4, 2))
})


#Figure A8: probability score per firm, split by what really happened
score_df <- data.frame(score = score,
                       actual = ifelse(test$bankrupt == "Yes",
                                       "Actually bankrupt", "Actually still in business"))

p_score <- ggplot(score_df, aes(x = score, fill = actual)) +
  geom_histogram(bins = 20, colour = "white") +
  geom_vline(xintercept = 0.5, linetype = 2) +
  facet_wrap(~ actual, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c(col_bankrupt, col_running)) +
  labs(title = "Probability score for bankruptcy per firm (test set)",
       x = "Probability score (above 0.5 = class label bankrupt)",
       y = "Number of firms") +
  theme_minimal() +
  theme(legend.position = "none")
save_gg_plot("Figure A8 - probability score.png", p_score, width = 7, height = 5)


#Figure A9: ROC curve and AUC
roc_nb <- roc(test$bankrupt, score, levels = c("No", "Yes"), direction = "<")
auc_nb <- auc(roc_nb)
auc_nb   # 0.92

p_roc <- ggroc(roc_nb, legacy.axes = TRUE, colour = col_bankrupt, linewidth = 1) +
  geom_abline(linetype = 2, colour = col_dark) +
  labs(title = paste0("ROC curve Naive Bayes (AUC = ", round(auc_nb, 2), ")"),
       x = "False positive rate (FPR)", y = "True positive rate (TPR = recall)") +
  coord_equal() +
  theme_minimal()
save_gg_plot("Figure A9 - roc curve.png", p_roc, width = 5.5, height = 5.5)
