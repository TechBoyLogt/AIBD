#Run this line once if the packages are not installed yet
#install.packages(c("tidyverse", "e1071", "pROC"))

library(tidyverse)
library(e1071)        # naiveBayes()
library(pROC)         # ROC curve and AUC

#All plots of this script are saved in this folder
plot_dir <- "Plots/naive_bayes_assignment"
dir.create(plot_dir, showWarnings = FALSE, recursive = TRUE)

#Data is already scaled (mean 0, sd 1)
data <- readRDS("data_clean_scaled.rds")

#Same six ratios as in the k-means clustering
firms <- data.frame(bankrupt          = data$bankrupt,
                    ROA               = data$roa_a_before_interest_and_pct_after_tax,
                    EPS               = data$persistent_eps_in_the_last_four_seasons,
                    Retained_earnings = data$retained_earnings_to_total_assets,
                    Debt_ratio        = data$debt_ratio_pct,
                    Working_capital   = data$working_capital_to_total_assets,
                    Cash_flow         = data$cash_flow_to_total_assets)
ratios <- names(firms)[-1]

#Only about 3% of the firms are bankrupt
table(firms$bankrupt)


set.seed(123)

#80/20 train/test split, done per class so both sets keep about 3% bankrupt
yes_rows <- which(firms$bankrupt == "Yes")
no_rows  <- which(firms$bankrupt == "No")
train_rows <- c(sample(yes_rows, round(0.8 * length(yes_rows))),
                sample(no_rows,  round(0.8 * length(no_rows))))

train <- firms[train_rows, ]
test  <- firms[-train_rows, ]

table(train$bankrupt)
table(test$bankrupt)


#Naive Bayes needs categories, so every ratio becomes Low / Medium / High
#Each group is one third of the training firms, the test set uses the same cut-offs
for (r in ratios) {
  cutoffs   <- quantile(train[[r]], c(1/3, 2/3))
  train[[r]] <- cut(train[[r]], breaks = c(-Inf, cutoffs, Inf),
                    labels = c("Low", "Medium", "High"))
  test[[r]]  <- cut(test[[r]],  breaks = c(-Inf, cutoffs, Inf),
                    labels = c("Low", "Medium", "High"))
}
head(train)


#Naive Bayes: prior P(bankrupt) and likelihood P(Low/Medium/High | bankrupt) per ratio
nb <- naiveBayes(bankrupt ~ ., data = train)
nb$apriori                   # counts per class, used for the prior
lapply(nb$tables, round, 2)  # likelihood tables, each row adds up to 1

#Likelihoods as a plot
likelihood <- map_dfr(ratios, function(r) {
  t <- as.data.frame(nb$tables[[r]])
  names(t) <- c("bankrupt", "level", "probability")
  t$ratio <- r
  t
})

p_learn <- ggplot(likelihood, aes(x = level, y = probability, fill = bankrupt)) +
  geom_col(position = "dodge") +
  facet_wrap(~ ratio) +
  scale_fill_manual(values = c("No" = "grey60", "Yes" = "red"),
                    labels = c("Still in business", "Bankrupt")) +
  labs(title = "What Naive Bayes learns: P(level | class) per ratio",
       x = "Level of the ratio (one third of the firms each)",
       y = "Likelihood P(level | class)", fill = "Class") +
  theme_minimal()
p_learn
ggsave(file.path(plot_dir, "1 what naive bayes learns.png"), p_learn,
       width = 9, height = 5.5, dpi = 200, bg = "white")


#Predicting the test set
pred  <- predict(nb, test)                           # class label: "Yes" or "No"
score <- predict(nb, test, type = "raw")[, "Yes"]    # probability score for "Yes"

#Actual in the rows and predicted in the columns, like in the lecture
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


#Confusion matrix as a plot, true positives in the top left like in the lecture
cm_df <- as.data.frame(conf_matrix)
cm_df$Actual    <- factor(cm_df$Actual,    levels = c("No", "Yes"))
cm_df$Predicted <- factor(cm_df$Predicted, levels = c("Yes", "No"))
cm_df$cell <- c("TN", "FN", "FP", "TP")[(cm_df$Actual == "Yes") +
                                         2 * (cm_df$Predicted == "Yes") + 1]
cm_df$correct <- cm_df$Actual == cm_df$Predicted

p_cm <- ggplot(cm_df, aes(x = Predicted, y = Actual, fill = correct)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = paste0(cell, "\n", Freq)), size = 7) +
  scale_fill_manual(values = c("TRUE" = "grey80", "FALSE" = "salmon"),
                    labels = c("TRUE" = "Correct", "FALSE" = "Wrong")) +
  labs(title = "Naive Bayes: confusion matrix (test set)",
       x = "Predicted: bankrupt?",
       y = "Actual: did the firm go bankrupt?", fill = "") +
  theme_minimal()
p_cm
ggsave(file.path(plot_dir, "2 confusion matrix.png"), p_cm,
       width = 6, height = 4.5, dpi = 200, bg = "white")


#Probability score per firm, split by what really happened
score_df <- data.frame(score = score,
                       actual = ifelse(test$bankrupt == "Yes",
                                       "Actually bankrupt", "Actually still in business"))

p_score <- ggplot(score_df, aes(x = score, fill = actual)) +
  geom_histogram(bins = 20, colour = "white") +
  geom_vline(xintercept = 0.5, linetype = 2) +
  facet_wrap(~ actual, ncol = 1, scales = "free_y") +
  scale_fill_manual(values = c("red", "grey60")) +
  labs(title = "Probability score for bankruptcy per firm (test set)",
       x = "Probability score (above 0.5 = class label bankrupt)",
       y = "Number of firms") +
  theme_minimal() +
  theme(legend.position = "none")
p_score
ggsave(file.path(plot_dir, "3 probability score.png"), p_score,
       width = 7, height = 5, dpi = 200, bg = "white")


#ROC curve and AUC
roc_nb <- roc(test$bankrupt, score, levels = c("No", "Yes"), direction = "<")
auc_nb <- auc(roc_nb)
auc_nb

p_roc <- ggroc(roc_nb, legacy.axes = TRUE, colour = "red", linewidth = 1) +
  geom_abline(linetype = 2, colour = "grey50") +
  labs(title = paste0("ROC curve Naive Bayes (AUC = ", round(auc_nb, 2), ")"),
       x = "False positive rate (FPR)", y = "True positive rate (TPR = recall)") +
  coord_equal() +
  theme_minimal()
p_roc
ggsave(file.path(plot_dir, "4 roc curve.png"), p_roc,
       width = 5.5, height = 5.5, dpi = 200, bg = "white")


#Scores compared with always guessing "No"
scores_df <- data.frame(measure = factor(names(scores), levels = names(scores)),
                        value   = 100 * scores)

p_scores <- ggplot(scores_df, aes(x = measure, y = value,
                                  fill = measure == "baseline")) +
  geom_col() +
  geom_text(aes(label = paste0(round(value), "%")), vjust = -0.4) +
  scale_fill_manual(values = c("FALSE" = "steelblue", "TRUE" = "grey60")) +
  scale_x_discrete(labels = c(baseline = "baseline\n(always \"No\")",
                              recall   = "recall\n(TPR)")) +
  ylim(0, 105) +
  labs(title = "Naive Bayes performance on the test set",
       x = "", y = "Percentage (%)") +
  theme_minimal() +
  theme(legend.position = "none")
p_scores
ggsave(file.path(plot_dir, "5 performance scores.png"), p_scores,
       width = 7, height = 4.5, dpi = 200, bg = "white")
