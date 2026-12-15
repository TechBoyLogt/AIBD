# Extra checks for Q&A preparation (not part of the report). Run from the project root.
suppressMessages({library(cluster); library(e1071); library(pROC)})
data <- readRDS("data/data_clean_scaled.rds")
firms <- data.frame(ROA               = data$roa_a_before_interest_and_pct_after_tax,
                    EPS               = data$persistent_eps_in_the_last_four_seasons,
                    Retained_earnings = data$retained_earnings_to_total_assets,
                    Debt_ratio        = data$debt_ratio_pct,
                    Working_capital   = data$working_capital_to_total_assets,
                    Cash_flow         = data$cash_flow_to_total_assets)
y <- data$bankrupt
cat("== Correlations between the six ratios\n"); print(round(cor(firms), 2))
firms[firms > 3] <- 3; firms[firms < -3] <- -3

cat("\n== Cluster centres k=4 (seed 42), sizes and bankrupt %\n")
set.seed(42); km <- kmeans(firms, 4, nstart = 25)
print(round(km$centers, 2)); print(km$size)
print(round(100 * tapply(y == "Yes", km$cluster, mean), 1))

cat("\n== Average silhouette width for k = 2..6 (seed 42)\n")
d <- dist(firms)
for (k in 2:6) {
  set.seed(42); kk <- kmeans(firms, k, nstart = 25)
  cat(k, round(mean(silhouette(kk$cluster, d)[, 3]), 3), "\n")
}

cat("\n== Stability: riskiest cluster over 10 seeds (size, bankrupt %, share of all bankruptcies)\n")
for (s in 1:10) {
  set.seed(s); kk <- kmeans(firms, 4, nstart = 25)
  rate <- tapply(y == "Yes", kk$cluster, mean); r <- which.max(rate)
  cat(sprintf("seed %2d: size %4d, bankrupt %.1f%%, share %.1f%%\n", s, sum(kk$cluster == r),
              100 * rate[r], 100 * sum(kk$cluster == r & y == "Yes") / sum(y == "Yes")))
}

# Naive Bayes exactly as in the report, as a function of train/test rows
nb_data <- data.frame(bankrupt = y,
                      ROA = data$roa_a_before_interest_and_pct_after_tax,
                      EPS = data$persistent_eps_in_the_last_four_seasons,
                      Retained_earnings = data$retained_earnings_to_total_assets,
                      Debt_ratio = data$debt_ratio_pct,
                      Working_capital = data$working_capital_to_total_assets,
                      Cash_flow = data$cash_flow_to_total_assets)
ratios <- names(nb_data)[-1]
run_nb <- function(tr, te) {
  train <- nb_data[tr, ]; test <- nb_data[te, ]
  for (r in ratios) {
    cuts <- quantile(train[[r]], c(1/3, 2/3))
    train[[r]] <- cut(train[[r]], c(-Inf, cuts, Inf), labels = c("Low", "Medium", "High"))
    test[[r]]  <- cut(test[[r]],  c(-Inf, cuts, Inf), labels = c("Low", "Medium", "High"))
  }
  nb <- naiveBayes(bankrupt ~ ., data = train)
  pred <- predict(nb, test); score <- predict(nb, test, type = "raw")[, "Yes"]
  TP <- sum(pred == "Yes" & test$bankrupt == "Yes"); FN <- sum(pred == "No" & test$bankrupt == "Yes")
  FP <- sum(pred == "Yes" & test$bankrupt == "No")
  c(recall = TP / (TP + FN), precision = TP / (TP + FP),
    auc = as.numeric(auc(roc(test$bankrupt, score, levels = c("No", "Yes"), direction = "<", quiet = TRUE))))
}

cat("\n== Naive Bayes, stratified 5-fold cross-validation (seed 123)\n")
set.seed(123)
fold <- integer(nrow(nb_data))
for (cl in c("Yes", "No")) { idx <- which(y == cl); fold[idx] <- sample(rep(1:5, length.out = length(idx))) }
res <- t(sapply(1:5, function(f) run_nb(which(fold != f), which(fold == f))))
print(round(res, 3)); cat("mean:\n"); print(round(colMeans(res), 3)); cat("sd:\n"); print(round(apply(res, 2, sd), 3))

cat("\n== Logistic regression on the same split as the report (seed 123), same 6 scaled ratios\n")
set.seed(123)
yes_rows <- which(y == "Yes"); no_rows <- which(y == "No")
tr <- c(sample(yes_rows, round(0.8 * length(yes_rows))), sample(no_rows, round(0.8 * length(no_rows))))
lr <- glm(bankrupt ~ ., data = nb_data[tr, ], family = binomial)
p <- predict(lr, nb_data[-tr, ], type = "response")
cat("LR AUC:", round(as.numeric(auc(roc(nb_data$bankrupt[-tr], p, levels = c("No", "Yes"), direction = "<", quiet = TRUE))), 3), "\n")
cat("NB on same split:\n"); print(round(run_nb(tr, setdiff(seq_len(nrow(nb_data)), tr)), 3))
# LR recall at 0.5 vs at a cut-off giving the same number of alarms as NB (152)
cat("LR recall at 0.5:", round(mean(p[nb_data$bankrupt[-tr] == "Yes"] > 0.5), 3), "\n")
thr <- sort(p, decreasing = TRUE)[152]
cat("LR recall with 152 alarms:", round(mean(p[nb_data$bankrupt[-tr] == "Yes"] >= thr), 3), "\n")

cat("\n== ROC points of the report NB model: TPR at FPR ~ 0.15\n")
r0 <- run_nb  # reuse split
train <- nb_data[tr, ]; test <- nb_data[-tr, ]
for (r in ratios) { cuts <- quantile(train[[r]], c(1/3, 2/3))
  train[[r]] <- cut(train[[r]], c(-Inf, cuts, Inf), labels = c("Low","Medium","High"))
  test[[r]]  <- cut(test[[r]],  c(-Inf, cuts, Inf), labels = c("Low","Medium","High")) }
nb <- naiveBayes(bankrupt ~ ., data = train); sc <- predict(nb, test, type = "raw")[, "Yes"]
ro <- roc(test$bankrupt, sc, levels = c("No", "Yes"), direction = "<", quiet = TRUE)
co <- coords(ro, "all", ret = c("threshold", "specificity", "sensitivity"))
co$fpr <- 1 - co$specificity
print(round(co[co$fpr <= 0.2 & co$fpr >= 0.1, ], 3))
