
library(rpart)        # decision tree
library(rpart.plot)   # tree plot


#Reading the cleaned data
data <- readRDS("data_clean.rds")

#Keeping the four ratios from the EDA with short names
data <- data.frame(bankrupt          = data$bankrupt,
                   ROA               = data$roa_a_before_interest_and_pct_after_tax,
                   EPS               = data$persistent_eps_in_the_last_four_seasons,
                   Retained_earnings = data$retained_earnings_to_total_assets,
                   Debt_ratio        = data$debt_ratio_pct)

#Only about 3% of the firms are bankrupt
table(data$bankrupt)


set.seed(123)

#80/20 train/test split, done per class so both sets keep about 3% bankrupt
yes_rows <- which(data$bankrupt == "Yes")
no_rows  <- which(data$bankrupt == "No")
train_rows <- c(sample(yes_rows, round(0.8 * length(yes_rows))),
                sample(no_rows,  round(0.8 * length(no_rows))))

train <- data[train_rows, ]
test  <- data[-train_rows, ]

table(train$bankrupt)
table(test$bankrupt)


#Weighting bankrupt firms higher, otherwise the tree predicts "No" for everyone
weight_yes <- sum(train$bankrupt == "No") / sum(train$bankrupt == "Yes")
w <- ifelse(train$bankrupt == "Yes", weight_yes, 1)

#Decision tree, maxdepth 3 keeps it readable
tree <- rpart(bankrupt ~ ROA + EPS + Retained_earnings + Debt_ratio,
              data = train, weights = w, method = "class",
              control = rpart.control(maxdepth = 3))

rpart.plot(tree, type = 4, extra = 104, box.palette = c("grey", "red"),
           main = "Decision tree: which firms go bankrupt?")


#Predicting the test set
pred <- predict(tree, test, type = "class")

conf_matrix <- table(Predicted = pred, Actual = test$bankrupt)
conf_matrix

TP <- conf_matrix["Yes", "Yes"]    # bankrupt, predicted bankrupt (caught)
FN <- conf_matrix["No",  "Yes"]    # bankrupt, predicted running  (missed)
FP <- conf_matrix["Yes", "No"]     # running, predicted bankrupt  (false alarm)
TN <- conf_matrix["No",  "No"]     # running, predicted running

accuracy    <- (TP + TN) / sum(conf_matrix)
recall      <- TP / (TP + FN)      # share of bankrupt firms caught
precision   <- TP / (TP + FP)      # share of warnings that were right
specificity <- TN / (TN + FP)      # share of running firms left alone
baseline    <- mean(test$bankrupt == "No")   # always predicting "No"

round(c(accuracy = accuracy, baseline = baseline, recall = recall,
        precision = precision, specificity = specificity), 3)

fourfoldplot(conf_matrix, color = c('grey', 'red'), main = 'Predicted vs Actual')
