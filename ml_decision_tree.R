
library(rpart)        # builds the decision tree
library(rpart.plot)   # draws the decision tree


#Reading the data from a the old dataset
data <- readRDS("data_clean.rds")

#Creating a table for the dataset
table(data$bankrupt)


#Using the seed Function from the lecture to make the data reproducible
set.seed(123)        
#Splitting the data in yes 
yes_rows <- which(data$bankrupt == "Yes")
no_rows  <- which(data$bankrupt == "No")
train_rows <- c(sample(yes_rows, round(0.8 * length(yes_rows))),
                sample(no_rows,  round(0.8 * length(no_rows))))

train <- data[train_rows, ]
test  <- data[-train_rows, ]

table(train$bankrupt)              # check: still about 3% bankrupt
table(test$bankrupt)




weight_yes <- sum(train$bankrupt == "No") / sum(train$bankrupt == "Yes")
w <- ifelse(train$bankrupt == "Yes", weight_yes, 1)





tree <- rpart(bankrupt ~ roa_a_before_interest_and_pct_after_tax +
                         persistent_eps_in_the_last_four_seasons +
                         retained_earnings_to_total_assets +
                         debt_ratio_pct,
              data = train, weights = w, method = "class",
              control = rpart.control(maxdepth = 3))

# Readable labels for the plot
labels <- c(roa_a_before_interest_and_pct_after_tax = "Return on assets",
            persistent_eps_in_the_last_four_seasons = "Earnings per share",
            retained_earnings_to_total_assets       = "Retained earnings / assets",
            debt_ratio_pct                          = "Debt ratio")
split_names <- function(x, labs, digits, varlen, faclen) {
  for (v in names(labels)) labs <- gsub(v, labels[v], labs, fixed = TRUE)
  labs
}

rpart.plot(tree, type = 4, extra = 104, split.fun = split_names,
           box.palette = c("grey", "red"),
           main = "Decision tree: which firms go bankrupt?")





pred <- predict(tree, test, type = "class")

conf_matrix <- table(Predicted = pred, Actual = test$bankrupt)
conf_matrix

TP <- conf_matrix["Yes", "Yes"]    # bankrupt, and predicted bankrupt  (caught)
FN <- conf_matrix["No",  "Yes"]    # bankrupt, but predicted running   (missed)
FP <- conf_matrix["Yes", "No"]     # running, but predicted bankrupt   (false alarm)
TN <- conf_matrix["No",  "No"]     # running, and predicted running

accuracy    <- (TP + TN) / sum(conf_matrix)
recall      <- TP / (TP + FN)      # share of bankrupt firms we caught
precision   <- TP / (TP + FP)      # share of warnings that were right
specificity <- TN / (TN + FP)      # share of running firms correctly left alone
baseline    <- mean(test$bankrupt == "No")   # accuracy of "always predict No"

round(c(accuracy = accuracy, baseline_accuracy = baseline,
        recall = recall, precision = precision, specificity = specificity), 3)

