library("dplyr")

#This imports the code in csv
importingdata <- read.csv('data.csv', check.names = FALSE)


#Showing the head meaning the first few rows of data
head(importingdata)

#This shows all the columns which are used
colnames(importingdata)

#Datacleaning dropping the na and nan's without imputation
sum(is.na(importingdata))

#Dropping any missing rows with checks to see if every row is complete
cleaned_data<- importingdata[complete.cases(importingdata),]
head(cleaned_data)

# See if there is any difference between the imported data and the original data
setdiff(cleaned_data, importingdata)

#Taking the data from the table
counts <- table(cleaned_data$`Bankrupt?`)

#Creating the plot itself
bp <- barplot(counts,
              names.arg = c("Still in business", "Bankrupt"),
              col = c("green", "red"),
              ylim = c(0, max(counts) * 1.1),
              ylab = "Number of firms",
              main = "Bankrupt Business compared to Running Businesses")
text(bp, counts, labels = counts, pos = 3)


# Scatterplot debt ratio VS ROA
# Split the data into the two groups
running  <- cleaned_data[cleaned_data$`Bankrupt?` == 0, ]
bankrupt <- cleaned_data[cleaned_data$`Bankrupt?` == 1, ]

# First input the firms which are still in business
plot(running$`Debt ratio %`,
     running$`ROA(A) before interest and % after tax`,
     col = "grey", pch = 16,
     xlim = c(0, 0.35), ylim = c(0.1, 0.85),
     xlab = "Debt ratio",
     ylab = "Return on assets (ROA)",
     main = "Debt compared with profitability")

# Then add the bankrupt firms ontop of the in business firms
points(bankrupt$`Debt ratio %`,
       bankrupt$`ROA(A) before interest and % after tax`,
       col = "red", pch = 16)

legend("topright",
       legend = c("Still in business", "Bankrupt"),
       col = c("grey", "red"), pch = 16)
# Typical (median) bankrupt firm vs typical running firm on key ratios
vars <- c("ROA(A) before interest and % after tax",
          "Net Income to Total Assets",
          "Persistent EPS in the Last Four Seasons",
          "Debt ratio %")

# Median per group: rows = running/bankrupt, columns = ratios
medians <- sapply(cleaned_data[vars],
                  function(v) tapply(v, cleaned_data$`Bankrupt?`, median))

bp <- barplot(medians, beside = TRUE,
              names.arg = c("Return on\nassets", "Net income /\nassets",
                            "Earnings\nper share", "Debt\nratio"),
              col = c("grey", "red"),
              ylim = c(0, 1),
              ylab = "Median value (scaled 0-1)",
              main = "Bankrupt firm vs Running firm")
text(bp, medians, labels = round(medians, 2), pos = 3, cex = 0.8)
legend("topright", legend = c("Still in business", "Bankrupt"),
       fill = c("grey", "red"))







# Finding which relations are most 
y <- cleaned_data$`Bankrupt?`
x <- cleaned_data[, names(cleaned_data) != "Bankrupt?"]
x <- x[, sapply(x, function(v) sd(v) > 0)]   # drop constant columns (e.g. Net Income Flag)

# Using the Spearman function to find the columns which have the largest outliers.
r   <- sapply(x, function(v) cor(v, y, method = "spearman"))
top <- head(r[order(abs(r), decreasing = TRUE)], 15)
top <- rev(top)                               # largest bar at the top

par(mar = c(5, 22, 4, 2))                     # wide left margin for long names
#adding some colour for the columns and creating the barplot
barplot(top, horiz = TRUE, las = 1, cex.names = 0.7,
        col = ifelse(top < 0, "red", "green"), 
        xlab = "Spearman correlation with bankruptcy",
        main = "Financial ratios most related to bankruptcy")
abline(v = 0)
par(mar = c(5, 4, 4, 2))                      # reset margins

