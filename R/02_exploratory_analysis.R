#Exploratory data analysis (Lab 3): Figure 1 and Figures A1-A3
#Uses the raw ratios with their original names, because some of the ratios shown here
#(e.g. Net Income to Total Assets) are dropped as duplicates in 01_data_preparation.R
source("R/00_setup.R")

importingdata <- read.csv("data/data.csv", check.names = FALSE)
cleaned_data  <- importingdata[complete.cases(importingdata), ]

#Figure A1: bankrupt firms compared with firms still in business
counts <- table(cleaned_data$`Bankrupt?`)

save_base_plot("Figure A1 - bankrupt vs running firms.png", width = 4.5, height = 3.83, function() {
  bp <- barplot(counts,
                names.arg = c("Still in business", "Bankrupt"),
                col = c(col_running, col_bankrupt),
                ylim = c(0, max(counts) * 1.15),
                ylab = "Number of firms",
                main = "Bankrupt Business compared to Running Businesses",
                cex.main = 0.85)
  text(bp, counts, labels = counts, pos = 3)
})


#Figure A2: scatterplot debt ratio vs ROA
#Split the data into the two groups
running  <- cleaned_data[cleaned_data$`Bankrupt?` == 0, ]
bankrupt <- cleaned_data[cleaned_data$`Bankrupt?` == 1, ]

save_base_plot("Figure A2 - debt ratio vs ROA.png", width = 5.25, height = 4.69, function() {
  #First input the firms which are still in business
  plot(running$`Debt ratio %`,
       running$`ROA(A) before interest and % after tax`,
       col = col_running, pch = 16,
       xlim = c(0, 0.35), ylim = c(0.1, 0.85),
       xlab = "Debt ratio",
       ylab = "Return on assets (ROA)",
       main = "Debt vs. profitability")

  #Then add the bankrupt firms on top of the in business firms
  points(bankrupt$`Debt ratio %`,
         bankrupt$`ROA(A) before interest and % after tax`,
         col = col_bankrupt, pch = 16)

  legend("topright",
         legend = c("Still in business", "Bankrupt"),
         col = c(col_running, col_bankrupt), pch = 16)
})


#Figure 1: typical (median) bankrupt firm vs typical running firm on key ratios
vars <- c("ROA(A) before interest and % after tax",
          "Net Income to Total Assets",
          "Persistent EPS in the Last Four Seasons",
          "Debt ratio %")

#Median per group: rows = running/bankrupt, columns = ratios
medians <- sapply(cleaned_data[vars],
                  function(v) tapply(v, cleaned_data$`Bankrupt?`, median))
round(medians, 2)

save_base_plot("Figure 1 - median key ratios.png", width = 7, height = 3.45, function() {
  par(mar = c(4, 4, 3, 1))
  bp <- barplot(medians, beside = TRUE,
                names.arg = c("Return on\nassets", "Net income /\nassets",
                              "Earnings\nper share", "Debt\nratio"),
                col = c(col_running, col_bankrupt),
                ylim = c(0, 1),
                ylab = "Median value (scaled 0-1)",
                main = "Bankrupt firm vs Running firm")
  text(bp, medians, labels = round(medians, 2), pos = 3, cex = 0.8)
  legend("topright", legend = c("Still in business", "Bankrupt"),
         fill = c(col_running, col_bankrupt))
  par(mar = c(5, 4, 4, 2))
})


#Figure A3: which ratios are most related to bankruptcy
y <- cleaned_data$`Bankrupt?`
x <- cleaned_data[, names(cleaned_data) != "Bankrupt?"]
x <- x[, sapply(x, function(v) sd(v) > 0)]   # drop constant columns (e.g. Net Income Flag)

#Spearman rank correlation of every ratio with bankruptcy, 15 strongest kept
r   <- sapply(x, function(v) cor(v, y, method = "spearman"))
top <- head(r[order(abs(r), decreasing = TRUE)], 15)
top <- rev(top)                               # largest bar at the top

#Red = lower values go with bankruptcy (profitability), grey = higher values go with bankruptcy (debt)
save_base_plot("Figure A3 - ratios most related to bankruptcy.png", width = 7.5, height = 5.24, function() {
  par(mar = c(5, 16, 4, 2))                   # wide left margin for long names
  barplot(top, horiz = TRUE, las = 1, cex.names = 0.7,
          col = ifelse(top < 0, col_bankrupt, col_dark),
          xlab = "Spearman correlation with bankruptcy",
          main = "Financial ratios most related to bankruptcy")
  abline(v = 0)
  par(mar = c(5, 4, 4, 2))                    # reset margins
})

#Table A3: why these six ratios are used in both models
#Spearman rank of each model ratio among all ratios (1 = strongest link with bankruptcy).
#Four are in the top 15 of Figure A3 (one ratio kept per group of near-identical profit ratios);
#the two liquidity ratios rank lower but were added from theory: working capital to total assets
#is an Altman (1968) Z-score variable, cash flow follows Beaver (1966)
model_ratios <- c("Persistent EPS in the Last Four Seasons", "Retained Earnings to Total Assets",
                  "ROA(A) before interest and % after tax", "Debt ratio %",
                  "Working Capital to Total Assets", "Cash Flow to Total Assets")
spearman_rank <- rank(-abs(r), ties.method = "first")
names(spearman_rank) <- trimws(names(r))
table_a3 <- data.frame(ratio    = model_ratios,
                       spearman = round(r[match(model_ratios, trimws(names(r)))], 3),
                       rank     = spearman_rank[model_ratios],
                       row.names = NULL)
table_a3   # rank out of length(r) = 94 ratios

#Check: the other 11 ratios in the top 15 are near-duplicates of the four chosen ones,
#so keeping one ratio per group loses almost no information
chosen <- model_ratios[1:4]
top15  <- trimws(names(sort(abs(r), decreasing = TRUE))[1:15])
x_trim <- setNames(x, trimws(names(x)))
redundancy <- sapply(setdiff(top15, chosen), function(v)
  max(abs(sapply(chosen, function(cc) cor(x_trim[[v]], x_trim[[cc]], method = "spearman")))))
round(sort(redundancy), 2)   # every value between 0.89 and 0.99
