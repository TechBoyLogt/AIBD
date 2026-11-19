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


