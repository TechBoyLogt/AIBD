library("dplyr")

#This imports the code in csv
importingdata <- read.csv('data.csv', check.names = FALSE)


#Showing the head meaning the first few rows of data
head(importingdata)

#This shows all the columns which are used
colnames(importingdata)

#Datacleaning
sum(is.na(importingdata))

#Dropping any missing rows
cleaned_data<- importingdata[complete.cases(importingdata),]
head(cleaned_data)

setdiff(cleaned_data, importingdata)


