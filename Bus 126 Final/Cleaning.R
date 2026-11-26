install.packages("ggplot2")
installed.packages("dplyr")
install.packages("tidyverse")
install.packages("tidyr")
library(ggplot2)
library(dplyr)
library(tidyverse)
library(tidyr)


#_____________________________________________________________________

tpr <- read.csv("HistoricalData_1792605255486.csv")

tpr$Date = as.Date(tpr$Date, format = "%Y-%m-%d")
tpr$Close.Last = as.numeric(
  gsub("[$,]","",tpr$Close.Last)
)
tpr$High = as.numeric(
  gsub("[$,]","",tpr$High)
)
tpr$Open = as.numeric(
  gsub("[$,]","",tpr$Open)
)
tpr$Low = as.numeric(
  gsub("[$,]","",tpr$Low)
)
tpr$Volume = as.numeric(
  gsub("[$,]","",tpr$Volume)
)

coach = read.csv("multiTimeline.csv", skip = 2)

coach$Date = as.Date(coach$Week)

plot(tpr$Date, tpr$Close.Last,
     type = "l",
     col = "blue",
     main = "TPR Stock Price Over Time",
     xlab = "Date",
     ylab = "Stock Price"
)

plot(coach$Time, coach$Coach,
     type = "l",
     col = "blue",
     main = "Search interest in Coach",
     xlab = "Date",
     ylab = "% Interest of Peak"
)
#_____________________________________________________________________

merged = merge(coach, tpr, by = "Date")

plot(merged$Close.Last, merged$Coach)
#positively correlated?


initialplot = ggplot(merged, aes(Coach, Close.Last)) +
   geom_point() +
   geom_smooth(method = "lm", formula = y~ x+I(x^2))
initialplot
 
initiallmmodel = lm(Close.Last ~ Coach + I((Coach)^2), data = merged)
summary(initiallmmodel)
#Highest R2 ^^^
initiallmmodel2 = lm(Close.Last ~ I(Coach)^2, data = merged)
summary(initiallmmodel2)
initiallmmodel3 = lm(Close.Last ~ Coach, data = merged)
summary(initiallmmodel3)

merged$change = merged$Open - merged$Close.Last
