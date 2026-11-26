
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

tpr$Date = as.Date(tpr$Date, format = "%m/%d/%Y")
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

coach = coach %>%
  mutate(Week = as.Date(Week) + 12)
coach = coach %>%
  rename(
    Date = Week,
    Pop = Coach...United.States.
  )
coach$Pop = as.numeric(coach$Pop)

#_____________________________________________________________________

merged = merge(coach, tpr, by = "Date")

merged <- merged %>%
  arrange(Date) %>%
  mutate(
    Pop_Change = Pop - lag(Pop, 1), 
    #change in pop per week
    Ret5d = (lead(Close.Last, 1) - Close.Last) / Close.Last 
    #stock gain/loss over 5 days
  )

#_____________________________________________________________________

write.csv(merged, "Stock&Pop", row.names = FALSE)

