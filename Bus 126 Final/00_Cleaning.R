
install.packages("ggplot2")
installed.packages("dplyr")
install.packages("tidyverse")
install.packages("tidyr")
install.packages("car")
install.packages("sandwich")
install.packages("lmtest")
install.packages("modelsummary")
install.packages("stargazer")
library(ggplot2)
library(dplyr)
library(tidyverse)
library(tidyr)
library(car)
library(sandwich)
library(lmtest)
library(modelsummary)
library(stargazer)

#_____________________________________________________________________

tpr = read.csv("HistoricalData_1792605255486.csv")
#Stock data

tpr$Week <- lubridate::floor_date(tpr$Date, "week")
tpr$weekret <- ave(
  tpr$Close.Last, tpr$Week,
  FUN = function(x) (tail(x, 1) - x[1]) / x[1]
)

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

tpr <- tpr %>%
  group_by(Week = floor_date(Date, "week", week_start = 1)) %>%
  mutate(weekvol = sum(Volume, na.rm = TRUE)) %>%
  ungroup()
#sum the volume into weeks

#_____________________________________________________________________

coach = read.csv("multiTimeline.csv", skip = 2)
#Trend Data

coach = coach %>%
  mutate(Week = as.Date(Week) + 12)
coach = coach %>%
  rename(
    Date = Week,
    Pop = Coach...United.States.
  )
coach$Pop = as.numeric(coach$Pop)
#_____________________________________________________________________

confidence = read_csv("USACSCICP02STSAM.csv")

confidence = confidence %>%
  rename(
    conf = USACSCICP02STSAM,
    Date = observation_date
  )

confidence = confidence %>%
  mutate(Month = floor_date(Date, "month") %m+% months(1))
#CCI comes out at the end of each month, push CCI 1 month ahead so no "prior knowledge"

#_____________________________________________________________________

merged = merge(coach, tpr, by = "Date")

merged = merged %>%
  arrange(Date) %>%
  mutate(
    Pop_Change = Pop - lag(Pop, 1), 
    #change in pop per week
    Ret5d = (lead(Close.Last, 5) - Close.Last) / Close.Last 
    #% stock gain/loss over 5 days
  )

merged = merged %>%
  mutate(Month = floor_date(Date, "month")) %>%
  left_join(
    confidence %>% select(Month, conf),
    by = "Month"
  )
#merges the CCI to the dataset 

#_____________________________________________________________________

write.csv(merged, "Stock&Pop.csv", row.names = FALSE)

#_____________________________________________________________________
