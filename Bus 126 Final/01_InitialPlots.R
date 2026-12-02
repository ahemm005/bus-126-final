merged = read.csv("Stock&Pop.csv")
merged$Date = as.Date(merged$Date)

plot(merged$Close.Last, merged$Pop, xlab = "Closing Stock Price ($)", ylab = "Google Trends Popularity", main = "Popularity & Stock Price" )
#positively correlated, but check time-trend

ggplot(merged, aes(x = Close.Last, y = Pop, color = Date)) +
  geom_point(alpha = 0.75, size = 2.5) +
  scale_color_date(low = "#f0b1ce", high = "#694555", name = "Date") +
  labs(
    title = "Google Trends Popularity vs. Stock Price Over Time",
    x = "Closing Stock Price ($)",
    y = "Google Trends Popularity"
  ) +
  theme_minimal()
#Low = Oldest & High = Recent
#Victim of time-trend effect, it's not cause and effect they just grow over time

ggplot(merged, aes(x = Pop_Change, y = Ret5d * 100, color = as.Date(Date))) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_point(alpha = 0.75, size = 2.5) +
  geom_smooth(method = "lm", se = TRUE, color = "black", linewidth = 0.8) +
  scale_color_date(low = "#f0b1ce", high = "#694555", name = "Date") +
  labs(
    title = "Do Search Spikes Predict Next Week's Stock Return?",
    x = "Weekly Change in Google Trends Popularity",
    y = "Next Week's Stock Return (%)"
  ) +
  theme_minimal()
#Check by percentage changes over time
#NOT A GOOD PREDICTOR!!!
#too slight of a regression line, plus it still encompasses 0
#usually a -5 to 5 change in popularity while big swings in return
#Time completely mixed together, confirms upward trend & not correlation

summary(lm(Ret5d ~ Pop_Change, data = merged))
#Horrible predictors, look at other variables?
