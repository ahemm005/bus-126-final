merged = read.csv("Stock&Pop.csv")
merged$Date = as.Date(merged$Date)

#Seasonality?
#___________________________________________________________

plot(merged$Date, merged$weekvol, xlab = "Date", ylab = "% change in stock price over a week", main = "Change in stock price over time")
#shows probable seasonality

anova(
  lm(weekvol ~ Pop + conf + abs(weekret), data = merged),
  lm(weekvol ~ Pop + conf + abs(weekret) + factor(format(Date, "%m")), data = merged)
)
#The seasonality model is statistically significant

summary(lm(weekvol ~ Pop + conf + abs(weekret) + factor(format(Date, "%m")), data = merged))
#Seasonality model has a HIGHER R^2! 23.8%!!!


