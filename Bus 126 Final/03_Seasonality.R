merged = read.csv("Stock&Pop")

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


#FINAL MODEL : 
# weekvol = 6440021 - 58742(pop) + 122261(conf) + 70836490(|weekret|)
#          + 3326944(Feb) + 3785543(March) + 2803209(April) + 3214943(May)
#          + 756901(June) - 1363317(July) + 4458224(August) + 1054649(September)
#          - 361655(October) + 3947027(November) + 4773477(December)

