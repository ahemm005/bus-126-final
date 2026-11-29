merged = read.csv("Stock&Pop")

#Seasonality?
#___________________________________________________________

anova(
  lm(weekvol ~ Pop + conf, data = merged),
  lm(weekvol ~ Pop + conf + factor(format(Date, "%m")), data = merged)
)
#The seasonality model is statistically significant

summary(lm(weekvol ~ Pop + conf, data = merged))
summary(lm(weekvol ~ Pop + conf + factor(format(Date, "%m")), data = merged))
#Seasonality model has a HIGHER R^2!
