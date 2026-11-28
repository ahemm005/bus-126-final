merged = read.csv("Stock&Pop")

#Composite consumer confidence?
#Trends affecting trading VOLUME

#_____________________________________________________________________

# TRENDS AFFECTING TRADING VOLUME

plot(merged$weekvol, merged$Pop, xlab = "Sum of Trading Volume over a week", ylab = "Google Trends Popularity", main = "Popularity & Trading Volume")
#Very obviously not linear, and no relationship. try log?
plot(log(merged$weekvol), merged$Pop, xlab = "Trading Volume over a week", ylab = "Google Trends Popularity", main = "Popularity & Trading Volume" )
#still no correlation. run regression

summary(lm(weekvol ~ Pop, data = merged))
#relationship statistically significant, but has no major explanatory power
#Add more variables to have more explaintory power!

#_____________________________________________________________________

summary(lm(weekvol ~ Pop + conf, data = merged))
#confidence is stat sig! but now pop isn't... overlap in variables?! check correlation.

cor.test(merged$Pop, merged$conf, use = "complete.obs")
#CONFIRMS that they are negatively correlated, as confidence increased popularity decreases?

#Check multicollinearity
vif(lm(weekvol ~ Pop + conf, data = merged))
#no concern of multicollinearity!

#Therefore, Pop is stat sig until CCI is accounted for.
#Negative relationship might be due to "trading up" when better financially

#_____________________________________________________________________

summary(lm(weekvol ~ conf, data = merged))
#More stat sig when it's only conf, but doesn't explain much more

