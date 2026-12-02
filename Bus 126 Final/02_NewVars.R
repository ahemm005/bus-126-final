merged = read.csv("Stock&Pop.csv")
merged$Date = as.Date(merged$Date)

#_____________________________________________________________________
# TRENDS DATA

plot(merged$weekvol, merged$Pop, xlab = "Sum of Trading Volume over a week", ylab = "Google Trends Popularity", main = "Popularity & Trading Volume")
#Very slight relationship maybe? check line & methods

plot(Pop ~ weekvol, data = merged, xlab = "Sum of Trading Volume over a week", ylab = "Google Trends Popularity", main = "Popularity & Trading Volume")
curve(
  predict(lm(Pop ~ weekvol, data = merged),
          newdata = data.frame(weekvol = x)),
  add = TRUE,
  col = "red",
  lwd = 2
)

summary(lm(weekvol ~ Pop, data = merged))
#strongest relationship is linear
#relationship statistically significant, but has no major explanatory power
#explanation could be that less people buying/selling when a company does well, brand stability

#Add more variables to have more explanatory power!

#_____________________________________________________________________
#CCI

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
#ABS WEEK RETURN

summary(lm(weekvol ~ Pop + conf + abs(weekret), data = merged))

#Most predictive data, highest R^2 while also being significant!
#All stat sig except pop, but the p-val is higher with it
