merged = read.csv("Stock&Pop.csv")
merged$Date = as.Date(merged$Date)

##LINE TEST
#____________________________________________________________________

plot(lm(weekvol ~ Pop + conf + abs(weekret) + factor(format(Date, "%m")), data = merged))

#this model doesn't pass linearity, independence, normality OR equal variance.
#applying log transformations compresses high values and spreads out clustered low values, potentially fixing some of the failed test

summary(lm(log(weekvol) ~ Pop + conf + abs(weekret) + factor(format(Date, "%m")), data = merged))
plot(lm(log(weekvol) ~ Pop + conf + abs(weekret) + factor(format(Date, "%m")), data = merged))

# higher r^2 AND fixed Linearity, Equal Variance, and makes normality 98% passing (good enough for real work examples)

model = lm(log(weekvol) ~ Pop + conf + abs(weekret) + factor(format(Date, "%m")), data = merged)

#Need to fix independence due to correlated residuals

coeftest(model, vcov = NeweyWest(model))
#core findings hold up strongly even when accounting for weekly auto-correlation
#newey-west model gives more accurate standard errors but keeps the line of best fit (which we already have)
#So no R^2 changes, all coefs are the same, the SE's are just a little wider to account for uncertainty
#"Because our data is weekly, volume carries over from one week to the next, which violates the independence assumption; our coefficients stay the exact same, and we applied Newey-West standard errors to adjust our p-values for that time-series correlation."

waldtest(model, vcov = NeweyWest(model))
#gives pval, fval, and df of our model - proves significance

acf(residuals(model))
#"Finally, we checked the Independence assumption using an autocorrelation plot of our residuals. Because our data is weekly, high-volume periods tend to carry over from one week to the next—which you can see from the bars rising above the blue dashed line. While this doesn't bias our slopes, standard regression becomes overconfident with p-values. To fix this, we applied Newey-West standard errors, which adjust our margins of error for week-to-week correlation and confirm our key predictors and overall model remain strongly significant."

seasonality_row <- data.frame(
  term = "Month Controls",
  `Standard OLS` = "Yes",
  `Newey-West Adjusted` = "Yes (Nov & Dec**)",
  check.names = FALSE
)
modelsummary(
  list("Standard OLS" = model, "Newey-West Adjusted" = model),
  vcov = list("iid", NeweyWest(model)),
  coef_omit = "factor",
  statistic = c("std.error", "p.value"),
  stars = TRUE,
  gof_map = c("nobs", "r.squared"),
  add_rows = seasonality_row,
  title = "Adjusting for Weekly Autocorrelation (Newey-West HAC)"
)

#FINAL MODEL : 
# weekvol = exp( 16.1441 - .0052(pop) + .0061(conf) + 3.3401(|weekret|)
#          + .1572(Feb) + .1601(March) + .0942(April) + .1562(May)
#          + .0268(June) - .1204(July) + .2098(August) + .0809(September)
#          - .0366(October) + .2381(November) + .2799(December) )

