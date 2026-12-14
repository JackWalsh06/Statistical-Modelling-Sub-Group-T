# Week 5 - Residuals and diagnostics
# Going back to the model from Week 4 and checking the results
# Outcome: injured (1 = injured during the season, 0 = not), predictor: bmi (continuous)

players <- read.csv("league_players.csv")
model <- glm(injured ~ bmi, family = binomial(link = "logit"), data = players)
summary(model)


# We want to perform the goodness of fit test
1-pchisq(model$deviance, model$df.residual)
# D = 594.13 on 618 df, p = 0.75, which would mean no evidence of misfit
# Since injured is ungrouped binary data (0/1 for each player), the test is unreliable
# because each player is a single 0/1 observation, and the chi-squared approximation is
# useless for the deviance of binary data

# To perform the test accurately we must group the data, so I will group the players with
# the same bmi, we will have y equal the number of injured players and n be the number of
# players, for each bmi value
y <- tapply(players$injured, players$bmi, sum)
n <- tapply(players$injured, players$bmi, length)
grouped <- data.frame(bmi = as.numeric(names(n)), y = as.vector(y), n = as.vector(n))

# Now we fit the same model but to the grouped data
model_grouped <- glm(cbind(y, n - y) ~ bmi, family = binomial, data = grouped)
summary(model_grouped)
# Same estimates as the week 4 model (intercept -0.254, bmi -0.052), only the deviance
# changes

# Performing the goodness of fit test to the new model
1-pchisq(model_grouped$deviance, model_grouped$df.residual)
# D = 101.70 on 75 df, p = 0.022, so there is some evidence of misfit: bmi alone does not
# explain injury well. Some of the bmi values only have a few players so the approximation
# may still be inaccurate

# Plots
# Standardised deviance residuals against the fitted values, ungrouped model
plot(fitted(model), rstandard(model), xlab = "Fitted values", ylab = "Standardised Deviance Residuals", main = "Fitted vs residuals (ungrouped)")
abline(h = 0)
# Two parallel lines: the top line is the injured players (y = 1), the bottom line the not
# injured (y = 0), this tells us nothing about the fit, so we use the grouped model and look
# for values beyond 2 or 3, curvature, or funneling
plot(fitted(model_grouped), rstandard(model_grouped), xlab = "Fitted values", ylab = "Standardised Deviance Residuals", main = "Fitted vs residuals (grouped)")
abline(h = 0)
abline(h = c(-2, 2), lty = 2)
# Residuals are scattered around 0 with no curvature or funneling, 4 points are above 2
# (groups with more injuries than the model expected), only one of them is above 3, and
# there are none below -2. Fitted values only go from 0.15 to 0.22: bmi hardly changes the
# predicted probability of injury

# QQ plot
qqnorm(rstandard(model_grouped), main = "QQ plot (grouped)")
qqline(rstandard(model_grouped))
# The middle follows the line well. The top end lies above the line (the groups with more
# injuries than expected) and the bottom end lies above it too, as groups with few players
# cannot have large negative residuals. So the residuals are roughly normal, as expected if
# the model fits, although not perfectly

# Leverages, their average is p/n
mean(hatvalues(model_grouped))
max(hatvalues(model_grouped))
# Average leverage = 2/77 = 0.026, largest = 0.054, which is about twice the average so it is
# borderline, but its Cook's distance is small so it does not affect the estimates

# Cook's distances
plot(cooks.distance(model_grouped), type = "h", xlab = "Obs. number", ylab = "Cook's distance", main = "Cook's distance (grouped)")
# Largest is 0.15 (group 15), the rest are below 0.1. All groups are below 1, so no single
# group changes the estimates much


# Conclusion
# No serious outliers or influential points, but the grouped goodness of fit test (p = 0.022)
# and the flat fitted values show bmi on its own is not a good model for injury. Other
# variables should be tried.
