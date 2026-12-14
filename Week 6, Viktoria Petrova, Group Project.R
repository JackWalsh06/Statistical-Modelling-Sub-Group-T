# Week 6 - Poisson regression
# Outcome: goals conceded by Ashford (count), predictors: home or away, opponent rank

matches <- read.csv("ashford_matches.csv")
table(matches$goals_conceded)
# Ashford conceded between 0 and 3 goals in each of the 46 matches

# Fitting a Poisson regression
model <- glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = matches)
summary(model)
# Opponent rank is significant (p = 0.029), home or away is not significant at the 5% level
# (p = 0.056) but is significant at the 10% level

# Goodness of fit test
1-pchisq(model$deviance, model$df.residual)
# D = 32.80 on 43 df, p = 0.87, so no evidence of misfit
# The expected counts are small (below 2 goals per match), so the chi-squared approximation
# is only rough

# Checking for overdispersion we need to estimate the dispersion parameter phi
phi <- sum(residuals(model, type = "pearson")^2) / model$df.residual
phi
# phi = 0.57, which is below 1, so there is no overdispersion. The goals conceded vary less
# than a Poisson model expects. The standard errors from the Poisson model are not too small,
# so we do not need to correct them and the Poisson model is fine

# Multiplicative effects on the expected number of goals conceded
exp(coef(model))
# At home Ashford are expected to concede 0.52 times as many goals as away (about half),
# but the evidence for this is weak
# For each place lower the opponent finishes in the league, expected goals conceded are
# multiplied by 0.95 (about 5% fewer), so Ashford concede fewer goals against weaker teams
