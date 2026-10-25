# Week 4 - Binomial regression
# Outcome: injured (1 = injured during the season, 0 = not), predictor: bmi (continuous)
# Read the data

players <- read.csv("league_players.csv")
str(players)
summary(players$bmi)
table(players$bmi)

# Look at the relationship between injured and bmi

boxplot(bmi~injured, data = players, names = c("Not injured", "Injured"), main = "BMI by injury ", ylab = "BMI")

# Fitting a logistic regression
#Y_i ~ Bernoulli(pi_i), log(pi_i / (1-pi_i)) = beta0 + beta1*bmi_i
model <- glm(injured ~ bmi, family = binomial(link = "logit"), data = players)
summary(model)
  
# Odds ratio

exp(coef(model))