# Analysis: Proportional odds model for match result
# Author: Daniel Hasani
# Purpose: Model loss, draw or win using home advantage and opponent rank, and check if the 8-0 match matters.

library(MASS)
library(nnet)
matches <- read.csv("data/ashford_matches.csv", header = T)
matches$home <- ifelse(matches$home_away == "Home", 1, 0)
matches$result <- factor(sign(matches$goals_scored - matches$goals_conceded), levels = -1:1, labels = c("Loss", "Draw", "Win"), ordered = T)
table(matches$home_away, matches$result)
#terms needed
polr.fit <- polr(result ~ home + opponent_rank, data = matches, Hess = T)
drop1(polr.fit, test = "Chisq")
anova(polr.fit, update(polr.fit, . ~ . + home:opponent_rank))
#odds ratios, 95% conf int
b <- summary(polr.fit)$coef[1:2, ]
round(exp(cbind(b[, 1], b[, 1] - 1.96 * b[, 2], b[, 1] + 1.96 * b[, 2])), 2)
#prop odds, compare AIC and separate bin mods
mult.fit <- multinom(result ~ home + opponent_rank, data = matches)
c(polr = AIC(polr.fit), multinomial = AIC(mult.fit))
exp(coef(glm(result >= "Draw" ~ home + opponent_rank, family = binomial, data = matches)))
exp(coef(glm(result >= "Win" ~ home + opponent_rank, family = binomial, data = matches)))
#estimated prob
new.data <- expand.grid(home = 0:1, opponent_rank = c(4, 12, 20))
cbind(new.data, round(predict(polr.fit, new.data, type = "probs"), 2))
#without match 8, ordinal and Poisson
polr.fit8 <- update(polr.fit, data = matches[-8, ])
exp(cbind(all = coef(polr.fit), no8 = coef(polr.fit8)))
drop1(polr.fit8, test = "Chisq")
pois.fit <- glm(goals_scored ~ home + opponent_rank, family = poisson, data = matches)
pois.fit8 <- update(pois.fit, data = matches[-8, ])
exp(cbind(all = coef(pois.fit), no8 = coef(pois.fit8)))
summary(pois.fit)$coef
summary(pois.fit8)$coef

#Home matches (OR 5.25) and weaker opponents (OR 1.13 per place) linked to better results, hardly changed without match 8 unlike the Poisson goals model
