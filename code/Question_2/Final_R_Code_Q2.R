# Analysis: Q2 final code - goals scored
# Author: Owen Warner, Rayan Suleman
# Purpose: Complete analysis for Question 2, combining Owen's Week 6 and Week 8-9 Poisson regression scripts
# and Rayan's q2_week3.R (additive Poisson model and rate ratios), keeping only the parts used in the report.

#data
ashford <- read.csv("data/ashford_matches.csv")
ashford$home_away <- factor(ashford$home_away)

#number of matches, range of opponent positions, mean goals home and away, mean and variance of goals
table(ashford$home_away)
range(ashford$opponent_rank)
tapply(ashford$goals_scored, ashford$home_away, mean)
c(mean = mean(ashford$goals_scored), var = var(ashford$goals_scored))

#intercept only against additive model
intercept <- glm(goals_scored ~ 1, family = poisson, data = ashford)
additive <- glm(goals_scored ~ opponent_rank + home_away, family = poisson, data = ashford)
anova(intercept, additive, test = "Chisq")

#likelihood ratio test for each term given the other
drop1(additive, test = "Chisq")

#interaction, and a curved effect of opponent rank
interaction <- update(additive, . ~ . + opponent_rank:home_away)
anova(additive, interaction, test = "Chisq")
anova(additive, update(additive, . ~ . + I(opponent_rank^2)), test = "Chisq")

#final model and rate ratios with 95% conf int
summary(additive)
exp(cbind(coef(additive), confint.default(additive)))

#expected goals with 95% conf int, home and away against the top and bottom opponents
new <- expand.grid(opponent_rank = range(ashford$opponent_rank), home_away = c("Away", "Home"))
pr <- predict(additive, new, se.fit = T)
cbind(new, round(exp(cbind(fit = pr$fit, lower = pr$fit - 1.96 * pr$se.fit, upper = pr$fit + 1.96 * pr$se.fit)), 2))

#goals against opponent position, home and away, with the fitted model (points jittered vertically)
set.seed(1)
cols <- c(Away = "grey50", Home = "red3")
plot(jitter(goals_scored, 0.5) ~ opponent_rank, data = ashford, col = cols[home_away], pch = 19,
     xlab = "Opponent's final league position", ylab = "Goals scored")
r <- sort(unique(ashford$opponent_rank))
lines(r, predict(additive, data.frame(opponent_rank = r, home_away = "Away"), type = "response"), col = "grey50", lwd = 2)
lines(r, predict(additive, data.frame(opponent_rank = r, home_away = "Home"), type = "response"), col = "red3", lwd = 2)
legend("topleft", c("Away", "Home"), col = cols, pch = 19, lwd = 2)

#goodness of fit (approximate, as expected goals are small) and overdispersion
range(fitted(additive))
pchisq(deviance(additive), df = df.residual(additive), lower.tail = F)
deviance(additive) / df.residual(additive)

#standardised deviance residuals against fitted values and on a normal Q-Q plot
par(mfrow = c(1, 2))
plot(fitted(additive), rstandard(additive), xlab = "Fitted values", ylab = "Standardised deviance residuals")
abline(h = 0, lty = 2)
qqnorm(rstandard(additive), main = "")
qqline(rstandard(additive))
par(mfrow = c(1, 1))

#largest standardised deviance residual and Cook's distance
which.max(abs(rstandard(additive)))
max(abs(rstandard(additive)))
which.max(cooks.distance(additive))
plot(cooks.distance(additive), type = "h", xlab = "Match", ylab = "Cook's distance")

#the influential match, and the refit without it
ashford[8, ]
refit <- update(additive, data = ashford[-8, ])
summary(refit)
exp(cbind(coef(refit), confint.default(refit)))
