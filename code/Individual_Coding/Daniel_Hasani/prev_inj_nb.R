# Analysis: Negative binomial model for previous injury counts
# Author: Daniel Hasani
# Purpose: Compare Poisson, quasi-Poisson and negative binomial models for previous injuries.

library(MASS)
players <- read.csv("data/league_players.csv", header = T)
players$position <- factor(players$position, levels = c("DEF", "GK", "MID", "FWD"))
players$mins <- players$minutes_played / 1000
#mean and var
mean(players$prev_injuries)
var(players$prev_injuries)
#Poisson and dispersion
pois.fit <- glm(prev_injuries ~ age + training_load + position + mins + bmi, family = poisson, data = players)
sum(residuals(pois.fit, type = "pearson")^2) / df.residual(pois.fit)
#quasi-Poisson and negative bin
quasi.fit <- update(pois.fit, family = quasipoisson)
nb.fit <- glm.nb(prev_injuries ~ age + training_load + position + mins + bmi, data = players)
summary(nb.fit)
#strd errors
round(cbind(poisson = sqrt(diag(vcov(pois.fit))), quasi = sqrt(diag(vcov(quasi.fit))), negbin = sqrt(diag(vcov(nb.fit)))), 3)
#terms needed
drop1(pois.fit, test = "Chisq")
drop1(quasi.fit, test = "F")
drop1(nb.fit, test = "Chisq")
#Poisson vs negative bin
AIC(pois.fit, nb.fit)
1 - pchisq(2 * (logLik(nb.fit) - logLik(pois.fit)), 1)
#obs vs exp counts
k <- 0:4
expd <- cbind(observed = as.vector(table(players$prev_injuries)), poisson = sapply(k, function(x) sum(dpois(x, fitted(pois.fit)))), negbin = sapply(k, function(x) sum(dnbinom(x, mu = fitted(nb.fit), size = nb.fit$theta))))
round(expd, 1)
barplot(t(expd), beside = T, names.arg = k, legend.text = colnames(expd), xlab = "Previous injuries", ylab = "Players")
#var against mean in ten groups
groups <- cut(fitted(nb.fit), quantile(fitted(nb.fit), seq(0, 1, 0.1)), include.lowest = T)
m <- tapply(players$prev_injuries, groups, mean)
v <- tapply(players$prev_injuries, groups, var)
plot(m, v, xlab = "Group mean", ylab = "Group variance", ylim = c(0, max(v)))
curve(x * 1, add = T, lty = 2)
curve(x + x^2 / nb.fit$theta, add = T)
#residuals
plot(fitted(nb.fit), rstandard(nb.fit), xlab = "Fitted values", ylab = "Standardised deviance residuals")
abline(h = 0, lty = 2)

#Overdispersed (1.31), negative binomial fits better than Poisson (AIC 1625.9 vs 1648.3), no variable linked to previous injuries
