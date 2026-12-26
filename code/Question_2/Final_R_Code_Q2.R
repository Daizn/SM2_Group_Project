# Analysis: Q2 final code - goals scored and results
# Author: Owen Warner, Rayan Suleman
# Purpose: Results used in the report for Question 2, from Owen's Week 6 and Week 8-9 scripts and
# Rayan's q2_week3.R, with a model for results.

library(MASS)
library(nnet)

#data: result (loss, draw or win) and third of the table (positions 1-8, 10-16 and 17-24)
ashford <- read.csv("data/ashford_matches.csv")
ashford$home_away <- factor(ashford$home_away)
ashford$result <- factor(sign(ashford$goals_scored - ashford$goals_conceded), levels = -1:1,
                         labels = c("Loss", "Draw", "Win"), ordered = T)
ashford$third <- cut(ashford$opponent_rank, c(0, 8, 16, 24), labels = c("Top", "Middle", "Bottom"))

#opponents played home and away, mean goals, results, and the 8-0 win (match 8)
table(ashford$opponent_rank, ashford$home_away)
tapply(ashford$goals_scored, ashford$home_away, mean)
tapply(ashford$goals_scored, list(ashford$third, ashford$home_away), mean)
table(ashford$home_away, ashford$result)
ashford[8, ]

#final model for goals: terms not needed (interaction and curve), then terms needed
additive <- glm(goals_scored ~ opponent_rank + home_away, family = poisson, data = ashford)
anova(additive, update(additive, . ~ . + opponent_rank:home_away), test = "Chisq")
anova(additive, update(additive, . ~ . + I(opponent_rank^2)), test = "Chisq")
drop1(additive, test = "Chisq")
summary(additive)

#rate ratios, and expected goals away to the top and at home to the bottom side, with 95% conf int
ratio <- function(m) round(exp(cbind(ratio = coef(m), confint.default(m))), 3)
goals <- function(m) {
  pr <- predict(m, data.frame(opponent_rank = c(1, 24), home_away = c("Away", "Home")), se.fit = T)
  round(exp(cbind(pr$fit, lower = pr$fit - 1.96 * pr$se.fit, upper = pr$fit + 1.96 * pr$se.fit)), 2)
}
ratio(additive)
goals(additive)

#goodness of fit (approximate, as expected goals are small) and overdispersion
max(fitted(additive))
pchisq(deviance(additive), df = df.residual(additive), lower.tail = F)
sum(residuals(additive, type = "pearson")^2) / df.residual(additive)

#Figure A2: standardised deviance residuals against fitted values and on a normal Q-Q plot
r <- rstandard(additive)
par(mfrow = c(1, 2))
plot(fitted(additive), r, xlab = "Fitted values", ylab = "Standardised deviance residuals")
abline(h = 0, lty = 2)
qqnorm(r, main = "")
qqline(r)
par(mfrow = c(1, 1))

#two largest Cook's distances
sort(cooks.distance(additive), decreasing = T)[1:2]

#goals without the 8-0 win
refit <- update(additive, data = ashford[-8, ])
ratio(refit)
goals(refit)

#proportional odds model for results, with and without the 8-0 win, and AIC of a multinomial model
result.fit <- polr(result ~ opponent_rank + home_away, data = ashford, Hess = T)
result.refit <- update(result.fit, data = ashford[-8, ])
for (m in list(result.fit, result.refit)) print(list(ratio(m), drop1(m, test = "Chisq")))
AIC(result.fit, multinom(result ~ opponent_rank + home_away, data = ashford, trace = F))

#estimated chance of a win with 95% conf int, first against a side finishing 12th
win <- function(rank, home) {
  x <- cbind(rank, home, -1)
  v <- c("opponent_rank", "home_awayHome", "Draw|Win")
  eta <- c(x %*% c(coef(result.fit), result.fit$zeta)[v])
  se <- sqrt(diag(x %*% vcov(result.fit)[v, v] %*% t(x)))
  plogis(cbind(p = eta, lower = eta - 1.96 * se, upper = eta + 1.96 * se))
}
cbind(home = 0:1, round(win(12, 0:1), 2))

#Figure 2: goals with the fitted model (home points moved right, away left), and chance of a win
cols <- c(Away = "grey50", Home = "red3")
r <- 1:24
par(mfrow = c(1, 2), mar = c(4, 4, 1, 1))
plot(ashford$opponent_rank + ifelse(ashford$home_away == "Home", 0.3, -0.3), ashford$goals_scored,
     col = cols[ashford$home_away], pch = c(17, 19)[ashford$home_away],
     xlab = "Opponent's final league position", ylab = "Goals scored")
for (h in c("Away", "Home")) {
  lines(r, predict(additive, data.frame(opponent_rank = r, home_away = h), type = "response"),
        col = cols[h], lwd = 2, lty = ifelse(h == "Home", 1, 2))
}
legend("topleft", c("Home", "Away"), col = cols[2:1], pch = c(19, 17), lty = 1:2, lwd = 2, bty = "n")
plot(NA, xlim = c(1, 24), ylim = c(0, 1), xlab = "Opponent's final league position",
     ylab = "Estimated chance of a win")
for (h in 0:1) {
  p <- win(r, h)
  polygon(c(r, rev(r)), c(p[, 2], rev(p[, 3])), col = adjustcolor(cols[h + 1], 0.2), border = NA)
  lines(r, p[, 1], col = cols[h + 1], lwd = 2, lty = 2 - h)
}
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)
