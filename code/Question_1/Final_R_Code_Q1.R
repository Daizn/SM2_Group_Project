# Analysis: Q1 final code - training load, age and injury
# Author: Nuuh Muhammad, Yurii Simkiv
# Purpose: Results used in the report for Question 1, from q1_week3.R, q1_week4.R, q1_week6_8.R and
# Q1_yurii.R.

#data: age band, high load (4-5) and age centred at 25
players <- read.csv("data/league_players.csv")
players$age_band <- cut(players$age, breaks = c(0, 22, 26, 100), labels = c("<=22", "23-26", "27+"))
players$high <- ifelse(players$training_load >= 4, 1, 0)
players$age_c <- players$age - 25

#players, clubs, missing values, age range, number and proportion injured
c(nrow(players), length(unique(players$team)), sum(is.na(players)), range(players$age))
c(sum(players$injured), mean(players$injured))

#injury rates by previous injuries (0, 1, 2, 3 or more), training load, and high load and age band
tapply(players$injured, cut(players$prev_injuries, c(-1, 0, 1, 2, 100)), mean)
tapply(players$injured, players$training_load, mean)
rates <- tapply(players$injured, list(players$high, players$age_band), mean)
rates
table(players$age_band, players$high, players$injured)
round(cor(players[, c("age", "training_load", "prev_injuries")]), 2)

#share of players and of injuries aged 27+ on high load, and Ashford United players in that group
old.high <- players$age >= 27 & players$high == 1
c(mean(old.high), sum(players$injured[old.high]) / sum(players$injured))
players[old.high & players$team == "Ashford United", ]

#odds ratios with 95% conf int, first for high load within each age band
or <- function(m) round(exp(cbind(OR = coef(m), confint.default(m))), 2)
or(glm(injured ~ age_band + age_band:high, family = binomial, data = players))

#final model, and tests of the interaction and previous injuries
load.int <- glm(injured ~ age_c * training_load + prev_injuries, family = binomial, data = players)
summary(load.int)
drop1(load.int, test = "Chisq")

#terms not needed: minutes, position and bmi; load as five levels; load by previous injuries
anova(load.int, update(load.int, . ~ . + minutes_played + position + bmi), test = "Chisq")
anova(load.int, update(load.int, . ~ age_c * factor(training_load) + prev_injuries), test = "Chisq")
load.prev <- update(load.int, . ~ . + training_load:prev_injuries)
anova(load.int, load.prev, test = "Chisq")

#odds ratios for load at a given age, for age at training loads 2 and 5, and for previous injuries
load.or <- function(a, f = . ~ .) {
  d <- transform(players, age_c = age - a)
  or(update(load.int, f, data = d))["training_load", ]
}
sapply(c(18, 22, 26, 30), load.or)
sum(players$age <= 18)
sapply(c(2, 5), function(l) {
  d <- transform(players, training_load = training_load - l)
  or(update(load.int, data = d))["age_c", ]
})
or(load.int)["prev_injuries", ]

#estimated chance of injury with 95% conf int, with one previous injury (the median)
median(players$prev_injuries)
chance <- function(load, age) {
  new <- data.frame(training_load = load, age_c = age - 25, prev_injuries = 1)
  pr <- predict(load.int, new, se.fit = T)
  plogis(cbind(p = pr$fit, lower = pr$fit - 1.96 * pr$se.fit, upper = pr$fit + 1.96 * pr$se.fit))
}
cbind(load = c(2, 5), age = c(22, 22, 30, 30), round(chance(c(2, 5), c(22, 22, 30, 30)), 2))

#Figure 1: injury rate by age band, and estimated chance of injury at ages 22, 26 and 30
par(mfrow = c(1, 2), mar = c(4, 4, 1, 1))
barplot(rates, beside = T, col = c("grey50", "red3"), ylim = c(0, 0.7),
        names.arg = c("22 or under", "23-26", "27+"), xlab = "Age band", ylab = "Injury rate",
        legend.text = c("Load 1-3", "Load 4-5"), args.legend = list(x = "topleft", bty = "n"))
plot(NA, xlim = c(1, 5), ylim = c(0, 0.7), xlab = "Training load",
     ylab = "Estimated chance of injury")
cols <- c("grey60", "black", "red3")
l <- seq(1, 5, 0.1)
for (i in 1:3) {
  p <- chance(l, c(22, 26, 30)[i])
  polygon(c(l, rev(l)), c(p[, 2], rev(p[, 3])), col = adjustcolor(cols[i], 0.2), border = NA)
  lines(l, p[, 1], col = cols[i], lty = 4 - i, lwd = 2)
}
legend("topleft", c("Age 22", "Age 26", "Age 30"), col = cols, lty = 3:1, lwd = 2, bty = "n")
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

#observed and expected injuries in g groups of predicted risk, tested for 5 to 25 groups
#for the final model and with the load by previous injuries interaction added
p.hat <- fitted(load.int)
risk <- function(g, p = p.hat) {
  grp <- cut(p, quantile(p, seq(0, 1, 1 / g)), include.lowest = T)
  cbind(n = table(grp), obs = tapply(players$injured, grp, sum), exp = tapply(p, grp, sum))
}
risk.test <- function(g, p = p.hat) {
  r <- risk(g, p)
  X2 <- sum((r[, "obs"] - r[, "exp"])^2 / (r[, "exp"] * (1 - r[, "exp"] / r[, "n"])))
  c(groups = g, X2 = X2, p = pchisq(X2, g - 2, lower.tail = F))
}
round(risk(10), 1)
round(sapply(5:25, risk.test), 3)
round(sapply(5:25, risk.test, p = fitted(load.prev)), 3)

#observed and expected injuries by training load for ages 27+, and for those on high load
old <- players$age >= 27
old.fit <- rbind(Observed = tapply(players$injured[old], players$training_load[old], sum),
                 Expected = tapply(p.hat[old], players$training_load[old], sum))
round(old.fit, 1)
c(sum(players$injured[old.high]), sum(p.hat[old.high]))

#Figure A1: observed against expected injury rates in ten groups (two largest gaps in red), and
#observed and expected injuries by training load for ages 27+
r <- risk(10)
par(mfrow = c(1, 2), mar = c(4, 4, 1, 1))
plot(r[, "exp"] / r[, "n"], r[, "obs"] / r[, "n"], xlim = c(0, 0.65), ylim = c(0, 0.65), pch = 19,
     col = ifelse(1:10 %in% c(1, 9), "red3", "grey50"), xlab = "Expected injury rate",
     ylab = "Observed injury rate")
abline(0, 1, lty = 2)
barplot(old.fit, beside = T, col = c("red3", "grey50"), ylim = c(0, 25),
        xlab = "Training load (ages 27+)", ylab = "Players injured", legend.text = T,
        args.legend = list(x = "topleft", bty = "n"))
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2) + 0.1)

#without the five most influential players; load odds ratio at 30 with club effects, and with the
#load by previous injuries interaction (one previous injury)
top5 <- order(cooks.distance(load.int), decreasing = T)[1:5]
drop1(update(load.int, data = players[-top5, ]), test = "Chisq")
load.or(30, . ~ . + team)
load.or(30, . ~ . + training_load:I(prev_injuries - 1))
