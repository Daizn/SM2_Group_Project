# Analysis: Q3 final code - training load and club variation
# Author: Daniel Hasani
# Purpose: Results used in the report for Question 3, from the four Q3 scripts.

library(MASS)
library(nnet)
library(lme4)

#data: load as an ordered factor, high load (4-5), defenders as baseline and min in thousands
players <- read.csv("data/league_players.csv")
players$load <- factor(players$training_load, ordered = T)
players$high <- ifelse(players$training_load >= 4, 1, 0)
players$position <- factor(players$position, levels = c("DEF", "GK", "MID", "FWD"))
players$mins <- players$minutes_played / 1000
players$team <- factor(players$team)

#players at each load level; players, median min and share on each load level for each pos
table(players$load)
table(players$position)
tapply(players$minutes_played, players$position, median)
round(100 * prop.table(table(players$position, cut(players$training_load, c(0, 2, 3, 5))), 1), 1)

#high load in three equal-sized min groups, and share on high load and number of players by club
mins.group <- cut(players$mins, quantile(players$mins, 0:3 / 3), include.lowest = T)
prop.table(table(mins.group, players$high), 1)
chisq.test(table(mins.group, players$high), correct = F)
round(100 * sort(tapply(players$high, players$team, mean)))
range(table(players$team))

#proportional odds models: odds ratios with 95% conf int, unadjusted, with all variables and final
or <- function(m) round(exp(cbind(OR = coef(m), confint.default(m))), 2)
polr.fit <- polr(load ~ position + mins, data = players, Hess = T)
polr.full <- update(polr.fit, . ~ . + age + prev_injuries + bmi)
or(update(polr.fit, . ~ position))
or(update(polr.fit, . ~ mins))
or(polr.full)
or(polr.fit)

#age, prev injuries and bmi; pos by min interaction; pos and min; AIC of a multinomial model
anova(polr.fit, polr.full)
anova(polr.fit, update(polr.fit, . ~ . + position:mins))
drop1(polr.fit, test = "Chisq")
AIC(polr.fit, multinom(load ~ position + mins, data = players, trace = F))

#estimated prob of high load with 95% conf int for a defender at the quartiles of min
ci <- function(fit, se) {
  round(plogis(cbind(p = fit, lower = fit - 1.96 * se, upper = fit + 1.96 * se)), 2)
}
x <- cbind(quantile(players$mins, c(0.25, 0.75)), -1)
v <- c("mins", "3|4")
ci(c(x %*% c(coef(polr.fit), polr.fit$zeta)[v]), sqrt(diag(x %*% vcov(polr.fit)[v, v] %*% t(x))))

#goodness of fit in ten groups by expected load, and number of the 50 expected counts below 5
split <- function(x, g) cut(x, quantile(x, seq(0, 1, 1 / g)), include.lowest = T)
groups <- split(c(fitted(polr.fit) %*% 1:5), 10)
expd <- rowsum(fitted(polr.fit), groups)
X2 <- sum((table(groups, players$load) - expd)^2 / expd)
c(X2 = X2, df = 8 * 4 + 3, p = 1 - pchisq(X2, 8 * 4 + 3), small = sum(expd < 5))

#binary models for load 3 or more, high load and load 5: odds ratios, and prob at the median min
glm.high <- glm(high ~ position + mins, family = binomial, data = players)
new <- data.frame(position = levels(players$position), mins = median(players$mins))
glm.3 <- update(glm.high, training_load >= 3 ~ .)
glm.5 <- update(glm.high, training_load >= 5 ~ .)
for (m in list(glm.3, glm.high, glm.5)) {
  pr <- predict(m, new, se.fit = T)
  print(list(or(m), cbind(new, ci(pr$fit, pr$se.fit))))
}

#high load model: goodness of fit in 5 to 25 groups by fitted probability
p.hat <- fitted(glm.high)
round(sapply(5:25, function(g) {
  groups <- split(p.hat, g)
  expd <- tapply(p.hat, groups, sum)
  X2 <- sum((tapply(players$high, groups, sum) - expd)^2 / (expd * (1 - expd / table(groups))))
  c(groups = g, X2 = X2, p = 1 - pchisq(X2, g - 2))
}), 3)

#differences between clubs after accounting for pos and min, on five levels and for high load
polr.club <- update(polr.fit, . ~ . + team)
anova(polr.fit, polr.club)
round(exp(coef(polr.club)[1:4]), 2)
glm.club <- update(glm.high, . ~ . + team)
anova(glm.high, glm.club, test = "Chisq")

#Ashford United against the average of the 24 clubs, with a separate effect for each club
#(it is the baseline club, so its effect is minus the mean of the 24 club coefficients)
k <- paste0("team", levels(players$team)[-1])
e <- -sum(coef(glm.club)[k]) / 24
round(exp(e + c(0, -1.96, 1.96) * sqrt(sum(vcov(glm.club)[k, k])) / 24), 2)

#random intercept for club: club sd, odds range for 95% of clubs, and club effects on a Q-Q plot
glmer.fit <- glmer(high ~ position + mins + (1 | team), family = binomial, data = players)
s <- sqrt(VarCorr(glmer.fit)$team[1])
c(s, exp(c(-1.96, 1.96) * s))
re <- ranef(glmer.fit, condVar = T)$team
qqnorm(re[, 1], main = "")
qqline(re[, 1])

#Figure 3: club effects as odds ratios with 95% int, sorted, Ashford United in red
se <- sqrt(attr(re, "postVar")[1, 1, ])
club <- exp(cbind(OR = re[, 1], lower = re[, 1] - 1.96 * se, upper = re[, 1] + 1.96 * se))
rownames(club) <- rownames(re)
club <- club[order(club[, 1]), ]
round(club, 2)
ashford <- rownames(club) == "Ashford United"
cols <- ifelse(ashford, "red3", "grey50")
par(mar = c(7, 4, 0.3, 0.3))
plot(1:24, club[, 1], ylim = range(club), pch = 19, col = cols, xaxt = "n", yaxt = "n", xlab = "",
     ylab = "Odds ratio (log scale)", log = "y")
axis(2, at = c(0.6, 0.8, 1, 1.25, 1.6), labels = c("0.6", "0.8", "1", "1.25", "1.6"), las = 1)
segments(1:24, club[, 2], 1:24, club[, 3], col = cols)
axis(1, at = 1:24, labels = FALSE)
mtext(rownames(club), side = 1, line = 0.8, at = 1:24, las = 2, cex = 0.95,
      col = ifelse(ashford, "red3", "black"))
abline(h = 1, lty = 2)
par(mar = c(5, 4, 4, 2) + 0.1)

#Ashford United players not on and on high load, and league proportion
table(players$high[players$team == "Ashford United"])
mean(players$high)

#95% conf int for the club sd (run last, as profiling changes the fitted model)
confint(glmer.fit, parm = "theta_", method = "profile")
