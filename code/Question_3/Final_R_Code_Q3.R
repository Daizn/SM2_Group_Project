# Analysis: Q3 final code - training load and club variation
# Author: Daniel Hasani
# Purpose: Complete analysis for Question 3, combining the four Q3 scripts: contingency tables,
# proportional odds model, model checks and differences between clubs.

library(MASS)
library(nnet)
library(lme4)

#data
players <- read.csv("data/league_players.csv", header = T)
players$load <- factor(players$training_load, levels = 1:5, ordered = T)
players$high <- ifelse(players$training_load >= 4, 1, 0)
players$position <- factor(players$position, levels = c("DEF", "GK", "MID", "FWD"))
players$mins <- players$minutes_played / 1000
players$team <- factor(players$team)

#missing values, number of clubs and players at each load level
colSums(is.na(players))
nlevels(players$team)
table(players$training_load)

#min played three equal-sized groups
players$mins_group <- cut(players$minutes_played, breaks = quantile(players$minutes_played, c(0, 1/3, 2/3, 1)), labels = c("Low", "Mid", "High"), include.lowest = T)

#chi-squared tests: pos and high load, min group and high load, pos and min group
chisq.test(table(players$position, players$high), correct = F)
prop.table(table(players$mins_group, players$high), 1)
chisq.test(table(players$mins_group, players$high), correct = F)
chisq.test(table(players$position, players$mins_group), correct = F)

#median min played by pos
tapply(players$minutes_played, players$position, median)

#marginal odds ratios high load compared to defenders
marg.fit <- glm(high ~ position, family = binomial, data = players)
exp(cbind(coef(marg.fit), confint.default(marg.fit)))

#log-linear models for three way table: pos and high load independent given min group, then
#the same association between pos and high load in every min group
cells <- as.data.frame(table(players[, c("position", "high", "mins_group")]))
loglin1 <- glm(Freq ~ position * mins_group + high * mins_group, family = poisson, data = cells)
loglin2 <- update(loglin1, . ~ . + position:high)
anova(loglin1, loglin2, test = "Chisq")

#odds ratios of high load for each pos, adjusted for min group
k <- c("positionGK:high1", "positionMID:high1", "positionFWD:high1")
exp(cbind(coef(loglin2)[k], confint.default(loglin2)[k, ]))

#proportional odds model with all five candidate explanatory variables
polr.full <- polr(load ~ position + mins + age + prev_injuries + bmi, data = players, Hess = T)
drop1(polr.full, test = "Chisq")

#final model after dropping bmi, age and prev injuries
polr.fit <- polr(load ~ position + mins, data = players, Hess = T)
anova(polr.fit, polr.full)
drop1(polr.fit, test = "Chisq")

#effect of min depend on pos
anova(polr.fit, update(polr.fit, . ~ . + position:mins))

#odds ratios with 95% conf int
round(exp(cbind(coef(polr.fit), confint.default(polr.fit))), 2)

#estimated prob of high load (levels 4 and 5) with 95% conf int: a defender at the quartiles of min, then each pos at the median
q <- quantile(players$mins, c(0.25, 0.75, 0.5))
x <- cbind(GK = c(0, 0, 0, 1, 0, 0), MID = c(0, 0, 0, 0, 1, 0), FWD = c(0, 0, 0, 0, 0, 1), mins = q[c(1, 2, 3, 3, 3, 3)], cut = -1)
rownames(x) <- c("DEF lower quartile", "DEF upper quartile", "DEF median", "GK median", "MID median", "FWD median")
v <- c("positionGK", "positionMID", "positionFWD", "mins", "3|4")
eta <- c(x %*% c(coef(polr.fit), polr.fit$zeta)[v])
se <- sqrt(diag(x %*% vcov(polr.fit)[v, v] %*% t(x)))
round(plogis(cbind(p = eta, lower = eta - 1.96 * se, upper = eta + 1.96 * se)), 2)

#same model with the sparse level 1 merged into level 2
players$load4 <- factor(pmax(players$training_load, 2), levels = 2:5, ordered = T)
polr.m <- polr(load4 ~ position + mins, data = players, Hess = T)
round(exp(cbind(coef(polr.m), confint.default(polr.m))), 2)

#multinomial model with the same variables, compare AIC with the final model
mult.fit <- multinom(load ~ position + mins, data = players, trace = F)
AIC(polr.fit, mult.fit)

#goodness of fit of the final model: ten groups by expected load, observed against expected players at each load level
pr5 <- fitted(polr.fit)
score <- c(pr5 %*% 1:5)
groups5 <- cut(score, quantile(score, seq(0, 1, 0.1)), include.lowest = T)
expd5 <- rowsum(pr5, groups5)
X2.5 <- sum((table(groups5, players$load) - expd5)^2 / expd5)
c(X2 = X2.5, df = 8 * 4 + 3, p = 1 - pchisq(X2.5, 8 * 4 + 3))

#check proportional odds: differences of cumulative logits from the multinomial fit
new.data2 <- expand.grid(position = levels(players$position), mins = quantile(players$mins, c(0.1, 0.3, 0.5, 0.7, 0.9)))
mult.lcp <- qlogis(apply(predict(mult.fit, new.data2, type = "probs"), 1, cumsum)[1:4, ])
apply(mult.lcp[2:4, ] - mult.lcp[1:3, ], 1, summary)
diff(polr.fit$zeta)

#binary model for high load and the same model at the other cut-offs: load 3 or more and load 5
glm.fit1 <- glm(high ~ position + mins, family = binomial, data = players)
glm.cut3 <- update(glm.fit1, I(training_load >= 3) ~ .)
glm.cut5 <- update(glm.fit1, I(training_load >= 5) ~ .)

#forward odds ratio at each cut-off
sapply(list(cut3 = glm.cut3, cut4 = glm.fit1, cut5 = glm.cut5), function(m) round(exp(c(coef(m)["positionFWD"], confint.default(m)["positionFWD", ])), 2))

#prob of high load at the median min for each pos from the high load model, with 95% conf int
pr <- predict(glm.fit1, data.frame(position = levels(players$position), mins = median(players$mins)), se.fit = T)
round(plogis(cbind(p = pr$fit, lower = pr$fit - 1.96 * pr$se.fit, upper = pr$fit + 1.96 * pr$se.fit)), 2)

#largest Cook's distance
max(cooks.distance(glm.fit1))

#group the players into ten groups by fitted probability, Pearson statistic for observed against expected
groups <- cut(fitted(glm.fit1), quantile(fitted(glm.fit1), seq(0, 1, 0.1)), include.lowest = T)
obs <- tapply(players$high, groups, sum)
expd <- tapply(fitted(glm.fit1), groups, sum)
n <- tapply(players$high, groups, length)
X2 <- sum((obs - expd)^2 / (expd * (1 - expd / n)))
c(X2 = X2, p = 1 - pchisq(X2, 8))

#clubs differ before and after accounting for pos and min
anova(polr(load ~ 1, data = players), polr(load ~ team, data = players))
polr.club <- update(polr.fit, . ~ . + team)
anova(polr.fit, polr.club)

#Ashford United in the five-level model: odds ratio relative to the average of the 24 clubs, with 95% conf int
#(Ashford United is the baseline club, so its effect is minus the mean of the 24 club coefficients)
k <- paste0("team", levels(players$team)[-1])
e <- -sum(coef(polr.club)[k]) / 24
se <- sqrt(sum(vcov(polr.club)[k, k])) / 24
round(exp(c(e, e - 1.96 * se, e + 1.96 * se)), 2)

#binary model with a random intercept for club
glmer.fit <- glmer(high ~ position + mins + (1 | team), family = binomial, data = players)
s2 <- VarCorr(glmer.fit)$team[1]
sqrt(s2)

#odds range for 95% of clubs relative to an average club
exp(c(-1.96, 1.96) * sqrt(s2))

#proportion of the variation that is between clubs (intraclass correlation)
s2 / (s2 + pi^2 / 3)

#rand intercept compared with no club effects, and clubs as fixed effects in the same binary model
anova(glmer.fit, glm.fit1)
anova(glm.fit1, update(glm.fit1, . ~ . + team), test = "Chisq")

#club effects as odds ratios with 95% int, sorted, Ashford United in red
re <- ranef(glmer.fit, condVar = T)$team
re.se <- sqrt(attr(re, "postVar")[1, 1, ])
club <- cbind(blup = re[, 1], lower = re[, 1] - 1.96 * re.se, upper = re[, 1] + 1.96 * re.se)
rownames(club) <- rownames(re)
club <- club[order(club[, 1]), ]
club <- exp(club)
round(club, 2)
cols <- ifelse(rownames(club) == "Ashford United", "red3", "grey50")
par(mar = c(8, 4, 1, 1))
plot(1:24, club[, 1], ylim = range(club), pch = 19, col = cols, xaxt = "n", xlab = "", ylab = "Odds ratio", log = "y")
segments(1:24, club[, 2], 1:24, club[, 3], col = cols)
axis(1, at = 1:24, labels = FALSE)
mtext(rownames(club), side = 1, line = 1, at = 1:24, las = 2, col = ifelse(rownames(club) == "Ashford United", "red3", "black"), cex = 0.9)
abline(h = 1, lty = 2)
par(mar = c(5, 4, 4, 2) + 0.1)

#Ashford United: odds ratio relative to an average club, players not on and on high load, league proportion
round(club["Ashford United", ], 2)
table(players$high[players$team == "Ashford United"])
mean(players$high)

#95% conf int for the club sd (run last: profiling changes the fitted model, so ranef() must come first)
confint(glmer.fit, parm = "theta_", method = "profile")
