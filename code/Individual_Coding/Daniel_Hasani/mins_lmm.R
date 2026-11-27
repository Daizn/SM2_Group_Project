# Analysis: Linear mixed model for minutes played by club
# Author: Daniel Hasani
# Purpose: Week 10, random intercept for club in a normal model for minutes played, with checks.

library(lme4)
players <- read.csv("data/league_players.csv", header = T)
players$position <- factor(players$position, levels = c("DEF", "GK", "MID", "FWD"))
players$team <- factor(players$team)
#minutes by club
par(mar = c(9, 4, 1, 1))
boxplot(minutes_played ~ team, data = players, las = 2, xlab = "", ylab = "Minutes played")
#drop terms
lmm.full <- lmer(minutes_played ~ position + age + training_load + prev_injuries + bmi + (1 | team), data = players, REML = F)
drop1(lmm.full, test = "Chisq")
lmm.fit <- update(lmm.full, . ~ . - age - bmi - prev_injuries)
drop1(lmm.fit, test = "Chisq")
#final model
lmm.fit <- update(lmm.fit, REML = T)
summary(lmm.fit)
confint(lmm.fit, method = "profile")
# correlation
vc <- as.data.frame(VarCorr(lmm.fit))$vcov
vc[1] / sum(vc)
#cpt needed?
lm.fit <- lm(minutes_played ~ position + training_load, data = players)
anova(update(lmm.fit, REML = F), lm.fit)
#random slope for training load
lmm.slope <- lmer(minutes_played ~ position + training_load + (training_load | team), data = players, REML = F)
anova(update(lmm.fit, REML = F), lmm.slope)
#complete, partial and no pooling
lm.team <- lm(minutes_played ~ position + training_load + team, data = players)
round(cbind(complete = coef(lm.fit), partial = fixef(lmm.fit), none = coef(lm.team)[1:5]), 1)
#club effects
re <- ranef(lmm.fit)$team
round(re[order(re[, 1]), , drop = F], 1)
#residuals
plot(fitted(lmm.fit), residuals(lmm.fit, type = "pearson"), xlab = "Fitted values", ylab = "Pearson residuals")
abline(h = 0, lty = 2)
boxplot(residuals(lmm.fit) ~ players$team, las = 2, xlab = "", ylab = "Residuals")
abline(h = 0, lty = 2)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 2))
qqnorm(residuals(lmm.fit, type = "pearson"), main = "QQ-plot: residuals")
qqline(residuals(lmm.fit, type = "pearson"))
qqnorm(re[, 1], main = "QQ-plot: club effects")
qqline(re[, 1])
par(mfrow = c(1, 1))

#Position and training load kept, only 2% of variation between clubs, random intercept (p = 0.18) and slope (p = 0.93) not needed
