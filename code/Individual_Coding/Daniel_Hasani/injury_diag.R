# Analysis: Checking the logistic model for player injury
# Author: Daniel Hasani
# Purpose: Injury model check drop terms by LRT, then leverage, Cook's distance and grouped observed vs expected counts.
players <- read.csv("data/league_players.csv", header = T)
players$position <- factor(players$position)
#model
injury.glm <- glm(injured ~ training_load * position + prev_injuries + age + minutes_played + bmi, family = binomial, data = players)
#is load by position interaction necessary
injury.add <- update(injury.glm, . ~ . - training_load:position)
anova(injury.add, injury.glm, test = "Chisq")
drop1(injury.add, test = "Chisq")
#smaller model
injury.fit <- glm(injured ~ training_load + prev_injuries + age, family = binomial, data = players)
anova(injury.fit, injury.add, test = "Chisq")
summary(injury.fit)
#residual deviance 
mean(hatvalues(injury.fit))
4 / nrow(players)
sum(hatvalues(injury.fit) > 2 * 4 / nrow(players))
#Cook's distances
plot(cooks.distance(injury.fit), type = "h", xlab = "Obs. number", ylab = "Cook's distance")
max(cooks.distance(injury.fit))
#grouping players
groups <- cut(fitted(injury.fit), quantile(fitted(injury.fit), seq(0, 1, 0.1)), include.lowest = T)
obs <- tapply(players$injured, groups, sum)
expd <- tapply(fitted(injury.fit), groups, sum)
n <- tapply(players$injured, groups, length)
cbind(n, observed = obs, expected = round(expd, 1))
#Pearson statistic
X2 <- sum((obs - expd)^2 / (expd * (1 - expd / n)))
X2
1 - pchisq(X2, 8)

#Final injury model keeps load, previous injuries and age, no influential players and no clear lack of fit (p = 0.061)
