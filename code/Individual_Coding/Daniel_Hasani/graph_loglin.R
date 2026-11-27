# Analysis: Graphical log-linear model for position, high load, previous injury and injury
# Author: Daniel Hasani
# Purpose: log-linear model and compare it with the logistic model for injury.

players <- read.csv("data/league_players.csv", header = T)
players$position <- factor(players$position, levels = c("DEF", "GK", "MID", "FWD"))
players$high <- ifelse(players$training_load >= 4, "Yes", "No")
players$prev <- ifelse(players$prev_injuries >= 1, "Yes", "No")
#four-way table
cells <- as.data.frame(table(players[, c("position", "high", "prev", "injured")]))
ftable(xtabs(Freq ~ position + high + prev + injured, data = cells))
#injury rate by high load and previous injury
rates <- tapply(players$injured, list(players$prev, players$high), mean)
round(rates, 3)
barplot(rates, beside = T, legend.text = c("No previous injury", "Previous injury"), args.legend = list(x = "topleft"), names.arg = c("Load 1-3", "Load 4-5"), ylab = "Proportion injured", ylim = c(0, 0.5))
loglin1 <- glm(Freq ~ (position + high + prev + injured)^2, family = poisson, data = cells)
1 - pchisq(deviance(loglin1), df.residual(loglin1))
#drop terms
drop1(loglin1, test = "Chisq")
loglin2 <- update(loglin1, . ~ . - high:prev)
drop1(loglin2, test = "Chisq")
loglin3 <- update(loglin2, . ~ . - position:high)
drop1(loglin3, test = "Chisq")
loglin4 <- update(loglin3, . ~ . - position:injured)
drop1(loglin4, test = "Chisq")
loglin5 <- update(loglin4, . ~ . - position:prev)
drop1(loglin5, test = "Chisq")
1 - pchisq(deviance(loglin5), df.residual(loglin5))
#odds ratios for injury
terms <- c("highYes:injured1", "prevYes:injured1")
round(exp(cbind(coef(loglin5)[terms], confint.default(loglin5)[terms, ])), 2)
#same odds ratios from a log model 
loglin.match <- glm(Freq ~ position * high * prev + injured + high:injured + prev:injured, family = poisson, data = cells)
grouped <- aggregate(cbind(inj = injured, n = 1) ~ position + high + prev, data = players, FUN = sum)
logit.fit <- glm(cbind(inj, n - inj) ~ high + prev, family = binomial, data = grouped)
round(cbind(loglinear = exp(coef(loglin.match)[terms]), logistic = exp(coef(logit.fit)[-1])), 4)
#fit and res
1 - pchisq(deviance(logit.fit), df.residual(logit.fit))
par(mfrow = c(1, 2))
plot(fitted(logit.fit), rstandard(logit.fit), xlab = "Fitted probability", ylab = "Standardised deviance residuals")
abline(h = 0, lty = 2)
qqnorm(rstandard(logit.fit))
qqline(rstandard(logit.fit))
par(mfrow = c(1, 1))

#Injury linked to high load (odds ratio 2.09) and previous injury (odds ratio 2.82), position independent of the rest
