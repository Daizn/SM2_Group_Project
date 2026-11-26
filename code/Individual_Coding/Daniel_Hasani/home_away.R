# Author: Daniel Hasani
# Purpose: Did Ashford score more goals at home than away?
# Analysis: Poisson regression with model fit and residual checks.

matches <- read.csv("data/ashford_matches.csv")
matches$home_away <- factor(matches$home_away)
#home or away stat and opponent rank included
ashford_glm <- glm(goals_scored ~ home_away + opponent_rank, family = poisson,data = matches)
summary(ashford_glm)
#overall model fit
1 - pchisq(ashford_glm$deviance, ashford_glm$df.residual)
# residuals or patterns
plot(fitted(ashford_glm), rstandard(ashford_glm), xlab = "Fitted values", ylab = "Standardised deviance residuals")
abline(h = 0, lty = 2)
# Large influential data checks
plot(cooks.distance(ashford_glm), type = "h", xlab = "Match number", ylab = "Cook's distance")

#Ashford scored more goals at home than away (p = 0.011), model fits (p = 0.221) but match 8 is very influential
