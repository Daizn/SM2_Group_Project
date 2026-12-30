# Analysis: Q1 - training load, age and injury
# Author: Nuuh Muhammad and Yurii Simkiv, revision by Yurii Simkiv
# Purpose: Reproduce Table 1, Figure 1 and the checks for the revised Q1
# Based on the group's Final_R_Code_Q1.R and Q1_Yurii_Calculations.R.

# Step 1: Check the injury rates
players <- read.csv("data/league_players.csv")
players$age_c <- players$age - 25
players$age_band <- cut(players$age, c(0, 22, 26, Inf),
                        labels = c("Up to 22", "23-26", "27+"))
players$high_load <- players$training_load >= 4

print(c(nrow(players), length(unique(players$team)), sum(is.na(players)), range(players$age)))
print(c(sum(players$injured), mean(players$injured)))
print(with(players, tapply(injured, training_load, mean)))
print(with(players, tapply(injured, pmin(prev_injuries, 3), mean)))
rates <- with(players, tapply(injured, list(age_band, high_load), mean))
print(rates)
print(with(players, table(age_band, high_load, injured)))

older <- players$age >= 27 & players$high_load
at_ashford <- older & players$team == "Ashford United"
print(c(mean(older), sum(players$injured[older]) / sum(players$injured)))
print(c(sum(at_ashford), sum(players$injured[at_ashford])))

# Step 2: Model comparisons in Table 1
model_add <- glm(injured ~ age_c + training_load + prev_injuries,
                 data = players, family = binomial)
model_int <- update(model_add, . ~ . + age_c:training_load)
model_load_prev <- update(model_int, . ~ . + training_load:prev_injuries)
model_factor_int <- update(model_int, . ~ age_c * factor(training_load) + prev_injuries)
model_other <- update(model_int, . ~ . + minutes_played + position + bmi)

print(round(coef(model_int), 2))
print(drop1(model_int, test = "Chisq"))
print(anova(model_int, model_other, test = "Chisq"))
print(anova(model_int, model_factor_int, test = "Chisq"))
print(anova(model_int, model_load_prev, test = "Chisq"))
print(AIC(model_add, model_int, model_load_prev))

# Odds ratio for one more previous injury at a given age and load
print(exp(c(coef(model_int)["prev_injuries"], confint.default(model_int, "prev_injuries"))))

# Step 3: Compare loads 2 and 5 at ages 22, 26 and 30
# Keep previous injuries at the median for both models.

ages <- c(22, 26, 30)
stopifnot(median(players$prev_injuries) == 1)

compare_loads <- function(model, previous = 1) {
  new_players <- data.frame(
    age_c = rep(ages - 25, each = 2),
    training_load = rep(c(2, 5), length(ages)),
    prev_injuries = previous
  )

  beta <- coef(model)
  V <- vcov(model)
  X <- model.matrix(delete.response(terms(model)), new_players)
  log_odds <- drop(X %*% beta)
  p <- plogis(log_odds)

  # The same coefficients go into each prediction, so keep their covariance
  interval <- function(estimate, change) {
    SE <- sqrt(rowSums((change %*% V) * change))
    margin <- qnorm(0.975) * SE
    cbind(estimate, lower = estimate - margin, upper = estimate + margin)
  }

  risk <- 100 * plogis(interval(log_odds, X))
  rownames(risk) <- paste(new_players$age_c + 25, new_players$training_load, sep = " / ")

  load2 <- which(new_players$training_load == 2)
  load5 <- which(new_players$training_load == 5)

  # Loads 2 and 5 are three points apart. The OR is for one point.
  change <- (X[load5, ] - X[load2, ]) / 3
  OR <- exp(interval(drop(change %*% beta), change))
  rownames(OR) <- ages

  # Delta method for the difference in probabilities
  gap <- p[load5] - p[load2]
  gradient <- X * (p * (1 - p))
  gap_gradient <- gradient[load5, ] - gradient[load2, ]

  # Last row compares the gap at 30 with the gap at 22
  differences <- 100 * interval(
    c(gap, gap[3] - gap[1]),
    rbind(gap_gradient, gap_gradient[3, ] - gap_gradient[1, ])
  )
  rownames(differences) <- c(paste("Age", ages), "30 minus 22")

  list(risk = risk, differences = differences, OR = OR)
}

main <- compare_loads(model_int)
extended <- compare_loads(model_load_prev)

print(main)
print(extended)

# Step 4: Leave one club out each time to check the 30 vs 22 result
clubs <- unique(players$team)
age_gap <- numeric(length(clubs))
names(age_gap) <- clubs
for (club in clubs) {
  others <- players[players$team != club, ]
  model <- update(model_int, data = others)
  age_gap[club] <- compare_loads(model)$differences["30 minus 22", "estimate"]
}
print(range(age_gap))
print(age_gap["Ashford United"])

# Step 5: Keep equal predictions in the same group for both models

check_fit <- function(model, groups = 10) {
  p_hat <- fitted(model)
  cuts <- unique(quantile(p_hat, seq(0, 1, length.out = groups + 1)))
  group <- cut(p_hat, cuts, include.lowest = TRUE)

  n <- as.numeric(table(group))
  obs <- as.numeric(tapply(model$y, group, sum))
  expected <- as.numeric(tapply(p_hat, group, sum))
  HL_stat <- sum((obs - expected)^2 / (expected * (1 - expected / n)))
  df <- length(n) - 2
  p_value <- pchisq(HL_stat, df, lower.tail = FALSE)

  list(counts = data.frame(group = seq_along(n), n, obs, expected),
       test = c(X2 = HL_stat, df = df, p = p_value))
}

fit_main <- check_fit(model_int)
fit_extra <- check_fit(model_load_prev)
print(fit_main$counts)
print(fit_extra$counts)
gof_table <- rbind(main = fit_main$test, extended = fit_extra$test)
print(gof_table)

# Does using ten groups make a difference?
group_checks <- data.frame(groups = 5:25, main = NA_real_, extended = NA_real_)
for (i in seq_len(nrow(group_checks))) {
  g <- group_checks$groups[i]
  group_checks$main[i] <- check_fit(model_int, g)$test["p"]
  group_checks$extended[i] <- check_fit(model_load_prev, g)$test["p"]
}

print(group_checks)

# Check influential players and differences between clubs
top5 <- order(cooks.distance(model_int), decreasing = TRUE)[1:5]
print(drop1(update(model_int, data = players[-top5, ]), test = "Chisq"))
model_club <- update(model_int, . ~ I(age - 30) * training_load + prev_injuries + factor(team))
print(exp(coef(model_club)["training_load"]))

# Step 6: Figure 1 and the group's appendix figure
out <- "outputs/Question_1/Yurii_Q1"
if (dir.exists(out)) out <- tempfile("Yurii_Q1_", tmpdir = "outputs/Question_1")
dir.create(out, recursive = TRUE)

pdf(file.path(out, "Q1_figure.pdf"), width = 6.68, height = 1.84, pointsize = 11,
    family = "Helvetica", useDingbats = FALSE)
par(mfrow = c(1, 2), mar = c(0, 0, 0, 0), xaxs = "i", yaxs = "i", bty = "n")
row_y <- c(66, 44, 22)

# Injury rates by age band
plot.new()
plot.window(c(-16, 46), c(-7, 131))
text(-15, 119, "Observed injury rates", adj = 0, font = 2)
points(c(-13, 12), c(94, 94), pch = c(1, 16), cex = 0.93)
text(c(-10, 15), 94, c("Loads 1-3", "Loads 4-5"), adj = 0, cex = 1)
for (i in 1:3) {
  text(-15, row_y[i], rownames(rates)[i], adj = 0, cex = 1)
  segments(0, row_y[i], 40, row_y[i], col = "grey88")
  segments(100*rates[i, 1], row_y[i], 100*rates[i, 2], row_y[i], lwd = 1.6)
  points(100*rates[i, ], rep(row_y[i], 2), pch = 21, bg = c("white", "black"),
         cex = 1.05, lwd = 1.2)
}
text(seq(0, 40, 10), 1, paste0(seq(0, 40, 10), "%"), cex = 1)

# Load 5 minus load 2, with the 95% intervals
plot.new()
plot.window(c(-46, 74), c(-7, 131))
text(-42, 119, "Estimated risk difference", adj = 0, font = 2)
text(-42, 94, "Load 5 minus load 2, percentage points", adj = 0, cex = 1)
plot_data <- main$differences[1:3, ]
text(-42, row_y, rownames(plot_data), adj = 0, cex = 1)
segments(-17, row_y, 65, row_y, col = "grey88")
segments(0, 12, 0, 76, col = "grey40", lty = 2)
segments(plot_data[, 2], row_y, plot_data[, 3], row_y, lwd = 1.5)
segments(plot_data[, 2], row_y-3, plot_data[, 2], row_y+3)
segments(plot_data[, 3], row_y-3, plot_data[, 3], row_y+3)
points(plot_data[, 1], row_y, pch = 16, cex = 1.05)
text(seq(-10, 60, 10), 1, seq(-10, 60, 10), cex = 1)
invisible(dev.off())

# Figure A1 as in the group appendix
old <- players$age >= 27
old_fit <- rbind(Observed = tapply(players$injured[old], players$training_load[old], sum),
                 Expected = tapply(fitted(model_int)[old], players$training_load[old], sum))
print(round(old_fit, 1))
r <- fit_main$counts
pdf(file.path(out, "Q1_appendix_A1.pdf"), width = 8, height = 4, useDingbats = FALSE)
par(mfrow = c(1, 2), mar = c(4, 4, 1, 1))
plot(r$expected / r$n, r$obs / r$n, xlim = c(0, 0.65), ylim = c(0, 0.65), pch = 19,
     col = ifelse(r$group %in% c(1, 9), "red3", "grey50"),
     xlab = "Expected injury rate", ylab = "Observed injury rate")
abline(0, 1, lty = 2)
barplot(old_fit, beside = TRUE, col = c("red3", "grey50"), ylim = c(0, 25),
        xlab = "Training load (ages 27+)", ylab = "Players injured", legend.text = TRUE,
        args.legend = list(x = "topleft", bty = "n"))
invisible(dev.off())
message("Figures saved in ", out)
