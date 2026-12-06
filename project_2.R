

# ============================================================
# Step 1: Restatement of the Problem
# ============================================================
# Century 21 Ames restricts its business to three neighborhoods --
# North Ames (NAmes), Edwards, and Brookside (BrkSide) -- and asked us
# to quantify how a home's above-grade living area (GrLivArea) relates
# to sale price (SalePrice) within these neighborhoods, and whether
# that relationship differs by neighborhood.
#
# Because a Century 21 leader has a statistical background, every
# estimate below is paired with a 95% confidence interval, model
# assumptions are checked explicitly, and influential observations are
# identified and addressed.
#
# Living area is expressed in 100-sq.-ft. increments, matching how
# realtors discuss home size with clients.



# Step 2: Subset the full dataset to NAmes, Edwards, and BrkSide

train <- read.csv("train.csv", stringsAsFactors = FALSE)

target_neighborhoods <- c("NAmes", "Edwards", "BrkSide")
c21 <- train[train$Neighborhood %in% target_neighborhoods, ]
c21$Neighborhood <- factor(c21$Neighborhood, levels = target_neighborhoods)

table(c21$Neighborhood)

# Step 3:EDA
cols <- c(NAmes = "steelblue", Edwards = "darkorange", BrkSide = "forestgreen")

plot(c21$GrLivArea, c21$SalePrice, col = cols[as.character(c21$Neighborhood)],
     pch = 16,
     xlab = "Above-Grade Living Area (sq. ft.)", ylab = "Sale Price ($)",
     main = "SalePrice vs. GrLivArea by Neighborhood")

for (nb in levels(c21$Neighborhood)) {
  sub_fit <- lm(SalePrice ~ GrLivArea, data = c21[c21$Neighborhood == nb, ])
  abline(sub_fit, col = cols[nb], lwd = 2)
  cat(nb, ": slope =", round(coef(sub_fit)[2], 2), "dollars per sq ft\n")
}

legend("topleft", legend = names(cols), col = cols, pch = 16, bty = "n")

# Step 4: rescale GrLivArea into 100-sq-ft units
c21$GrLivArea100 <- c21$GrLivArea / 100

summary(c21$GrLivArea)      # original scale, sq ft
summary(c21$GrLivArea100)   # rescaled, units of 100 sq ft

# Step 5: fit the model with GrLivArea100 x Neighborhood interaction
fit_int <- lm(SalePrice ~ GrLivArea100 * Neighborhood, data = c21)
summary(fit_int)


n <- nrow(c21)
p <- length(coef(fit_int))

# ---- Normality: Shapiro-Wilk test on residuals ----
# Result: W = 0.9314, p < .001.
# This rejects normality -- the residuals are not normally distributed.
shapiro.test(residuals(fit_int))

# ---- Equal variance: Breusch-Pagan-style test (no extra package needed) ----
# Result: LM stat = 17.68, p < .001.
# This rejects constant variance too -- residual spread is changing
# systematically with fitted values (heteroscedasticity), which is common
# in home-price data since more expensive/larger homes tend to have more
# variable pricing.
resid2 <- residuals(fit_int)^2
aux <- lm(resid2 ~ fitted(fit_int))
bp_stat <- n * summary(aux)$r.squared
bp_p <- 1 - pchisq(bp_stat, df = 1)
cat("BP LM stat =", bp_stat, " p-value =", bp_p, "\n")

# ---- Residuals vs Fitted plot (visual check for linearity/equal variance) ----
plot(fitted(fit_int), residuals(fit_int),
     xlab = "Fitted values", ylab = "Residuals",
     main = "Residuals vs Fitted")
abline(h = 0, col = "red", lty = 2)

# ---- Q-Q plot (visual check for normality) ----
qqnorm(residuals(fit_int))
qqline(residuals(fit_int), col = "red")

# ---- Leverage ----
# Using the standard 2p/n threshold (0.031 here), 31 of 383
# observations exceed it -- not unusual on its own, since leverage just
# flags unusual predictor combinations.
hat <- hatvalues(fit_int)
hat_thresh <- 2 * p / n
which(hat > hat_thresh)          # flagged high-leverage rows

# ---- Cook's Distance ----
# Using the standard 4/n threshold (0.0104), 23 points exceed it, but one
# point massively dominates everything else: Id 1299 (Edwards), with
# GrLivArea = 5,642 sq ft but SalePrice = only $160,000, leverage = 0.445,
# and Cook's D = 2.74 -- roughly 260x the threshold and 14x the next-worst
# point.
cooksd <- cooks.distance(fit_int)
cook_thresh <- 4 / n
which(cooksd > cook_thresh)      # flagged influential rows

# ---- Top 5 most influential points ----
top5 <- order(cooksd, decreasing = TRUE)[1:5]
data.frame(Id = c21$Id[top5], Neighborhood = c21$Neighborhood[top5],
           GrLivArea = c21$GrLivArea[top5], SalePrice = c21$SalePrice[top5],
           Leverage = round(hat[top5], 4), CooksD = round(cooksd[top5], 4))


# Drop the single most extreme point (Id 1299) and refit
c21_no1299 <- c21[c21$Id != 1299, ]
fit_no1299 <- lm(SalePrice ~ GrLivArea100 * Neighborhood, data = c21_no1299)
summary(fit_no1299)

# Drop both flagged points (Id 1299 and Id 524) and refit
c21_no2 <- c21[!(c21$Id %in% c(1299, 524)), ]
fit_no2 <- lm(SalePrice ~ GrLivArea100 * Neighborhood, data = c21_no2)
summary(fit_no2)


# after removing both points, Shapiro-Wilk and Breusch-Pagan are still rejecting (p's still tiny) 
# dropping outliers alone doesn't fully fix the normality/equal-variance problems
# To fix, I will go with log-trasform


# ---- Why we chose log(SalePrice) ----
# The original dollar-scale interaction model (Step 5) failed two key LINE
# assumptions: normality of residuals (Shapiro-Wilk p < .001) and equal
# variance (Breusch-Pagan p < .001). Removing the two most influential
# points (Id 1299 and Id 524) improved Adjusted R^2 but did NOT fix either
# assumption on its own -- both tests still rejected.
#
# SalePrice, like most home-price data, is right-skewed: a small number of
# very expensive homes stretch the upper tail and inflate variance as
# fitted values increase (classic heteroscedasticity). Log-transforming
# is best response for this pattern because it
# compresses the upper tail and makes multiplicative/percentage effects


# Final model: drop the two influential points, fit on log(SalePrice)
c21_clean <- c21[!(c21$Id %in% c(1299, 524)), ]
c21_clean$logSalePrice <- log(c21_clean$SalePrice)

fit_final <- lm(logSalePrice ~ GrLivArea100 * Neighborhood, data = c21_clean)
summary(fit_final)

shapiro.test(residuals(fit_final))
cooks.distance(fit_final)



# PRESS helper (exact leave-one-out via hat values, no refitting loop needed)
press <- function(fit) {
  h <- hatvalues(fit)
  sum((residuals(fit) / (1 - h))^2)
}

# Interaction model (final from Step 6)
fit_int <- lm(logSalePrice ~ GrLivArea100 * Neighborhood, data = c21_clean)

# Simpler no-interaction (common-slope) model
fit_noint <- lm(logSalePrice ~ GrLivArea100 + Neighborhood, data = c21_clean)

# Compare
data.frame(
  Model = c("Interaction", "No interaction"),
  AdjR2 = c(summary(fit_int)$adj.r.squared, summary(fit_noint)$adj.r.squared),
  CV_PRESS = c(press(fit_int), press(fit_noint)),
  AIC = c(AIC(fit_int), AIC(fit_noint))
)

# Formal test: are the interaction terms jointly worth keeping?
anova(fit_noint, fit_int)


# The interaction model wins on all three metrics: higher Adjusted R^2
# (explains more variance even after penalizing for extra parameters),
# lower CV PRESS (predicts held-out points better), and a ~33-point lower
# AIC -- a gap this large (>10) is considered very strong evidence for one
# model over the other.
#
# Partial F-test: F = 19.30, p = 1.053e-08. The interaction terms are
# jointly highly significant, giving formal statistical evidence (not just
# a better AIC/R^2) that the GrLivArea-SalePrice relationship genuinely
# varies by neighborhood.
#
# Conclusion: We will keep the interaction model as the final model for this analysis-
# every comparison metric and the formal hypothesis test agree.


# Worked dollar example at a representative 1,200 sq ft home
ref_size <- 12
newdata_base <- data.frame(GrLivArea100 = ref_size,     Neighborhood = target_neighborhoods)
newdata_plus <- data.frame(GrLivArea100 = ref_size + 1, Neighborhood = target_neighborhoods)

pred_base <- exp(predict(fit_final, newdata_base))
pred_plus <- exp(predict(fit_final, newdata_plus))

data.frame(Neighborhood = target_neighborhoods,
           Price_at_1200sqft = round(pred_base, 0),
           Price_at_1300sqft = round(pred_plus, 0),
           Dollar_increase = round(pred_plus - pred_base, 0))








