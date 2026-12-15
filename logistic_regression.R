# Logistic regression on the SYNTHETIC sample data in this folder.
# Run from this folder:  Rscript logistic_regression.R
d <- read.csv("mock_data.csv", stringsAsFactors = TRUE)
d$site_type <- relevel(d$site_type, ref = "Community center")
d$region <- relevel(d$region, ref = "North")
d$restock <- relevel(d$restock, ref = "Weekly")
fit <- glm(stockout ~ site_type + region + restock + scale(prior_units) + scale(days_since_restock), data = d, family = binomial)
print(summary(fit))
print(round(exp(cbind(OR = coef(fit), confint.default(fit))), 3))
# Discrimination (AUC) without extra packages:
p <- predict(fit, type = "response")
r <- rank(p); n1 <- sum(d$stockout == 1); n0 <- sum(d$stockout == 0)
cat("AUC:", round((sum(r[d$stockout == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0), 3), "\n")
