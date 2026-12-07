# ==============================================================================
# 0. SAMPLING DISTRIBUTIONS (Probabilities of Sample Statistics)
# ==============================================================================

# A) Sample Mean (X_bar) with KNOWN population variance: X_bar ~ N(mu, sigma / sqrt(n))
# pnorm(q, mean = mu, sd = sigma / sqrt(n))

# B) Sample Mean (X_bar) with UNKNOWN variance (n <= 30): T = (X_bar - mu) / (s / sqrt(n)) ~ t_{n-1}
# t_stat <- (x_bar - mu) / (s / sqrt(n))
# pt(t_stat, df = n - 1)

# C) Sample Quasi-Variance (S^2): Chi^2 = ((n - 1) * S^2) / sigma^2 ~ Chi^2_{n-1}
# chi_stat <- ((n - 1) * S2) / (sigma^2)
# pchisq(chi_stat, df = n - 1, lower.tail = FALSE)

# D) Sample Proportion (p_hat) for large samples (n > 30): p_hat ~ N(p, sqrt(p*(1-p)/n))
# pnorm(q, mean = p, sd = sqrt((p * (1 - p)) / n))


# ==============================================================================
# 1. ONE-SAMPLE CONFIDENCE INTERVALS & HYPOTHESIS TESTS
# ==============================================================================

# 1. POPULATION MEAN
x <- c(1, 2, 3)

# A) With unknown variance (Student's t-test - the most common case)
# Two-tailed test: H0: mu = 2 vs. H1: mu != 2 at 95% confidence
# 'alternative' can be "two.sided" (!=), "less" (<), or "greater" (>)
t.test(x, mu = 2, alternative = "two.sided", conf.level = 0.95)

# Extract only the confidence interval:
t.test(x, conf.level = 0.95)$conf.int

# B) With known variance (manual calculation):
x_bar <- 160; sigma <- 10; n <- 144; alpha <- 0.05
error <- qnorm(1 - alpha/2) * (sigma / sqrt(n))
c(x_bar - error, x_bar + error)

# 2. POPULATION PROPORTION (One sample)
# Example: 110 heads in 200 tosses. Test H0: p = 0.5 at 99% confidence
prop.test(x = 110, n = 200, p = 0.5, alternative = "two.sided", conf.level = 0.99, correct = FALSE)

# Asymptotic CI calculation:
p_hat <- 110 / 200; n <- 200; alpha <- 0.01
err_p <- qnorm(1 - alpha/2) * sqrt((p_hat * (1 - p_hat)) / n)
c(p_hat - err_p, p_hat + err_p)

# 3. POPULATION VARIANCE (Manual Chi-Square CI)
s2 <- var(x)
n <- length(x)
alpha <- 0.05
ic_var <- c(((n - 1) * s2) / qchisq(1 - alpha/2, df = n - 1),
            ((n - 1) * s2) / qchisq(alpha/2, df = n - 1))


# ==============================================================================
# 2. COMPARING TWO POPULATIONS
# ==============================================================================
A <- c(4, 5, 6)
B <- c(7, 8, 9)

# 1. EQUALITY OF VARIANCES (Fisher-Snedecor F Test)
# H0: sigma1^2 = sigma2^2. If p-value > alpha, assume equal variances (var.equal = TRUE)
var.test(A, B, conf.level = 0.95)

# 2. DIFFERENCE IN MEANS (Two independent samples)
# If equal variances (var.equal = TRUE):
t.test(A, B, alternative = "less", var.equal = TRUE, conf.level = 0.95)

# If unequal variances / Welch's test (var.equal = FALSE):
t.test(A, B, alternative = "two.sided", var.equal = FALSE, conf.level = 0.95)

# 3. PAIRED SAMPLES (e.g., temperature before and after medication)
before <- c(10, 11, 12)
after  <- c(13, 14, 15)

t.test(after, before, paired = TRUE, conf.level = 0.90)

# 4. DIFFERENCE IN PROPORTIONS (Two samples)
# Example: 43% of 500 in A and 42% of 300 in B
prop.test(x = c(0.43 * 500, 0.42 * 300), n = c(500, 300), conf.level = 0.95, correct = FALSE)

# 5. RATIO OF VARIANCES CI (Manual F-distribution CI)
n1 <- length(A); n2 <- length(B); alpha <- 0.05
ratio_s2 <- var(A) / var(B)
ic_ratio_var <- c(ratio_s2 / qf(1 - alpha/2, df1 = n1 - 1, df2 = n2 - 1),
                  ratio_s2 / qf(alpha/2, df1 = n1 - 1, df2 = n2 - 1))


# ==============================================================================
# 3. NON-PARAMETRIC TESTS (Chi-Square)
# ==============================================================================

# 1. TEST OF INDEPENDENCE (Two-way contingency table)
data <- matrix(c(198, 28, 62,
                 39,  6, 12,
                 105, 15, 35), nrow = 3, byrow = TRUE)

test_indep <- chisq.test(data, correct = FALSE)
test_indep            # Displays X-squared statistic, df, and p-value
test_indep$expected   # Displays expected frequencies (e_ij) to check if e_ij >= 5

# 2. GOODNESS-OF-FIT TEST
# Example: fitting a Poisson distribution after estimating lambda_hat (6 categories: 0 to 5+)
obs <- c(200, 220, 150, 68, 25, 10)
values <- 0:5
lambda_hat <- sum(values * obs) / sum(obs)

# Theoretical probabilities for 0 to 4, plus "5 or more" (1 - P(X <= 4))
probs <- c(dpois(0:4, lambda = lambda_hat), 1 - ppois(4, lambda = lambda_hat))

gof_test <- chisq.test(x = obs, p = probs)
chi_stat <- gof_test$statistic

# Adjust degrees of freedom when m parameters are estimated: df = k - m - 1
m_estimated <- 1
df_real <- length(obs) - m_estimated - 1
p_real_value <- pchisq(chi_stat, df = df_real, lower.tail = FALSE)