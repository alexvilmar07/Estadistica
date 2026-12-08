# ==============================================================================
# 0. SAMPLING DISTRIBUTIONS (Probabilities of Sample Statistics)
# ==============================================================================

# A) Sample Mean (X_bar) with KNOWN population variance: X_bar ~ N(mu, sigma / sqrt(n))
pnorm(CHANGE_q, mean = CHANGE_mu, sd = CHANGE_sigma / sqrt(CHANGE_n))

# B) Sample Mean (X_bar) with UNKNOWN variance (n <= 30): T = (X_bar - mu) / (s / sqrt(n)) ~ t_{n-1}
t_stat <- (CHANGE_xbar - CHANGE_mu) / (CHANGE_s / sqrt(CHANGE_n))
pt(t_stat, df = CHANGE_n - 1)

# C) Sample Quasi-Variance (S^2): Chi^2 = ((n - 1) * S^2) / sigma^2 ~ Chi^2_{n-1}
chi_stat <- ((CHANGE_n - 1) * CHANGE_S2) / (CHANGE_sigma^2)
pchisq(chi_stat, df = CHANGE_n - 1, lower.tail = FALSE)

# D) Sample Proportion (p_hat) for large samples (n > 30): p_hat ~ N(p, sqrt(p*(1-p)/n))
pnorm(CHANGE_q, mean = CHANGE_p, sd = sqrt((CHANGE_p * (1 - CHANGE_p)) / CHANGE_n))

# ==============================================================================
# 1. ONE-SAMPLE CONFIDENCE INTERVALS & HYPOTHESIS TESTS
# ==============================================================================

# 1. POPULATION MEAN
x <- c(CHANGE)

# A) Unknown variance (Student's t-test)
# 'alternative': "two.sided" (!=), "less" (<), or "greater" (>)
t.test(x, mu = CHANGE_mu0, alternative = "two.sided", conf.level = 0.95)
t.test(x, conf.level = 0.95)$conf.int # Extract only CI

# B) Known variance (Manual CI & Sample Size):
x_bar <- CHANGE; sigma <- CHANGE; n <- CHANGE; alpha <- 0.05
error <- qnorm(1 - alpha / 2) * (sigma / sqrt(n))
c(x_bar - error, x_bar + error)

# Required sample size for a target margin of error E:
n_req <- ceiling((qnorm(1 - alpha / 2) * sigma / CHANGE_E)^2)

# 2. POPULATION PROPORTION (One sample)
prop.test(x = CHANGE_x, n = CHANGE_n, p = CHANGE_p0, alternative = "two.sided", conf.level = 0.95, correct = FALSE)

# Asymptotic CI calculation:
p_hat <- CHANGE_x / CHANGE_n; alpha <- 0.05
err_p <- qnorm(1 - alpha / 2) * sqrt((p_hat * (1 - p_hat)) / CHANGE_n)
c(p_hat - err_p, p_hat + err_p)

# 3. POPULATION VARIANCE (Manual Chi-Square CI)
s2 <- var(x) # Or introduce S^2 directly
n <- length(x)
alpha <- 0.05
ic_var <- c(((n - 1) * s2) / qchisq(1 - alpha / 2, df = n - 1),
            ((n - 1) * s2) / qchisq(alpha / 2, df = n - 1))

# ==============================================================================
# 2. COMPARING TWO POPULATIONS
# ==============================================================================
A <- c(CHANGE)
B <- c(CHANGE)

# 1. EQUALITY OF VARIANCES (Fisher-Snedecor F Test)
# H0: sigma1^2 = sigma2^2. If p-value > alpha -> var.equal = TRUE
var.test(A, B, conf.level = 0.95)

# 2. DIFFERENCE IN MEANS (Two independent samples)
t.test(A, B, alternative = "two.sided", var.equal = TRUE, conf.level = 0.95)  # Equal variances
t.test(A, B, alternative = "two.sided", var.equal = FALSE, conf.level = 0.95) # Unequal variances (Welch)

# 3. PAIRED SAMPLES
before <- c(CHANGE)
after  <- c(CHANGE)
t.test(after, before, paired = TRUE, alternative = "two.sided", conf.level = 0.95)

# 4. DIFFERENCE IN PROPORTIONS (Two samples)
prop.test(x = c(CHANGE_x1, CHANGE_x2), n = c(CHANGE_n1, CHANGE_n2), conf.level = 0.95, correct = FALSE)

# 5. RATIO OF VARIANCES CI (Manual F-distribution CI)
n1 <- length(A); n2 <- length(B); alpha <- 0.05
ratio_s2 <- var(A) / var(B)
ic_ratio_var <- c(ratio_s2 / qf(1 - alpha / 2, df1 = n1 - 1, df2 = n2 - 1),
                  ratio_s2 / qf(alpha / 2, df1 = n1 - 1, df2 = n2 - 1))

# ==============================================================================
# 3. NON-PARAMETRIC TESTS (Chi-Square)
# ==============================================================================

# 1. TEST OF INDEPENDENCE (Contingency table)
data <- matrix(c(CHANGE), nrow = CHANGE, byrow = TRUE)

test_indep <- chisq.test(data, correct = FALSE)
test_indep            # Statistic, df, and p-value
test_indep$expected   # Check expected frequencies (e_ij >= 5)

# 2. GOODNESS-OF-FIT TEST
obs   <- c(CHANGE) # Observed frequencies (length k)
probs <- c(CHANGE) # Theoretical probabilities (length k, must sum to 1)

gof_test <- chisq.test(x = obs, p = probs)
chi_stat <- gof_test$statistic

# Adjust df if 'm' parameters were estimated from the sample (df = k - m - 1):
m_estimated <- CHANGE_m # 0 if no parameters were estimated
df_real <- length(obs) - m_estimated - 1
p_real_value <- pchisq(chi_stat, df = df_real, lower.tail = FALSE)