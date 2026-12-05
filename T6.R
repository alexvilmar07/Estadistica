# BASICS

# 1. POPULATION MEAN
x <- c(1, 2, 3)

# A) With unknown variance (Student's t-test - the most common case)
# Two-tailed test: H0: mu = 2 vs. H1: mu != 2 at 95% confidence
t.test(x, mu = 2, alternative = "two.sided", conf.level = 0.95)

# Note: 'alternative' can be "two.sided" (!=), "less" (<), or "greater" (>)
# If you only want to extract the confidence interval:
t.test(x, conf.level = 0.95)$conf.int

# B) With known variance:
x_bar <- 160; sigma <- 10; n <- 144; alpha <- 0.05
error <- qnorm(1 - alpha/2) * (sigma / sqrt(n))
c(x_bar - error, x1_bar + error)

# 2. POPULATION PROPORTION (One sample)
# Example: 110 heads in 200 tosses. Test H0: p = 0.5 at 99% confidence
prop.test(x = 110, n = 200, p = 0.5, alternative = "two.sided", conf.level = 0.99, correct = FALSE)

# Asymptotic calculation:
p_hat <- 110 / 200; n <- 200; alpha <- 0.01
err_p <- qnorm(1 - alpha/2) * sqrt((p_hat * (1 - p_hat)) / n)
c(p_hat - err_p, p_hat + err_p)

# 3. POPULATION VARIANCE
s2 <- var(x)
n <- length(x)
alpha <- 0.05
ic_var <- c(((n - 1) * s2) / qchisq(1 - alpha/2, df = n - 1), ((n - 1) * s2) / qchisq(alpha/2, df = n - 1))

# COMPARING TWO POPULATIONS

A <- c(4, 5, 6)
B <- c(7, 8, 9)

# 1. EQUALITY OF VARIANCES (Fisher-Snedecor F Test)
#H0: sigma1^2 = sigma2^2. If p-value > 0.05, we assume equal variances (var.equal = TRUE)
var.test(A, B, conf.level = 0.95)

# 2. DIFFERENCE IN MEANS (Two independent samples)
# If var.test is TRUE:
t.test(A, B, alternative = "less", var.equal = TRUE, conf.level = 0.95)

# If var.test is FALSE:
t.test(A, B, alternative = "two.sided", var.equal = FALSE, conf.level = 0.95)

# 3. PAIRED SAMPLES (e.g., temperature before and after medication)
before  <- c(10, 11, 12)
after   <- c(13, 14, 15)

t.test(after, before, paired = TRUE, conf.level = 0.90)

# 4. DIFFERENCE IN PROPORTIONS (Two samples)
# Example: 43% of 500 in A and 42% of 300 in B
prop.test(x = c(0.43 * 500, 0.42 * 300), n = c(500, 300), conf.level = 0.95, correct = FALSE)

# NON-PARAMETRIC TESTS

# 1. TEST OF INDEPENDENCE (Two-way contingency table)
# Example: Rust and scab in pear orchards (500 plots, p. 74)
data <- matrix(c(16, 17, 18,
                 19,  20, 21,
                 22, 23, 24), nrow = 3, byrow = TRUE)

test_indep <- chisq.test(data, correct = FALSE)
test_indep            # Displays the X-squared statistic, df, and p-value
test_indep$expected   # Displays the expected frequencies (e_ij) to check if they are > 5

# 2. GOODNESS-OF-FIT TEST
# Observed frequencies (o_i) and theoretical probabilities (p_i) are provided
obs <- c(25, 26, 27)
# Example: fitting a Poisson distribution after estimating lambda_hat
values <- 0:5
lambda_hat <- sum(values * obs) / sum(obs)

# Theoretical probabilities for 0 to 4, with the final category representing "5 or more" (1 - P(X <= 4))
probs <- c(dpois(0:4, lambda = lambda_hat), 1 - ppois(4, lambda = lambda_hat))

# Perform the test (NOTE: the actual degrees of freedom are k - m - 1)
gof_test <- chisq.test(x = obs, p = probs)
chi_stat <- gof_test$statistic

# If we estimate 1 parameter (m = 1, lambda), the degrees of freedom are length(obs) - 1 - 1
df_real <- length(obs) - 1 - 1
p_real_value <- pchisq(chi_stat, df = df_real, lower.tail = FALSE)