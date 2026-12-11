# ==============================================================================
# TEMPLATE 1: Custom Continuous Density f(x) & Distribution F(x)
# ==============================================================================
# DATA NEEDED FROM STATEMENT:
# - lower_bound, upper_bound: domain limits where f(x) > 0
# - expr(x): mathematical expression of f(x) inside the domain
# - a, b: interval limits for probability calculation
# - p_target: target cumulative probability (e.g., 0.5 for Median, 0.25 for Q1, 0.75 for Q3)

# 1. Define density function f(x) (use nested ifelse() if piecewise)
f <- function(x) {
  ifelse(x >= lower_bound & x <= upper_bound, expr(x), 0)
} #For multiple bounds: ifelse(x ><= bound, value, ifelse(whatever else))

# 2. Verify total area = 1 (or solve for an unknown constant k/a)
# Case A: Constant 'k' multiplies f(x) -> f(x) = k * g(x)
k <- 1 / integrate(g, lower = lower_bound, upper = upper_bound)$value

# Case B: Constant 'a' is an upper integration limit -> integral_lower^a f(x) dx = 1
a_const <- uniroot(function(val) {
  integrate(f, lower = lower_bound, upper = val)$value - 1
}, interval = c(lower_bound, max_search))$root

# Case C: Constant 'k' is an upper limit in F(x) -> F(k) = 1
k_const <- uniroot(function(val) F_expr(val) - 1, interval = c(lower_bound, max_search))$root

# 3. Compute F(x_val) = P(X <= x_val) directly by integrating f(x)
  #Distribution function

F_prob <- function(x_val) {
  if (x_val <= lower_bound) return(0)
  if (x_val >= upper_bound) return(1)
  integrate(f, lower = lower_bound, upper = x_val)$value
}

# 4.1 Probability P(X < a) = P(X <= a)
P <- F(a) # P(X < a)
P <- 1 - F(a) #P(X > a)


# 4.2 Interval Probability: P(a <= X <= b)
P_interval <- integrate(f, lower = a, upper = b)$value
# Or if F(x) is already known: F(b) - F(a)

# 5. Find Quantile / Unknown Limit 'c' such that P(X <= c) = p_target
c_quantile <- uniroot(function(c) F_prob(c) - p_target,
                      interval = c(lower_bound, upper_bound))$root

# 6. Find 'c' such that P(a <= X <= c) = p_target
c_limit <- uniroot(function(c) integrate(f, lower = a, upper = c)$value - p_target,
                   interval = c(a, upper_bound))$root

# 7. Plot (represent) f(x) or F(x)
curve(f(x), from = lower_bound - 0.5, to = upper_bound + 0.5, col = "blue", lwd = 2)


# ==============================================================================
# TEMPLATE 2: Mean, Variance, SD, Quartiles & Linear Transformations
# ==============================================================================
# DATA NEEDED FROM STATEMENT:
# - f(x): defined density function
# - lower_bound, upper_bound: support of X
# - a_coef, b_coef: constants if asked for Y = a_coef * X + b_coef

# 1. Expected Value (Mean)
mu <- integrate(function(x) x * f(x), lower = lower_bound, upper = upper_bound)$value

# 2. Variance and Standard Deviation
E_X2     <- integrate(function(x) (x^2) * f(x), lower = lower_bound, upper = upper_bound)$value
variance <- E_X2 - (mu^2)
sig   <- sqrt(variance) #Std deviation (sigma)

# 3. Quartiles & Interquartile Range (using F_prob from Template 1)
Q1  <- uniroot(function(x) F_prob(x) - 0.25, interval = c(lower_bound, upper_bound))$root
Me  <- uniroot(function(x) F_prob(x) - 0.50, interval = c(lower_bound, upper_bound))$root
Q3  <- uniroot(function(x) F_prob(x) - 0.75, interval = c(lower_bound, upper_bound))$root
IQR <- Q3 - Q1

# 4. Linear Transformation Y = a_coef * X + b_coef
E_Y   <- a_coef * mu + b_coef
Var_Y <- (a_coef^2) * variance


# ==============================================================================
# TEMPLATE 3: Continuous Uniform Distribution U(a, b)
# ==============================================================================
# DATA NEEDED FROM STATEMENT:
# - a: minimum possible value of X
# - b: maximum possible value of X
# - x1, x2: interval endpoints for probability queries
# - p: cumulative probability for quantile queries

# 1. Mean and Variance
mu_unif  <- (a + b) / 2
var_unif <- ((b - a)^2) / 12

# 2. Cumulative Probability: P(X <= x1)
punif(x1, min = a, max = b)

# 3. Interval Probability: P(x1 <= X <= x2)
punif(x2, min = a, max = b) - punif(x1, min = a, max = b)

# 4. Quantile: find x such that P(X <= x) = p
qunif(p, min = a, max = b)


# ==============================================================================
# TEMPLATE 4: Normal Distribution N(mu, sigma)
# ==============================================================================
# DATA NEEDED FROM STATEMENT:
# - mu: population mean
# - sigma: population standard deviation (Note: if given variance sigma^2, use sqrt(variance))
# - x, x1, x2: cutoff values of X
# - p: cumulative probability (area to the left)

# 1. Standardization (if needed manually)
z <- (x - mu) / sigma

# 2. P(X <= x) or P(X < x)
pnorm(x, mean = mu, sd = sigma)

# 3. P(X >= x) or P(X > x)
pnorm(x, mean = mu, sd = sigma, lower.tail = FALSE)
# Equivalent to: 1 - pnorm(x, mean = mu, sd = sigma)

# 4. P(x1 <= X <= x2)
pnorm(x2, mean = mu, sd = sigma) - pnorm(x1, mean = mu, sd = sigma)

# 5. Find value x such that P(X <= x) = p (Quantile / Percentile)
qnorm(p, mean = mu, sd = sigma)

# 6. Find value x such that P(X >= x) = p_upper
qnorm(p_upper, mean = mu, sd = sigma, lower.tail = FALSE)


# ==============================================================================
# TEMPLATE 5: Normal Approximation with Continuity Correction
# ==============================================================================
# DATA NEEDED FROM STATEMENT:
# - For Binomial: n (trials), p (success probability)
# - For Poisson:  lambda (average rate)
# - a, b: integer discrete bounds

# --- Option A: Binomial Parameters ---
mu_approx <- n * p #lambda
sd_approx <- sqrt(n * p * (1 - p))

# --- Option B: Poisson Parameters ---
mu_approx <- lambda
sd_approx <- sqrt(lambda)

# Continuity-Corrected Probabilities:
# 1. P(X = a)
pnorm(a + 0.5, mu_approx, sd_approx) - pnorm(a - 0.5, mu_approx, sd_approx)

# 2. P(X <= b) (at most b)
pnorm(b + 0.5, mu_approx, sd_approx)

# 3. P(X < b) (strictly less than b)
pnorm(b - 0.5, mu_approx, sd_approx)

# 4. P(X >= a) (at least a)
pnorm(a - 0.5, mu_approx, sd_approx, lower.tail = FALSE)

# 5. P(X > a) (strictly more than a)
pnorm(a + 0.5, mu_approx, sd_approx, lower.tail = FALSE)

# 6. P(a <= X <= b)
pnorm(b + 0.5, mu_approx, sd_approx) - pnorm(a - 0.5, mu_approx, sd_approx)



# ==============================================================================
# TEMPLATE 6: Chi-Square, Student's t, and Fisher's F in R
# ==============================================================================
# DATA NEEDED FROM STATEMENT:
# - n: degrees of freedom (df) for Chi-Square and Student's t
# - m, n: numerator (df1) and denominator (df2) degrees of freedom for Fisher's F
# - x: cutoff value
# - p: cumulative probability (area to the left)

# --- 1. Chi-Square Distribution chi^2(n) ---
pchisq(x, df = n)                        # P(X <= x)
pchisq(x, df = n, lower.tail = FALSE)    # P(X >= x)
qchisq(p, df = n)                        # Quantile: P(X <= q) = p

# --- 2. Student's t-Distribution T(n) ---
pt(x, df = n)                            # P(T <= x)
pt(x, df = n, lower.tail = FALSE)        # P(T >= x)
qt(p, df = n)                            # Quantile: P(T <= q) = p

# --- 3. Fisher-Snedecor F-Distribution F(m, n) ---
pf(x, df1 = m, df2 = n)                  # P(F <= x)
pf(x, df1 = m, df2 = n, lower.tail = FALSE) # P(F >= x)
qf(p, df1 = m, df2 = n)                  # Quantile: P(F <= q) = p
# Reciprocal verification: qf(p, df1 = m, df2 = n) == 1 / qf(1 - p, df1 = n, df2 = m)
