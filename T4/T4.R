# ------------------------------------------------------------------------------
# 1. CLASSICAL PROBABILITY (LAPLACE) & COMBINATORICS
# ------------------------------------------------------------------------------
# Combinations: n! / (k! * (n - k)!)
comb <- choose(CHANGE_n, CHANGE_k)

# Sample space generation & set operations (union, intersect, setdiff)
E <- 1:n
A <- c(CHANGE)
B <- c(CHANGE)

P_A <- length(A) / length(E)
P_B <- length(B) / length(E)
P_A_inter_B <- length(intersect(A, B)) / length(E)
P_A_union_B <- length(union(A, B)) / length(E)     # Also: P_A + P_B - P_A_inter_B
P_A_comp    <- length(setdiff(E, A)) / length(E)   # Also: 1 - P_A

# ------------------------------------------------------------------------------
# 2. CONDITIONAL PROBABILITY & INDEPENDENCE CHECK
# ------------------------------------------------------------------------------
# Building a contingency table
data <- matrix(c(CHANGE), nrow = CHANGE_nrow, byrow = TRUE,
               dimnames = list(Group = c("ROW1", "ROW2"), Result = c("COL1", "COL2")))

# Total & marginal probabilities
total <- sum(data)
P_COL1 <- sum(data[, "COL1"]) / total
P_ROW1 <- sum(data["ROW1", ]) / total
P_COL1_and_ROW1 <- data["ROW1", "COL1"] / total

# Conditional probability: P(COL1 | ROW1) = P(COL1 n ROW1) / P(ROW1)
P_COL1_given_ROW1 <- P_COL1_and_ROW1 / P_ROW1

# Independence check: True if P(A n B) == P(A) * P(B)
is_independent <- isTRUE(all.equal(P_COL1_and_ROW1, P_COL1 * P_ROW1))

# ------------------------------------------------------------------------------
# 3. TOTAL PROBABILITY THEOREM & BAYES' THEOREM (General Vectorized Template)
# ------------------------------------------------------------------------------
# Works for ANY complete system of events A_1, ..., A_n (2, 3, or more causes)
priors      <- c(Hyp1 = CHANGE, Hyp2 = CHANGE) # P(A_i): must sum to 1
likelihoods <- c(CHANGE, CHANGE)               # P(B | A_i)

# Total Probability: P(B) = sum(P(A_i) * P(B | A_i))
P_B <- sum(priors * likelihoods)

# Bayes' Theorem: P(A_i | B) = (P(A_i) * P(B | A_i)) / P(B)
posterior <- (priors * likelihoods) / P_B
posterior["Hyp1"]