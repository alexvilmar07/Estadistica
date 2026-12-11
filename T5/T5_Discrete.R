###########################################################
# 1. QUESTION: "FIND THE SAMPLE SPACE"
#              "DETERMINE THE NUMBER OF ELEMENTS"
############################################################

# Number of coins being tossed:
n_coins <- CHANGE

# Generate the sample space of coin tosses:
arguments <- rep(list(c("Heads", "Tails")), n_coins)
names(arguments) <- paste0("Coin", seq_len(n_coins))
sample_space <- do.call(expand.grid, arguments)

# Display the sample space:
sample_space

# Number of elements in the sample space:
nrow(sample_space)


############################################################
# 2. QUESTION: "DETERMINE THE PROBABILITY DISTRIBUTION
#              OF X = NUMBER OF HEADS"
############################################################

# Count the number of heads in each outcome:
X <- rowSums(sample_space == "Heads")

# Possible values of X:
values_X <- 0:n_coins

# Probability of each value of X:
frequencies <- table(factor(X, levels = values_X))
probabilities <- as.numeric(frequencies) / nrow(sample_space)

# Distribution table:
data.frame(
  X = values_X,
  Probability = probabilities,
  Cumulative = cumsum(probabilities)
)

#Get probabilities based of the table
#P (X = CHANGE):

table$Probability[table$X == CHANGE]
#P (X <= CHANGE)
table$Acummulated[table$X == CHANGE]

############################################################
# 3. QUESTION: "CALCULATE THE MATHEMATICAL EXPECTATION"
#              "CALCULATE E(X)"
############################################################

# Enter the possible values and their probabilities:
values <- c(CHANGE)
probabilities <- c(CHANGE)

# Mathematical expectation:
sum(values * probabilities)


############################################################
# 4. QUESTION: "GIVEN THE CUMULATIVE DISTRIBUTION FUNCTION
#               F(X), CALCULATE P(A), P(B) OR P(C)"
#

# (To define discrete functions){
 values <- c(0, 2, 3) #values of x (x < 0... x <= 2,)
 F_values <- c(1/9, 4/9, 1) # expressions (0 is not included)
 probabilities <- diff(c(0, F_values)) 

# P(a < X < b):
a <- CHANGE
b <- CHANGE
sum(probabilities[values > a & values < b])

# P(a <= X < b):
sum(probabilities[values >= a & values < b])

# P(a <= X <= b):
sum(probabilities[values >= a & values <= b])


############################################################
# 5. QUESTION: "CALCULATE THE PROBABILITY THAT THE SERVICE
#               CENTER IS AT FULL CAPACITY"
#
# Poisson: X = number of requests.
# At full capacity if requests >= capacity.
############################################################

# Mean number of requests per interval:
lambda = n * p

# Maximum capacity:
capacity <- CHANGE

#P(X = capacity):
  dpois(capacity, lambda = lambdaN)

# P(X >= capacity):
1 - ppois(capacity - 1, lambda = lambda)


############################################################
# END OF THE DISCRETE PROBABILITY CHEAT SHEET
############################################################