# Stratified Sampling Sample Size Calculation

# Load required library
library(ggplot2)


# Input Data

# Number of strata
L <- 3

# Population sizes in each stratum
N_h <- c(500, 300, 200)  # Example

# Standard deviations in each stratum
sigma_h <- c(10, 15, 20)  # Example

# Cost per observation in each stratum (for optimal allocation)
C_h <- c(1, 2, 3)  # Example cost

# Desired margin of error
E <- 5

# Optional: Sampling bias (to adjust variance)
B <- 0  # set to 0 if no bias

# Adjusted standard deviation for bias
sigma_adj <- sqrt(sigma_h^2 + B^2)

# Total population
N <- sum(N_h)

# Proportional Allocation
n_prop_total <- (sum(N_h * sigma_adj) / N / E)^2
n_prop_h <- n_prop_total * (N_h / N)

# Neyman Allocation
n_neyman_h <- n_prop_total * (N_h * sigma_adj) / sum(N_h * sigma_adj)
n_neyman_total <- sum(n_neyman_h)


# Optimal Allocation (Cost-constrained)
n_opt_h <- n_prop_total * (N_h * sigma_adj * sqrt(C_h)) / sum(N_h * sigma_adj * sqrt(C_h))
n_opt_total <- sum(n_opt_h)


# Output Results
allocation <- data.frame(
  Stratum = paste0("S", 1:L),
  N_h = N_h,
  Sigma_h = sigma_h,
  Proportional = round(n_prop_h, 1),
  Neyman = round(n_neyman_h, 1),
  Optimal = round(n_opt_h, 1)
)

print(allocation)
cat("\nTotal sample size (Proportional):", round(n_prop_total,1), "\n")
cat("Total sample size (Neyman):", round(n_neyman_total,1), "\n")
cat("Total sample size (Optimal):", round(n_opt_total,1), "\n")

# Plot Sample Allocation
allocation_long <- reshape2::melt(allocation, id.vars = c("Stratum", "N_h", "Sigma_h"),
                                  variable.name = "Method", value.name = "SampleSize")

ggplot(allocation_long, aes(x = Stratum, y = SampleSize, fill = Method)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Sample Allocation by Strata and Method",
       y = "Sample Size", x = "Stratum") +
  theme_minimal()