# Sampling 2 : Sample Size Estimation for Population Mean
# Stratified Sampling with Cost, Time and Bias

# Load required libraries
library(ggplot2)
library(reshape2)


# INPUT DATA

L <- 3                               # Number of subgroups (strata)

N_h <- c(500, 300, 200)              # Population sizes in each subgroup
sigma_h <- c(10, 15, 20)             # Standard deviations
C_h <- c(1, 2, 3)                    # Cost per observation
t_h <- c(2, 3, 4)                    # Time per observation (used conceptually)

E <- 5                               # Desired margin of error
B <- 0                               # Sampling bias

# BIAS ADJUSTMENT
sigma_adj <- sqrt(sigma_h^2 + B^2)

N <- sum(N_h)

# PROPORTIONAL ALLOCATION
n_total <- (sum(N_h * sigma_adj) / (N * E))^2
n_prop_h <- n_total * (N_h / N)


# NEYMAN ALLOCATION
n_neyman_h <- n_total * (N_h * sigma_adj) / sum(N_h * sigma_adj)

# OPTIMAL (COST-BASED) ALLOCATION
n_opt_h <- n_total * (N_h * sigma_adj * sqrt(C_h)) /
  sum(N_h * sigma_adj * sqrt(C_h))


# RESULTS TABLE
results <- data.frame(
  Stratum = paste0("S", 1:L),
  Population = N_h,
  SD = sigma_h,
  Proportional = round(n_prop_h, 2),
  Neyman = round(n_neyman_h, 2),
  Optimal = round(n_opt_h, 2)
)

print(results)

cat("\nTotal Sample Size =", round(n_total, 2), "\n")


# PLOT: DESIGN OF THE EXPERIMENT
results_long <- melt(results,
                     id.vars = c("Stratum", "Population", "SD"),
                     variable.name = "Method",
                     value.name = "SampleSize")

ggplot(results_long, aes(x = Stratum, y = SampleSize, fill = Method)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Stratified Sampling Design (Sampling 2)",
       x = "Subgroups (Strata)",
       y = "Sample Size") +
  theme_minimal()
