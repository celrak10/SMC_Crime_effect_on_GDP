
################################################################################
# APPLYING SYNTHDID SCENARIO
################################################################################

devtools::install_github("synth-inference/synthdid")

library(synthdid)
library(readstata13)
library(ggplot2)

mafiaDiD <- read.dta13("dataset.dta")


control_units <- c(1:14, 20)
treatment_unit <- 21


# Filter the dataset
filtered_mafia <- mafiaDiD[mafiaDiD$reg %in% c(control_units, treatment_unit), ]

# Prepare the data for synthdid
# Ensure the data is sorted by region and year
filtered_mafia <- filtered_mafia[order(filtered_mafia$reg, filtered_mafia$year), ]

# Create matrices for synthdid
Y <- matrix(filtered_mafia$gdppercap, nrow = length(unique(filtered_mafia$reg)), byrow = TRUE)
N0 <- length(control_units)  # Number of control units
T0 <- length(unique(filtered_mafia$year[filtered_mafia$year <= 1960]))  # Number of pre-treatment periods

# Create setup
setup <- list(
  Y = Y,
  N0 = N0,
  T0 = T0
)

# Estimate the treatment effect
tau.hat <- synthdid_estimate(setup$Y, setup$N0, setup$T0)
se <- sqrt(vcov(tau.hat, method = 'placebo'))

# Output results
cat(sprintf('Point estimate: %1.2f\n', tau.hat))
cat(sprintf('95%% CI: (%1.2f, %1.2f)\n', tau.hat - 1.96 * se, tau.hat + 1.96 * se))

# Plot the results
plot(tau.hat)

# Extract and print the weights
weights <- attr(tau.hat, "weights")
cat("Control unit weights:\n")
print(weights)

