
# Load necessary packages
if (!require(devtools)) install.packages("devtools")
devtools::install_github("synth-inference/synthdid")

library(synthdid)
library(readstata13)
library(ggplot2)

# Load the dataset
mafia <- read.dta13("dataset.dta")

# Filter the data for control and treatment units
control_units <- c(1:14, 20)
treatment_unit <- 21

# Filter the dataset
filtered_mafia <- mafia[mafia$reg %in% c(control_units, treatment_unit), ]

# Ensure the data is sorted by region and year
filtered_mafia <- filtered_mafia[order(filtered_mafia$reg, filtered_mafia$year), ]

# Create matrices for synthdid
# Ensure Y is in the correct format: regions (rows) x time periods (columns)
years <- sort(unique(filtered_mafia$year))
regions <- unique(filtered_mafia$reg)

regions
control_units

# Initialize Y matrix
Y <- matrix(NA, nrow = length(regions), ncol = length(years))

# Fill Y matrix with gdppercap values
for (i in 1:length(regions)) {
  for (j in 1:length(years)) {
    Y[i, j] <- filtered_mafia$gdppercap[filtered_mafia$reg == regions[i] & filtered_mafia$year == years[j]]
  }
}

# Ensure the dimensions match expectations
N0 <- length(control_units)  # Number of control units
T0 <- length(1951:1960)  # Number of pre-treatment periods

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

#Plotting
plot(tau.hat)


# Extract the synthetic control estimates
synthetic_control <- setup$Y
synthetic_control[setup$N0 + 1, ] <- setup$Y[setup$N0 + 1, ] - as.vector(rep(tau.hat, ncol(setup$Y)))

# Calculate residuals (errors)
residuals <- setup$Y - synthetic_control

# Convert residuals to a long format data frame for ggplot
residuals_long <- data.frame(
  year = rep(years, each = length(regions)),
  region = rep(regions, times = length(years)),
  residual = as.vector(residuals)
)

# Plotting distribution of residuals
ggplot(residuals_long, aes(x = residual)) +
  geom_histogram(binwidth = 100, fill = 'blue', alpha = 0.7) +
  labs(title = "Distribution of Residuals",
       x = "Residuals",
       y = "Frequency") +
  theme_minimal()

#density plot
ggplot(residuals_long, aes(x = residual)) +
  geom_density(fill = 'blue', alpha = 0.7) +
  labs(title = "Density Plot of Residuals",
       x = "Residuals",
       y = "Density") +
  theme_minimal()


###############################################
# Checking the average GDP per capita
###############################################

# Calculate average GDP per capita for each control region over the pre-treatment period (1951-1960)
pre_treatment_period <- 1951:1960
control_data_pre_treatment <- filtered_mafia %>%
  filter(reg %in% control_units & year %in% pre_treatment_period)

avg_gdp_per_capita <- control_data_pre_treatment %>%
  group_by(region) %>%
  summarize(avg_gdppercap = mean(gdppercap, na.rm = TRUE))

# Plot the differences in average GDP per capita among control regions
ggplot(avg_gdp_per_capita, aes(x = region, y = avg_gdppercap)) +
  geom_bar(stat = "identity", fill = 'blue', alpha = 0.7) +
  labs(title = "Average GDP per Capita Among Control Regions (1951-1960)",
       x = "Region",
       y = "Average GDP per Capita") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


###############################################
# Weights
###############################################


# Extract and print the weights
weights <- attr(tau.hat, "weights")
cat("Control unit weights:\n")
print(weights)

# Control unit names (assuming the order is the same as in `omega`)
control_unit_names <- c(1:14, 20)

# Data frame for plotting
weights_df <- data.frame(
  ControlUnit = control_unit_names,
  Weight = weights$omega
)

# Plotting the control unit weights
ggplot(weights_df, aes(x = factor(ControlUnit), y = Weight)) +
  geom_bar(stat = "identity", fill = 'blue', alpha = 0.7) +
  labs(title = "Control Unit Weights",
       x = "Control Unit",
       y = "Weight") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


