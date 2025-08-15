###############################################################################
#EXTENSION OF PINOTTI (2015) WITH SCPI PACKAGE
#JORGE ALFONSO CEBALLOS NUÑEZ
#222228884
###############################################################################

library(scpi)
library(readstata13)

# Set working directory (adjust the path as needed)
setwd("C:/Users/Celra/OneDrive/Escritorio/HALLE DATA SCIENCE/4. Fourth Semester/Seminar of Econometrics/Original/PAPER_AC")

#Dataset
MafiaSynth <- read.dta13("dataset.dta")
MafiaSynth <- as.data.frame(MafiaSynth)
class(MafiaSynth)
class(MafiaSynth$year)

# Data preparation for the synthetic control method
scdata_out <- scdata(
  df= MafiaSynth,
  id.var = "reg",       # Column for region ID
  time.var = "year",    # Column for time
  outcome.var = "gdppercap",  # Dependent variable
  period.pre = 1951:1960,  # Pre-treatment period
  period.post = 1970:2007, # Post-treatment period
  unit.tr = 21,        # Treatment unit
  unit.co = c(1:14, 20), # Control units
  features = c("gdppercap", "invrate", "shvain", "shvaag", "shvams", "shvanms", "shskill", "density"),
  verbose = TRUE #To see the possible errors on console
)

#Weight estimation

# Simplex Method
simplex_est <- scest(scdata_out, w.constr = list(name = "simplex"))
print(simplex_est)

# Lasso Method
lasso_est <- scest(scdata_out, w.constr = list(name = "lasso"))
print(lasso_est)

# OLS Method
ols_est <- scest(scdata_out, w.constr = list(name = "ols"))
print(ols_est)

# Donors weights over GDP (before treatment)
simplex_synth <- scdata_out$Y.donors %*% simplex_est$est.results$w
lasso_synth <- scdata_out$Y.donors %*% lasso_est$est.results$w
ols_synth <- scdata_out$Y.donors %*% ols_est$est.results$w
simplex_synth
lasso_synth
ols_synth



# Perform the SCPI estimation simplex
scpi_simplex <- scpi(
  data = scdata_out, 
  w.constr = list(name = "simplex"),
  u.alpha = 0.05,  # Confidence level for in-sample uncertainty
  e.alpha = 0.05,  # Confidence level for out-of-sample uncertainty
  sims = 1000,     # Number of simulations for uncertainty quantification
  plot = TRUE,     # Whether to generate plots automatically
  plot.name = "Simplex_estimation",
  verbose = TRUE   # Print additional information in the console
)
# Print the results
print(scpi_simplex)

# Perform the SCPI estimation lasso
scpi_lasso <- scpi(
  data = scdata_out, 
  w.constr = list(name = "lasso"),
  u.alpha = 0.05,  # Confidence level for in-sample uncertainty
  e.alpha = 0.05,  # Confidence level for out-of-sample uncertainty
  sims = 1000,     # Number of simulations for uncertainty quantification
  plot = TRUE,     # Whether to generate plots automatically
  plot.name = "Lasso_estimation",
  verbose = TRUE   # Print additional information in the console
)
# Print the results
print(scpi_lasso)

#As lasso overfits I let more time for the pre treatment period since there are less observations needed
#compared with how much parameters are. the model is creating huge bounds of uncertainty.


# Perform the SCPI estimation lasso with 

# Data preparation for lasso 
scdata_out2 <- scdata(
  df= MafiaSynth,
  id.var = "reg",       # Column for region ID
  time.var = "year",    # Column for time
  outcome.var = "gdppercap",  # Dependent variable
  period.pre = 1951:1975,  # Pre-treatment period
  period.post = 1976:2007, # Post-treatment period
  unit.tr = 21,        # Treatment unit
  unit.co = c(1:14, 20), # Control units
  features = c("gdppercap", "shvain", "shvaag", "shskill", "density"), 
  #Reducing the parameter just to industry and aggricultural added value, since in the previous estimations
  #the relevant weight in the parameters is the gdppercap, shvain and shvaag (for MSCMT )
  verbose = TRUE #To see the possible errors on console
)

# Perform the SCPI estimation lasso
scpi_lasso2 <- scpi(
  data = scdata_out2, 
  w.constr = list(name = "lasso"),
  u.alpha = 0.05,  # Confidence level for in-sample uncertainty
  e.alpha = 0.05,  # Confidence level for out-of-sample uncertainty
  sims = 1000,     # number of simulations for uncertainty quantification
  plot = TRUE,     # Whether to generate plots automatically
  plot.name = "Second_Lasso_estimation",
  verbose = TRUE   # Print additional information in the console
)
# Print the results
print(scpi_lasso2)

# Perform the SCPI estimation ols
scpi_ols <- scpi(
  data = scdata_out, 
  w.constr = list(name = "ols"),
  u.alpha = 0.05,  # Confidence level for in-sample uncertainty
  e.alpha = 0.05,  # Confidence level for out-of-sample uncertainty
  sims = 1000,     # Number of simulations for uncertainty quantification
  plot = TRUE,     # Whether to generate plots automatically
  plot.name = "OLS_estimation",
  verbose = TRUE   # Print additional information in the console
)
# Print the results
print(scpi_ols)

