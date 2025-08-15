import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from scpi_pkg.scdata import scdata
from scpi_pkg.scest import scest
from scpi_pkg.scpi import scpi
from scpi_pkg.scplot import scplot
from sklearn.preprocessing import StandardScaler
from scipy.stats import norm

# Load the dataset
data = pd.read_csv('BasededatosOG.csv')

# Define variables
id_var = 'region'
outcome_var = 'gdppercap'
time_var = 'year'
predictors = ["gdppercap", "invrate", "shvain", "shvaag", "shvams", "shvanms", "shskill", "density"]
cov_adj = None
period_pre = np.arange(1951, 1961)
period_post = np.arange(1961, data['year'].max() + 1)
unit_tr = 'NEW'
unit_co = ['PIE', 'VDA', 'LOM', 'TAA', 'VEN', 'FVG', 'LIG', 'EMR', 'TOS', 'UMB', 'MAR', 'LAZ', 'ABR', 'MOL', 'SAR']
constant = True
cointegrated_data = True

# Filter data to include only treated and control units
filtered_data = data[data['region'].isin([unit_tr] + unit_co)]

# Scale the predictors
scaler = StandardScaler()
filtered_data[predictors] = scaler.fit_transform(filtered_data[predictors])

# Prepare the data for the synthetic control
data_prep = scdata(df=filtered_data, id_var=id_var, time_var=time_var,
                   outcome_var=outcome_var, period_pre=period_pre,
                   period_post=period_post, unit_tr=unit_tr,
                   unit_co=unit_co, features=predictors,
                   cov_adj=cov_adj, cointegrated_data=cointegrated_data, constant=constant)

# SC - point estimation with simplex
est_si = scest(data_prep, w_constr={'name': "simplex"})
print(est_si)

# Perform inference
w_constr = {'name': 'simplex', 'Q': 1}
u_missp = True
u_sigma = "HC1"
u_order = 1
u_lags = 0
e_method = "gaussian"
e_order = 1
e_lags = 0
e_alpha = 0.05
u_alpha = 0.05
sims = 200
cores = 1

# Inference using scpi
pi_si = scpi(data_prep, sims=sims, w_constr=w_constr, u_order=u_order, u_lags=u_lags,
             e_order=e_order, e_lags=e_lags, e_method=e_method, u_missp=u_missp,
             u_sigma=u_sigma, cores=cores, e_alpha=e_alpha, u_alpha=u_alpha)
print(pi_si)

# Accessing confidence intervals
ci_all_gaussian = pi_si.CI_all_gaussian

lower_bounds = ci_all_gaussian['Lower'].values
upper_bounds = ci_all_gaussian['Upper'].values

# Extracting the results from the est_si object
synthetic_control_pre = est_si.Y_pre_fit.values.flatten()
synthetic_control_post = est_si.Y_post_fit.values.flatten()

# Combine pre-treatment and post-treatment results
synthetic_control = np.concatenate((synthetic_control_pre, synthetic_control_post))

# Actual treated unit outcomes
treated_unit_outcome_pre = data_prep.Y_pre.T.values.flatten()
treated_unit_outcome_post = data_prep.Y_post.T.values.flatten()
treated_unit_outcome = np.concatenate((treated_unit_outcome_pre, treated_unit_outcome_post))

# Time periods
time_pre = data_prep.period_pre
time_post = data_prep.period_post

# Ensure alignment of periods for pre- and post-treatment
min_length_pre = min(len(time_pre), len(treated_unit_outcome_pre), len(synthetic_control_pre))
min_length_post = min(len(time_post), len(treated_unit_outcome_post), len(synthetic_control_post), len(lower_bounds), len(upper_bounds))

time_pre = time_pre[:min_length_pre]
treated_unit_outcome_pre = treated_unit_outcome_pre[:min_length_pre]
synthetic_control_pre = synthetic_control_pre[:min_length_pre]

time_post = time_post[:min_length_post]
treated_unit_outcome_post = treated_unit_outcome_post[:min_length_post]
synthetic_control_post = synthetic_control_post[:min_length_post]
lower_bounds = lower_bounds[:min_length_post]
upper_bounds = upper_bounds[:min_length_post]

# Compute p-values for post-treatment period
difference_post = treated_unit_outcome_post - synthetic_control_post
standard_errors_post = (upper_bounds - lower_bounds) / (2 * norm.ppf(1 - e_alpha / 2))

p_values_post = 2 * (1 - norm.cdf(np.abs(difference_post / standard_errors_post)))

# Create a DataFrame to display results
results_post = pd.DataFrame({
    'Year': time_post,
    'Treated': treated_unit_outcome_post,
    'Synthetic': synthetic_control_post,
    'Difference': difference_post,
    'Lower Bound': lower_bounds,
    'Upper Bound': upper_bounds,
    'Standard Error': standard_errors_post,
    'P-Value': p_values_post
})

print(results_post)

# Combine pre- and post-treatment periods for plotting
full_time = np.concatenate((time_pre, time_post))
full_treated = np.concatenate((treated_unit_outcome_pre, treated_unit_outcome_post))
full_synthetic = np.concatenate((synthetic_control_pre, synthetic_control_post))

# Plot results for the entire period
plt.plot(full_time, full_treated, label='Treated Unit')
plt.plot(full_time, full_synthetic, label='Synthetic Control', linestyle='--')
plt.axvline(x=1960, color='r', linestyle='--', label='Treatment Start')
plt.xlabel('Year')
plt.ylabel('GDP per Capita')
plt.legend()
plt.show()
