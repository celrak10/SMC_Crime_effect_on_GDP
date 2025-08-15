
import pandas as pd
import matplotlib.pyplot as plt
from SyntheticControlMethods import Synth, import_data

# Load the dataset
data = pd.read_csv('dataset.csv')

# Define your treated unit, control units, and predictors
treated_unit = 'NEW'
control_units = ['PIE', 'VDA', 'LOM', 'TAA', 'VEN', 'FVG', 'LIG', 'EMR', 'TOS', 'UMB', 'MAR', 'LAZ', 'ABR', 'MOL', 'SAR']
predictors = ["gdppercap", "invrate", "shvain", "shvaag", "shvams", "shvanms", "shskill", "density"]

# Prepare the data dictionary for the Synth package
data_dict = {
    'df': data,
    'time': 'year',
    'unit_name': 'region',
    'outcome': 'gdppercap',
    'treatment_start_time': 1961,  # Start of the treatment period (post-1960)
    'treated_units': [treated_unit],
    'control_units': control_units,
    'time_predictors_prior': list(range(1951, 1961)),  # Pre-treatment period
    'time_optimize_ssr': list(range(1951, 1961))  # Period to optimize SSR
}

# Import data into the Synth class
synth_data = import_data(data_dict)

# Initialize the Synth object
synth = Synth(synth_data)

# Fit the model
synth.fit()

# Extract the synthetic control
synthetic_control = synth.predict()

# Plot the results
time = data[data['region'] == treated_unit]['year']
treated_unit_outcome = data[data['region'] == treated_unit]['gdppercap']

plt.plot(time, treated_unit_outcome, label='Treated Unit')
plt.plot(time, synthetic_control, label='Synthetic Control', linestyle='--')
plt.axvline(x=1960, color='r', linestyle='--', label='Treatment Start')
plt.xlabel('Year')
plt.ylabel('GDP per Capita')
plt.legend()
plt.show()