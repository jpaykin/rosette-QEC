import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
# 1. Experimental parameters
L = 3
n = 2 * L**2
shots = 1000

rosette_file = f"Results/toric-L{L}-all15-N{shots}.csv"
stim_file = f"Results/stim-toric-L{L}-all15-N{shots}.csv"


# Load Stim and Rosette datasets
rosette_df = pd.read_csv(rosette_file)
stim_df = pd.read_csv(stim_file)



print(f"Rosette dataset:")
print(rosette_df.head())
print(f"\nStim dataset:")
print(stim_df.head())
print("\nDataset sizes:")
print(f"Rosette:", rosette_df.shape)
print(f"Stim:", stim_df.shape)

# validate datasets
expected_columns = ["sample", "class", "weight"]
assert list(rosette_df.columns) == list(expected_columns), f"Rosette CSV columns mismatch: {rosette_df.columns}"
assert list(stim_df.columns) == list(expected_columns), f"Stim CSV columns mismatch: {stim_df.columns}"
assert len(rosette_df) == shots, f"Rosette CSV has {len(rosette_df)} rows, expected {shots}"
assert len(stim_df) == shots, f"Stim CSV has {len(stim_df)} rows, expected {shots}"
print("Datasets validated successfully.")


expected_classes = {
  a+b for a in "IXYZ" for b in "IXYZ" 
  if a+b != "II"
}

assert set(rosette_df["class"]).issubset(expected_classes), f"Rosette CSV has unexpected classes: {set(rosette_df['class']) - expected_classes}"
assert set(stim_df["class"]).issubset(expected_classes), f"Stim CSV has unexpected classes: {set(stim_df['class']) - expected_classes}"
print("Class labels validated successfully.")

#verify weight bounds
assert rosette_df["weight"].between(L, n).all(), f"Rosette CSV has weights outside [L, {n}]"
assert stim_df["weight"].between(L, n).all(), f"Stim CSV has weights outside [L, {n}]"
print("Weight bounds validated successfully.")


# comparing summary statistics
#pandas descrive function calcs describtive stats automatically such as count mean std min and more
summary = pd.DataFrame({
  "Rosette": rosette_df["weight"].describe(),
  "Stim": stim_df["weight"].describe()
})

print("\nWeight Distribution Summary")
print(summary)
print("\nExpected mean", 3/4 * n)



#Plot logical error weight distributions
weight_range = range(L, n+1)
rosette_distribution = (rosette_df["weight"].value_counts(normalize=True).reindex(weight_range, fill_value=0)
)

stim_distribution = (
  stim_df["weight"].value_counts(normalize=True).reindex(weight_range, fill_value=0)
)

distribution_comparison = pd.DataFrame({
  "Rosette": rosette_distribution,
  "Stim": stim_distribution
})

print("\nNormalized Weight Distributions:")
print(distribution_comparison) 

assert np.isclose(rosette_distribution.sum(), 1)
assert np.isclose(stim_distribution.sum(), 1)
print("Distribution normalization verified")

plt.figure(figsize=(10,6))
plt.plot(
  weight_range,
  rosette_distribution,
  marker="o",
  label="Rosette"
)

plt.plot(
  weight_range,
  stim_distribution,
  marker="s",
  linestyle="--",
  label="Stim"
)

plt.xlabel("Physical Pauli Weight")
plt.ylabel("Probability")
plt.title(f"Logical Error Weight Distribution (L={L}, N={shots})")
plt.xticks(list(weight_range))
plt.legend()
plt.grid(alpha=0.3)
plt.tight_layout()
plt.show()

# 6. Quantify statistical differences


print("Total variation distance:", tvd)

# 7. Compare individual logical class distributions