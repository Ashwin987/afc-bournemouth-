import pandas as pd

# Load the cleaned dataset
file_path = "Advanced Goalkeeping 2024-2025 Bournemouth Premier League.csv"
df = pd.read_csv(file_path)

# Display the first few rows
print(df.head())

# Print column names for reference
print("\nColumn Names:", df.columns)
