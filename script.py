import pandas as pd

# Load the dataset
file_path = "Bournmouth/Advanced Goalkeeping 2024-2025 Bournemouth Premier League.csv"
df = pd.read_csv(file_path)

# Print current column names (for debugging)
print("Original Columns:", df.columns)

# Check if the first row contains actual headers (multi-level issue)
df.columns = df.iloc[0]  # Set first row as column headers
df = df[1:].reset_index(drop=True)  # Remove the first row from the data

# Print fixed column names
print("Fixed Columns:", df.columns)

# Automatically clean column names
df.columns = [col.strip() for col in df.columns]  # Remove leading/trailing spaces

# Remove non-player rows (Squad Total, Opponent Total)
df = df[~df["Player"].str.contains("Squad Total|Opponent Total", na=False)]

# Convert numeric columns to float (for calculations)
numeric_cols = df.columns[4:]  # Exclude Player, Nation, Pos, Age
df[numeric_cols] = df[numeric_cols].apply(pd.to_numeric, errors='coerce')

# Save cleaned dataset
cleaned_file = "bournemouth_goalkeeping_cleaned.csv"
df.to_csv(cleaned_file, index=False)

# Display first few rows
print(df.head())
print(f"\n✅ Cleaned data saved to {cleaned_file}")
