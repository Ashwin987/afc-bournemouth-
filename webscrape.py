import pandas as pd

# Read the table from the webpage
df_list = pd.read_html('https://fbref.com/en/comps/12/misc/La-Liga-Stats', attrs={"id":"stats_squads_misc_for"})

# Check if the table is found
if len(df_list) > 0:
    df = df_list[0]  

    # Flatten MultiIndex columns if necessary
    df.columns = ['_'.join(col) if isinstance(col, tuple) else col for col in df.columns]

    # Save as CSV
    df.to_csv("stats_squads_misc_for.csv", index=False)

    # Save as Excel file
    df.to_excel("stats_squads_misc_for.xlsx", index=False, engine='openpyxl')

    print("CSV and Excel files saved: stats_squads_misc_for.csv and stats_squads_misc_for.xlsx")
else:
    print("No tables found on the webpage. Check the table ID.")
