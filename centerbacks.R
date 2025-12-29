# ======================================
# 🔹 SETUP: Working Directory & Libraries
# ======================================

setwd("C:/UCLA/Bournmith project")

library(tidyverse)
library(readr)
library(cluster)  # For k-means
library(factoextra)  # For visualization
library(writexl)  # For writing Excel files

# ======================================
# 🔹 LOAD DATASETS FROM ALL LEAGUES EXCEPT BOURNEMOUTH
# ======================================

leagues <- c("Bundesliga stats", "Championship Stats", "EPL STATS", 
             "La Liga Stats", "Ligue 1 stats", "Sere A stats")  # Removed "Bournmouth"

misc_data <- list()
defensive_data <- list()
passing_data <- list()

for (league in leagues) {
  misc_path <- file.path(league, "Miscellaneous.csv")
  defensive_path <- file.path(league, "Defensive_Actions.csv")
  passing_path <- file.path(league, "Passing.csv")
  
  if (file.exists(misc_path)) {
    data_misc <- read_csv(misc_path, show_col_types = FALSE)
    data_misc$League <- league
    data_misc <- data_misc %>% select(-matches("^Unnamed"))
    misc_data[[league]] <- data_misc
  }
  
  if (file.exists(defensive_path)) {
    data_defensive <- read_csv(defensive_path, show_col_types = FALSE)
    data_defensive$League <- league
    data_defensive <- data_defensive %>% select(-matches("^Unnamed"))
    defensive_data[[league]] <- data_defensive
  }
  
  if (file.exists(passing_path)) {
    data_passing <- read_csv(passing_path, show_col_types = FALSE)
    data_passing$League <- league
    data_passing <- data_passing %>% select(-matches("^Unnamed"))
    passing_data[[league]] <- data_passing
  }
}

# ======================================
# 🔹 MERGE DATASETS INTO ONE COMBINED DATAFRAME
# ======================================

df_misc <- bind_rows(misc_data, .id = "League")
df_defensive <- bind_rows(defensive_data, .id = "League")
df_passing <- bind_rows(passing_data, .id = "League")

df_cb_misc <- df_misc %>% select(Squad, League, Aerial_Duels_Won_Percent, Interceptions)
df_cb_defensive <- df_defensive %>% select(Squad, League, Tackles_won, Tackle_Success_Percent)
df_cb_passing <- df_passing %>% select(Squad, League, PrgP)

df_cb <- df_cb_misc %>%
  left_join(df_cb_defensive, by = c("Squad", "League")) %>%
  left_join(df_cb_passing, by = c("Squad", "League"))

# ======================================
# 🔹 ESTIMATE CENTER-BACK CONTRIBUTIONS FROM TEAM DATA
# ======================================

num_cb_per_team <- 2  # Assume each team has 2 CBs playing

df_cb <- df_cb %>%
  mutate(
    Tackles_won_per_CB = Tackles_won / num_cb_per_team,
    Interceptions_per_CB = Interceptions / num_cb_per_team,
    Aerial_Duels_Won_Percent_per_CB = Aerial_Duels_Won_Percent / num_cb_per_team,
    PrgP_per_CB = PrgP / num_cb_per_team,
    Tackle_Success_Percent_per_CB = Tackle_Success_Percent
  )

# Normalize per 90 minutes

df_cb <- df_cb %>%
  mutate(
    Tackles_won_per90_CB = Tackles_won_per_CB / 38,
    Interceptions_per90_CB = Interceptions_per_CB / 38,
    PrgP_per90_CB = PrgP_per_CB / 38
  )

# ======================================
# 🔹 HANDLE NA/NaN/Inf VALUES
# ======================================

df_cb <- df_cb %>%
  mutate(across(where(is.numeric), ~ replace_na(., mean(., na.rm = TRUE)))) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.), mean(., na.rm = TRUE), .))) %>%
  drop_na()

# ======================================
# 🔹 STANDARDIZE FEATURES (Z-SCORE)
# ======================================

df_cb <- df_cb %>%
  mutate(
    Tackles_won_Z = scale(Tackles_won_per90_CB),
    Interceptions_Z = scale(Interceptions_per90_CB),
    Aerial_Duels_Z = scale(Aerial_Duels_Won_Percent_per_CB),
    PrgP_Z = scale(PrgP_per90_CB),
    Tackle_Success_Z = scale(Tackle_Success_Percent_per_CB)
  )

# ======================================
# 🔹 DETERMINE OPTIMAL NUMBER OF CLUSTERS
# ======================================

fviz_nbclust(df_cb %>% select(Tackles_won_Z, Interceptions_Z, Aerial_Duels_Z, PrgP_Z, Tackle_Success_Z), 
             kmeans, method = "wss") + ggtitle("Elbow Method for Optimal K")

# ======================================
# 🔹 RUN K-MEANS CLUSTERING
# ======================================

set.seed(42)
k <- 4  # Adjust based on the elbow method

kmeans_result <- kmeans(df_cb %>% select(Tackles_won_Z, Interceptions_Z, Aerial_Duels_Z, PrgP_Z, Tackle_Success_Z), 
                        centers = k, nstart = 25)

df_cb$Cluster <- as.factor(kmeans_result$cluster)

# ======================================
# 🔹 SAVE AND PRINT RESULTS
# ======================================

# Convert list or matrix columns to character before saving
for (col in colnames(df_cb)) {
  if (is.list(df_cb[[col]]) || is.matrix(df_cb[[col]])) {
    df_cb[[col]] <- as.character(df_cb[[col]])
  }
}

write_csv(df_cb, "Clustered_Center_Backs.csv")
write_xlsx(df_cb, "Clustered_Center_Backs.xlsx")

print("✅ Analysis complete! Cluster-based center-backs saved in CSV and Excel formats.")
print(df_cb)  # Print the dataset to the console
