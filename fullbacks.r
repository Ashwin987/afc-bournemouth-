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

leagues <- c("Bundesliga stats", "EPL STATS", "La Liga Stats", "Ligue 1 stats", "Sere A stats", "Championship Stats")  

data_list <- list()

for (league in leagues) {
  defensive_path <- file.path(league, "Defensive_Actions.csv")
  standard_path <- file.path(league, "Standard.csv")
  possession_path <- file.path(league, "Possession.csv")
  miscellaneous_path <- file.path(league, "Miscellaneous.csv")
  
  
  if (file.exists(defensive_path)) {
    data_defensive <- read_csv(defensive_path, show_col_types = FALSE)
    data_defensive$League <- league
    data_list[[league]]$defensive <- data_defensive %>% select(Squad, League, Tackles_won, Tackle_Success_Percent)
  }
  
  if (file.exists(standard_path)) {
    data_standard <- read_csv(standard_path, show_col_types = FALSE)
    data_standard$League <- league
    data_list[[league]]$standard <- data_standard %>% select(Squad, League, PrgP, PrgC)
  }
  
  
  if (file.exists(miscellaneous_path)) {
    data_miscellaneous <- read_csv(miscellaneous_path, show_col_types = FALSE)
    data_miscellaneous$League <- league
    data_list[[league]]$miscellaneous <- data_miscellaneous %>% select(Squad, League, Interceptions)
  }
  
  
  if (file.exists(possession_path)) {
    data_possession <- read_csv(possession_path, show_col_types = FALSE)
    data_possession$League <- league
    data_list[[league]]$possession <- data_possession %>% select(Squad, League, `Carries_1/3`)
  }
}

# ======================================
# 🔹 MERGE DATA INTO ONE DATAFRAME
# ======================================

df_rb <- bind_rows(lapply(data_list, function(x) {
  reduce(x, left_join, by = c("Squad", "League"))
}), .id = "League")

# ======================================
# 🔹 APPLY LEAGUE WEIGHTS
# ======================================

league_weights <- c(
  "EPL STATS" = 1.00,  
  "Bundesliga stats" = 0.90,  
  "La Liga Stats" = 0.90,  
  "Sere A stats" = 0.90,  
  "Ligue 1 stats" = 0.90,  
  "Championship Stats" = 0.75  
)

df_rb <- df_rb %>%
  mutate(
    League_Weight = league_weights[League],
    Tackles_won_adj = Tackles_won * League_Weight,
    Tackle_Success_Percent_adj = Tackle_Success_Percent * League_Weight,
    Interceptions_adj = Interceptions * League_Weight,
    PrgP_adj = PrgP * League_Weight,
    PrgC_adj = PrgC * League_Weight,
    Carries_1_3_adj = `Carries_1/3` * League_Weight
  )

# ======================================
# 🔹 HANDLE NA/NaN/Inf VALUES
# ======================================

df_rb <- df_rb %>%
  mutate(across(where(is.numeric), ~ replace_na(., mean(., na.rm = TRUE)))) %>%
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.), mean(., na.rm = TRUE), .))) %>%
  drop_na()

# ======================================
# 🔹 STANDARDIZE FEATURES (Z-SCORE)
# ======================================

df_rb <- df_rb %>%
  mutate(
    Tackles_won_Z = scale(Tackles_won_adj),
    Tackle_Success_Z = scale(Tackle_Success_Percent_adj),
    Interceptions_Z = scale(Interceptions_adj),
    PrgP_Z = scale(PrgP_adj),
    PrgC_Z = scale(PrgC_adj),
    Carries_1_3_Z = scale(Carries_1_3_adj)
  )

# ======================================
# 🔹 DETERMINE OPTIMAL NUMBER OF CLUSTERS
# ======================================

fviz_nbclust(df_rb %>% select(Tackles_won_Z, Tackle_Success_Z, Interceptions_Z, PrgP_Z, PrgC_Z, Carries_1_3_Z), 
             kmeans, method = "wss") + ggtitle("Elbow Method for Optimal K")

# ======================================
# 🔹 RUN K-MEANS CLUSTERING
# ======================================

set.seed(42)
k <- 4  # Adjust based on the elbow method

kmeans_result <- kmeans(df_rb %>% select(Tackles_won_Z, Tackle_Success_Z, Interceptions_Z, PrgP_Z, PrgC_Z, Carries_1_3_Z), 
                        centers = k, nstart = 25)

df_rb$Cluster <- as.factor(kmeans_result$cluster)

# ======================================
# 🔹 SAVE AND PRINT RESULTS
# ======================================

# Convert list or matrix columns to character before saving
for (col in colnames(df_rb)) {
  if (is.list(df_rb[[col]]) || is.matrix(df_rb[[col]])) {
    df_rb[[col]] <- as.character(df_rb[[col]])
  }
}

write_csv(df_rb, "Clustered_Right_Backs.csv")
write_xlsx(df_rb, "Clustered_Right_Backs.xlsx")

print("✅ Analysis complete! Cluster-based right-backs saved in CSV and Excel formats.")
print(df_rb)  # Print the dataset to the console
