# ==============================================
# ✅ SETUP: Working Directory & Load Libraries ✅
# ==============================================
setwd("C:/UCLA/Bournmith project")

library(tidyverse)
library(readr)
library(ggplot2)

# ==============================================
# ✅ LOAD GOALKEEPING DATA FROM ALL LEAGUES ✅
# ==============================================

# List of league folders
leagues <- c("Bournemouth", "Bundesliga stats", "Championship Stats", "EPL STATS", 
             "La Liga Stats", "Ligue 1 stats", "Sere A stats")

# Initialize an empty list to store data
goalkeeping_data <- list()

# Load all "Advanced Goalkeeping.csv" files
for (league in leagues) {
  file_path <- file.path(league, "Advanced Goalkeeping.csv")
  
  if (file.exists(file_path)) {
    data <- read_csv(file_path, show_col_types = FALSE)
    data$League <- league  # Add league column
    goalkeeping_data[[league]] <- data
  } else {
    message(paste("⚠️ File not found:", file_path))
  }
}

# Combine all league datasets into one dataframe
df_goalkeepers <- bind_rows(goalkeeping_data)

# Print column names to verify correct loading
print("✅ Column Names in df_goalkeepers:")
print(colnames(df_goalkeepers))  

# =====================================================
# ✅ CALCULATE LEAGUE-AVERAGE Expected_PSxG+/- SCORES ✅
# =====================================================

league_avg_stats <- df_goalkeepers %>%
  group_by(League) %>%
  summarise(
    avg_Expected_PSxG_plus_minus = mean(Expected_PSxG_plus_minus, na.rm = TRUE),
    avg_Sweeper_OPA_per90 = mean(Sweeper_OPA_per90, na.rm = TRUE),
    avg_Launched_CmpPercent = mean(Launched_CmpPercent, na.rm = TRUE)
  )

print("✅ League Average Goalkeeper Stats:")
print(league_avg_stats)

# Merge league averages back into the main dataset
df_goalkeepers <- df_goalkeepers %>%
  left_join(league_avg_stats, by = "League") %>%
  mutate(
    Expected_PSxG_plus_minus_adjusted = Expected_PSxG_plus_minus - avg_Expected_PSxG_plus_minus,
    Sweeper_OPA_per90_adjusted = Sweeper_OPA_per90 - avg_Sweeper_OPA_per90,
    Launched_CmpPercent_adjusted = Launched_CmpPercent - avg_Launched_CmpPercent
  )

# ======================================================
# ✅ FILTER BOURNEMOUTH & KEPA'S STATS FOR COMPARISON ✅
# ======================================================

# Check unique teams to verify correct name
print("✅ Unique Teams Available:")
print(unique(df_goalkeepers$Team))

# Retrieve Kepa's (Bournemouth's) stats
kepa_stats <- df_goalkeepers %>%
  filter(Team == "Bournemouth") %>%
  select(Expected_PSxG, Expected_PSxG_plus_minus_adjusted, 
         Sweeper_OPA_per90_adjusted, Sweeper_AvgDist, Launched_CmpPercent_adjusted)

if (nrow(kepa_stats) == 0) {
  stop("❌ No data found for Bournemouth! Check team names.")
}

print("✅ Kepa's Stats:")
print(kepa_stats)

# ==============================================================
# ✅ FIND GOALKEEPERS BETTER THAN KEPA (AFTER LEAGUE ADJUSTMENT)
# ==============================================================

df_better_than_kepa <- df_goalkeepers %>%
  rowwise() %>%
  mutate(
    better_count = sum(
      Expected_PSxG_plus_minus_adjusted > kepa_stats$Expected_PSxG_plus_minus_adjusted,
      Sweeper_OPA_per90_adjusted > kepa_stats$Sweeper_OPA_per90_adjusted,
      Sweeper_AvgDist > kepa_stats$Sweeper_AvgDist,
      Launched_CmpPercent_adjusted > kepa_stats$Launched_CmpPercent_adjusted
    )
  ) %>%
  ungroup() %>%
  filter(better_count >= 2)  # Only keep GKs better in at least 3 attributes

# =========================================================
# ✅ FINALIZE RESULTS: EXPORT CSV & PLOT VISUALIZATIONS ✅
# =========================================================

if (nrow(df_better_than_kepa) > 0) {
  
  better_goalkeepers <- df_better_than_kepa %>%
    select(Team, League, Expected_PSxG_plus_minus_adjusted, 
           Sweeper_OPA_per90_adjusted, Sweeper_AvgDist, 
           Launched_CmpPercent_adjusted, better_count) %>%
    arrange(desc(better_count), desc(Expected_PSxG_plus_minus_adjusted))
  
  print("✅ Goalkeepers better than Kepa (ranked by better_count):")
  print(better_goalkeepers)
  
  write_csv(better_goalkeepers, "Goalkeepers_Better_Than_Kepa_Adjusted.csv")
  print("✅ Analysis complete! List of goalkeepers saved.")
  
  # =====================================================
  # ✅ PLOT GOALKEEPERS VS KEPA (SHOT STOPPING & SWEEPER)
  # =====================================================
  
  ggplot(better_goalkeepers, aes(x = Expected_PSxG_plus_minus_adjusted, 
                                 y = Sweeper_OPA_per90_adjusted, 
                                 color = League)) +
    geom_point(size = 3, alpha = 0.7) +
    geom_vline(xintercept = kepa_stats$Expected_PSxG_plus_minus_adjusted, 
               linetype = "dashed", color = "red") +
    geom_hline(yintercept = kepa_stats$Sweeper_OPA_per90_adjusted, 
               linetype = "dashed", color = "red") +
    labs(title = "Goalkeepers Compared to Kepa",
         x = "Expected_PSxG+/- Adjusted",
         y = "Sweeper_OPA per 90 Adjusted",
         color = "League") +
    theme_minimal()
  
} else {
  print("❌ No goalkeepers found who outperform Kepa in at least 3 attributes.")
}
