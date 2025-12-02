library(dplyr)
library(readr)
library(stringr)

setwd("~/Documents/ds/project/")

# Load Data (Assume base directory of project)
spotrac <- read_csv("data/unclean/Spotrac_Data.csv")
pfr <- read_csv("data/unclean/PFR_Data.csv")

# Clean Spotrac Data
spotrac_clean <- spotrac %>%
  # Remove $ and commas from numeric columns
  mutate(across(c(Contracts, `Contracts Value`), 
                ~ as.numeric(str_remove_all(., "[$,]")))) %>%
  # Ensure Season is numeric
  mutate(Season = as.numeric(Season))

# Clean PFR Data
pfr_clean <- pfr %>%
  mutate(across(everything(), ~ str_remove_all(., "[+*]"))) %>%
  mutate(across(everything(), str_trim)) %>%
  mutate(Season = as.numeric(Season)) %>%
  rename(TeamName = Team) %>%
  mutate(
    TeamName = case_when(
      str_detect(TeamName, regex("Washington", ignore_case = TRUE)) ~ "Washington Commanders",
      TRUE ~ TeamName
    )
  )

# Map Spotrac Abbreviations to Full Team Names
team_map <- data.frame(
  Abbreviation = c(
    "ARI","ATL","BAL","BUF","CAR","CHI","CIN","CLE","DAL","DEN",
    "DET","GB","HOU","IND","JAX","KC","LV","LAC","LAR","MIA",
    "MIN","NE","NO","NYG","NYJ","PHI","PIT","SEA","SF","TB",
    "TEN","WAS","OAK","SD","STL"
  ),
  TeamName = c(
    "Arizona Cardinals","Atlanta Falcons","Baltimore Ravens","Buffalo Bills",
    "Carolina Panthers","Chicago Bears","Cincinnati Bengals","Cleveland Browns",
    "Dallas Cowboys","Denver Broncos","Detroit Lions","Green Bay Packers",
    "Houston Texans","Indianapolis Colts","Jacksonville Jaguars","Kansas City Chiefs",
    "Las Vegas Raiders","Los Angeles Chargers","Los Angeles Rams","Miami Dolphins",
    "Minnesota Vikings","New England Patriots","New Orleans Saints","New York Giants",
    "New York Jets","Philadelphia Eagles","Pittsburgh Steelers","Seattle Seahawks",
    "San Francisco 49ers","Tampa Bay Buccaneers","Tennessee Titans","Washington Commanders",
    "Oakland Raiders","San Diego Chargers","St. Louis Rams"
  )
)

# Map Spotrac abbreviations to full team names
spotrac_clean <- spotrac_clean %>%
  left_join(team_map, by = c("Team" = "Abbreviation"))

# Join Spotrac info to PFR by TeamName + Season
pfr_with_contracts <- pfr_clean %>%
  left_join(
    spotrac_clean %>% select(TeamName, Season, Contracts, `Contracts Value`),
    by = c("TeamName", "Season")
  )

# Keep only relevant columns and add W-L%
pfr_final <- pfr_with_contracts %>%
  select(Season, TeamName, W, L, Contracts, `Contracts Value`) %>%  # keep only these
  mutate(`W-L%` = as.numeric(W) / (as.numeric(W) + as.numeric(L)))   # Recalculate win %

# Save final dataset
write_csv(pfr_final, "data/unclean/RecordsAndSpending.csv")

print("Final dataset created with Season, TeamName, W, L, Contracts, Contracts Value, and W-L%.")
