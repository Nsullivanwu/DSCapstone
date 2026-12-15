library(tidyverse)

#-----------------------------------
# READ AND COMBINE FILES
#-----------------------------------
coded_files <- list.files(
  "data/coded",
  pattern = "[.]csv$",
  full.names = TRUE
)

# Check that all 18 games are present
length(coded_files)

# Read all columns as character first so files combine consistently
all_shots <- coded_files |>
  map_dfr(
    ~ read_csv(
      .x,
      show_col_types = FALSE,
      col_types = cols(
        .default = col_character()
      )
    )
  )

# Check number of shots and games
nrow(all_shots)
n_distinct(all_shots$game_id)

#----------
# CONVERT 
#----------
all_shots <- all_shots |>
  mutate(
    shot_id = as.integer(shot_id),
    start_time = as.numeric(start_time),
    start_time_min = as.numeric(start_time_min),
    start_time_sec = as.numeric(start_time_sec),
    goal = as.integer(goal),
    shot_clock = as.numeric(shot_clock)
  )

#----------------
# INCONSISTENCIES
#----------------
all_shots <- all_shots |>
  mutate(
    # GM3 was incorrectly coded as 6v4
    advantage = case_when(
      game_id == "GM3" & advantage == "6v4" ~ "6v5",
      TRUE ~ advantage
    ),
    
    # Standardize shot prep wording
    shot_prep = case_when(
      game_id == "GM11" & shot_id == 23 ~ "Pick-Up & Shot",
      shot_prep == "Pick-up & shot" ~ "Pick-Up & Shot",
      TRUE ~ shot_prep
    ),
    
    # Standardize unknown shooter
    shooter = case_when(
      game_id == "GM22" &
        shot_id == 26 &
        shooter == "Unsure" ~ "Unknown",
      TRUE ~ shooter
    ),
    
    # Standardize target-location labels
    target_loc = recode(
      target_loc,
      "GCL" = "GLC",
      "GCH" = "GHC"
    ),
    
    # Standardize capitalization
    post_shot = recode(
      post_shot,
      "no" = "No"
    )
  )


#-----------------------------------
# DOCUMENT GOALS THAT DID NOT COUNT IN OFFICIAL BOX SCORE
#-----------------------------------
all_shots <- all_shots |>
  mutate(
    notes = case_when(
      
      game_id == "GM5" & shot_id == 20 ~
        "Shot entered goal but was not counted in official score",
      
      game_id == "GM25" & shot_id == 7 ~
        "Shot entered goal but was not counted in official score",
      
      game_id == "GM11" & shot_id == 28 ~
        "Shot entered goal but was not counted in official score",
      
      TRUE ~ notes
    )
  )


#------------------------
# OFFICIAL GOAL VARIABLE
#------------------------
all_shots <- all_shots |>
  mutate(
    official_goal = goal,
    
    official_goal = case_when(
      game_id == "GM5"  & shot_id == 20 ~ 0L,
      game_id == "GM25" & shot_id == 7  ~ 0L,
      game_id == "GM11" & shot_id == 28 ~ 0L,
      TRUE ~ official_goal
    )
  )

#-----------------------------------
# NEAR-SIDE/CROSS-CAGE VARIABLE
#-----------------------------------
all_shots <- all_shots |>
  mutate(
    cage_side = case_when(
      
      # Center of goal
      target_loc %in% c("GHC", "GLC") ~ "Center",
      
      # Right side of pool: zones 1, 2, 3, 8
      shot_zone %in% c("1", "2", "3", "8") &
        target_loc %in% c("GHL", "GLL") ~ "Near-side",
      
      shot_zone %in% c("1", "2", "3", "8") &
        target_loc %in% c("GHR", "GLR") ~ "Cross-cage",
      
      # Left side of pool: zones 4, 5, 6, 7
      shot_zone %in% c("4", "5", "6", "7") &
        target_loc %in% c("GHR", "GLR") ~ "Near-side",
      
      shot_zone %in% c("4", "5", "6", "7") &
        target_loc %in% c("GHL", "GLL") ~ "Cross-cage",
      
      # Uncertain target
      target_loc == "Unsure" ~ "Unsure",
      
      # Half-court, N/A, penalties, etc.
      TRUE ~ "N/A"
    )
  )

# crosscage skip varibles 

all_shots <- all_shots |>
  mutate(
    shot_combo = case_when(
      cage_side == "Cross-cage" & shot_type == "Skip" ~
        "Cross-cage Skip",
      
      cage_side == "Near-side" & shot_type == "Skip" ~
        "Near-side Skip",
      
      cage_side == "Cross-cage" & shot_type == "Direct" ~
        "Cross-cage Direct",
      
      cage_side == "Near-side" & shot_type == "Direct" ~
        "Near-side Direct",
      
      cage_side == "Cross-cage" & shot_type == "Lob" ~
        "Cross-cage Lob",
      
      cage_side == "Near-side" & shot_type == "Lob" ~
        "Near-side Lob",
      
      TRUE ~ NA_character_
    )
  )
#--
# CHECK
#--
count(all_shots, advantage)
count(all_shots, shot_prep)
count(all_shots, target_loc)
count(all_shots, shooter)
count(all_shots, cage_side)
count(all_shots, shot_combo)

#-----------------
# CHECK DUPLICATES
#-----------------
all_shots |>
  count(game_id, shot_id) |>
  filter(n > 1)

#------------
# CHECK GOALS
#------------

all_shots |>
  summarise(
    shot_analysis_goals = sum(goal, na.rm = TRUE),
    official_goals = sum(official_goal, na.rm = TRUE)
  )

# Overall shooting statistics
all_shots |>
  summarise(
    shots = n(),
    goals = sum(goal, na.rm = TRUE),
    shooting_percentage = mean(goal, na.rm = TRUE)
  )


#---------------------
# ADD OFFICIAL RESULTS
#---------------------

game_results <- tribble(
  ~game_id, ~pp_score, ~opp_score, ~win_loss,
  
  "GM1",   13, 14, "L",
  "GM3",    6, 19, "L",
  "GM4",    9, 12, "L",
  "GM5",    5, 10, "L",
  "GM9",    9, 15, "L",
  "GM10",   9, 13, "L",
  "GM11",  10, 14, "L",
  "GM12",  12, 11, "W",
  "GM16",   5, 19, "L",
  "GM17",  10,  9, "W",
  "GM18",   9, 14, "L",
  "GM20",   1, 12, "L",
  "GM22",   6, 14, "L",
  "GM24",  13, 17, "L",
  "GM25",   5, 16, "L",
  "GM27",   5, 18, "L",
  "GM33",  10,  5, "W",
  "GM35",  10, 14, "L"
) |>
  mutate(
    score_diff = pp_score - opp_score
  )

# Attach game results to every shot
all_shots <- all_shots |>
  left_join(
    game_results,
    by = "game_id"
  )


#--------------
# CHECK RESULTS
#--------------

all_shots |>
  distinct(
    game_id,
    opponent,
    pp_score,
    opp_score,
    win_loss,
    score_diff
  ) |>
  mutate(
    game_number = as.numeric(
      str_remove(game_id, "GM")
    )
  ) |>
  arrange(game_number)

# Make sure every game matched 
all_shots |>
  filter(
    is.na(pp_score) |
      is.na(opp_score) |
      is.na(score_diff)
  )

#-----------------------------------
# ADD OPPONENT RANKINGS
#-----------------------------------

opponent_rankings <- tribble(
  ~opponent, ~opponent_rank,
  
  "Arizona State",            5,
  "Long Beach State",         7,
  "Harvard",                  9,
  "Princeton",               10,
  "Indiana",                 10,
  "San Diego State",         16,
  "UC San Diego",            16,
  "San Jose State",          18,
  "Wagner",                  18,
  "Marist",                  20,
  "University of Pacific", 21,
  "California Baptist University", 22,
  "CMS",                     NA
)

all_shots <- all_shots |>
  left_join(
    opponent_rankings,
    by = "opponent"
  ) |>
  mutate(
    ranking_group = case_when(
      opponent_rank <= 10 ~ "Top 10",
      opponent_rank >= 11 & opponent_rank <= 25 ~ "11-25",
      is.na(opponent_rank) ~ "Unranked",
      TRUE ~ NA_character_
    )
  )
# check 
all_shots |>
  distinct(
    opponent,
    opponent_rank,
    ranking_group
  ) |>
  arrange(opponent_rank)

#---------------
# SAVE MASTERSET
#---------------

write_csv(
  all_shots,
  "data/processed/ppwwp_shots_2026.csv"
)

saveRDS(
  all_shots,
  "data/processed/ppwwp_shots_2026.rds"
)