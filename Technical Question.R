library(readr)
library(dplyr)
library(ggplot2)

#Load the File in
pitchdata <- read_csv("pitch_data.csv") 
scoutdata <- read_csv("scouting_reports.csv")

#Clean up pitch data to match scouting pitch groups
pitchdata <- pitchdata %>%
  mutate(
    pitch_group = case_when(
      pitch_type %in% c("4FB", "2FB") ~ "FB",
      pitch_type %in% c("SL", "CB", "SW")  ~ "BB",
      TRUE ~ "Other"
    )
  )
pitchdata_clean <- pitchdata %>%
  filter(pitch_group != "Other")

# Make sure any pitcher_ids not in both columns are filtered out
pitchdata_clean <- pitchdata_clean %>%
  semi_join(scoutdata, by = "pitcher_id")


scout_summary <- scoutdata_clean %>%
  group_by(pitcher_id, pitch_group) %>%
  summarise(
    scout_spin = mean(spin_rate, na.rm = TRUE),
    n_scout = n(),
    .groups = "drop"
  )

#Find the Average spin for each pitcher regardless of scout
scout_avg <- scoutdata %>%
  group_by(pitcher_id) %>%
  summarise(
    fb_spin = mean(fb_spin, na.rm = TRUE),
    bb_spin = mean(bb_spin, na.rm = TRUE),
    .groups = "drop"
  )

#Find the average spin for each pitcher with tracking system
pitch_avg <- pitchdata_clean %>%
  group_by(pitcher_id, pitch_group) %>%
  summarise(
    avg_spin = mean(spin_rate, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = pitch_group,
    values_from = avg_spin,
    names_prefix = "track_"
  )

#Join together and delete rows with no data for one set
combined_spin <- pitch_avg %>%
  full_join(scout_avg, by = "pitcher_id")

#Filter out rows with no data for track set
combined_spin <- combined_spin %>%
  filter(!(is.na(track_FB) & is.na(track_BB)))

#Get differences for each pitcher and pitch group
# Positive is trackman gets higher spin 
combined_spin <- combined_spin %>%
  mutate(
    BB_Difference = track_BB - bb_spin,
    FB_Difference = track_FB - fb_spin
  )


# Find the average difference for each pitch type
avg_BB_diff <- mean(combined_spin$BB_Difference, na.rm = TRUE)
avg_FB_diff <- mean(combined_spin$FB_Difference, na.rm = TRUE)

###### Part 2 : Individual Scouts

#Join pitch tracking data per pitcher with the scouting table and filter out NAs
scout_with_track <- scoutdata %>%
  left_join(pitch_avg, by = "pitcher_id")

scout_with_track <- scout_with_track %>%
  filter(!(is.na(track_FB) & is.na(track_BB)))

# Create columns to show differences again, this time by each scout
scout_with_track <- scout_with_track %>%
  mutate(
    BB_Difference = track_BB - bb_spin,
    FB_Difference = track_FB - fb_spin
  )

#Group by Scouts and find average difference on the scout level
# Summarize average offset per scout
scout_summary <- scout_with_track %>%
  group_by(scout_id) %>%
  summarise(
    avg_BB_diff = mean(BB_Difference, na.rm = TRUE),
    avg_FB_diff = mean(FB_Difference, na.rm = TRUE),
    n_reports = n(),   
    .groups = "drop"
  )




