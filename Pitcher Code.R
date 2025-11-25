library(readr)
library(dplyr)
library(ggplot2)

#Load the File in
pitcher_raw <- read_csv("pitcher_1_raw_data.csv") %>%
  select(
    pitch_type,
    is_ball,
    is_strike,
    is_swing,
    is_miss,
    is_foul,
    spin_rate,
    horz_approach_angle,
    vert_approach_angle,
    expected_strike,
    armslot,
    horz_break,
    vert_break_induced,
    rel_height,
    extension,
    rel_speed,
    pitch_zone
  )


# Movement Plot
movement_data <- pitcher_raw %>%
  drop_na(horz_break, vert_break_induced)

ggplot(movement_data, aes(
  x = horz_break,
  y = vert_break_induced,
  color = pitch_type
)) +
  geom_point(size = 4, alpha = 0.85) +
  labs(
    title = "Pitch Movement",
    x = "Horizontal Break (in)",
    y = "Induced Vertical Break (in)",
    color = "Pitch Type"
  ) +
  coord_fixed(ratio = 1, xlim = c(-25, 25), ylim = c(-25, 25)) +
  scale_x_continuous(breaks = seq(-25, 25, by = 5)) +
  scale_y_continuous(breaks = seq(-25, 25, by = 5)) +
  geom_hline(yintercept = 0, color = "gray70", linewidth = 0.5) +
  geom_vline(xintercept = 0, color = "gray70", linewidth = 0.5) +
  theme_minimal() +
  theme(
    text = element_text(color = "black"),
    axis.text = element_text(color = "black"),
    legend.background = element_rect(fill = "white", color = NA),
    panel.grid.major = element_line(color = "gray85", linewidth = 0.3),
    panel.grid.minor = element_blank()
  )

#Average Movement Table
movement_stats <- pitcher_raw %>%
  group_by(pitch_type) %>%
  summarise(
    PitchCount = n(),
    AvgVelo = round(mean(rel_speed, na.rm=TRUE), 1),
    AvgSpinRate = round(mean(spin_rate, na.rm = TRUE), 0),
    AvgIVB = round(mean(vert_break_induced, na.rm = TRUE), 1),
    AvgHB = round(mean(horz_break, na.rm = TRUE), 1),
    AvgHAA = round(mean(horz_approach_angle, na.rm = TRUE), 1),
    AvgVAA = round(mean(vert_approach_angle, na.rm = TRUE), 1),
    AvgExtension = round(mean(extension, na.rm = TRUE), 1),
    AvgReleaseHeight = round(mean(rel_height, na.rm = TRUE), 1),
    AvgArmSlot = round(mean(armslot, na.rm = TRUE), 1)
  )

# Finding Performance Metrics 

# Filter to all pitches most likely out of the zone
o_zone <- pitcher_raw %>%
  filter(expected_strike < 50)

# Calculate chase rate overall
chase_rate <- o_zone %>%
  summarise(
    total_o_zone = n(),
    chase_swings = sum(is_swing == TRUE, na.rm = TRUE),
    chase_rate = chase_swings / total_o_zone
  )

#Chase rate by pitch type
chase_rate_by_pitch <- o_zone %>%
  filter(expected_strike < 50) %>%
  group_by(pitch_type) %>%
  summarise(
    total_o_zone = n(),
    chase_swings = sum(is_swing == TRUE, na.rm = TRUE),
    chase_rate = chase_swings / total_o_zone
  )

#Whiff Rate
overall_whiff <- pitcher_raw %>%
  summarise(
    total_swings = sum(is_swing == TRUE, na.rm = TRUE),
    total_misses = sum(is_miss == TRUE, na.rm = TRUE),
    overall_whiff_rate = total_misses / total_swings
  )
#In Zone Whiff
iz_whiff_by_pitch <- pitcher_raw %>%
  filter(expected_strike >= .50) %>%     
  group_by(pitch_type) %>%
  summarise(
    iz_swings = sum(is_swing == TRUE, na.rm = TRUE),
    iz_misses = sum(is_miss == TRUE, na.rm = TRUE),
    iz_whiff_rate = iz_misses / iz_swings
  )

#Zone Percentage
zone_pct_by_pitch <- pitcher_raw %>%
  group_by(pitch_type) %>%
  summarise(
    total_pitches = n(),
    in_zone = sum(expected_strike >= .50, na.rm = TRUE),
    zone_percentage = in_zone / total_pitches
  )




