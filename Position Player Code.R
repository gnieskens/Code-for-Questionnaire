
library(tidyverse)

# read CSV and select necessary columns
player_raw <- read_csv("player_1_raw_data.csv") %>%
  select(
    is_ball,
    is_strike,
    is_swing,
    is_miss,
    is_foul,
    is_bunt,
    pitch_type_group,
    hit_speed,
    hit_horz_angle,
    hit_vert_angle,
    hit_distance,
    expected_strike,
    pitch_zone,
    expected_swing,
    out_probability,
    swing_decision_rv,
    game_date
  )

# Create table with exit data
exitdata <- player_raw %>%
  summarise(
    avg_hit_speed       = mean(hit_speed, na.rm = TRUE),
    p90_hit_speed       = quantile(hit_speed, 0.90, na.rm = TRUE),
    max_hit_speed       = max(hit_speed, na.rm = TRUE),
    avg_hit_vert_angle  = mean(hit_vert_angle, na.rm = TRUE),
    avg_hit_horz_angle  = mean(hit_horz_angle, na.rm = TRUE)
  )

# Find Chase %
chase_perc <- player_raw %>%
  # Filter to pitches likely out of the strike zone (some rows did not have a pitch zone)
  filter(expected_strike < 49.99) %>%
  summarise(
    chase_pct = mean(is_swing == TRUE, na.rm = TRUE)
  )

#Find IZ Whiff %
in_zone_miss <- player_raw %>%
  filter(
    expected_strike >= .50,   
    is_swing == TRUE         
  ) %>%
  summarise(
    in_zone_miss_pct = sum(is_miss == TRUE, na.rm = TRUE) /
      sum(!is.na(is_miss))
  )

#Find Hard Hit Rate
hard_hit_rate <- player_raw %>%
  filter(!is.na(hit_speed)) %>%            # only gets balls with tracked exit velo
  summarise(
    hard_hit_pct = sum(hit_speed >= 95, na.rm = TRUE) /
      sum(!is.na(hit_speed))
  )


in_zone_swing <- player_raw %>%
  filter(expected_strike > 0.50) %>%   
  summarise(
    in_zone_swing_pct = sum(is_swing == TRUE, na.rm = TRUE) /
      sum(!is.na(is_swing))
  )
