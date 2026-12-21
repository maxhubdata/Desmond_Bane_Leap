library(tidyverse)
library(hoopR)

box_scores <- load_nba_player_box(seasons = 2002:2027) |> filter(season_type==2)

bane_box_scores <- box_scores |>
  filter(athlete_id == 4066320, season_type==2) |> 
  arrange(desc(season_type))

league_averages <- box_scores |>
  group_by(season) |>
  summarise(
    league_ts_pct = sum(points, na.rm = TRUE) /
      (2 * (sum(field_goals_attempted, na.rm = TRUE) + 0.44 * sum(free_throws_attempted, na.rm = TRUE)))
  )

make_stats <- function(d) {
  d |> summarise(
    games  = n(),
    mpg    = round(mean(minutes, na.rm = TRUE), 2),
    ppg    = round(mean(points, na.rm = TRUE), 2),
    rpg    = round(mean(rebounds, na.rm = TRUE), 2),
    orpg   = round(mean(offensive_rebounds, na.rm = TRUE), 2),
    drpg   = round(mean(defensive_rebounds, na.rm = TRUE), 2),
    apg    = round(mean(assists, na.rm = TRUE), 2),
    fg_pct = round(sum(field_goals_made, na.rm = TRUE) / sum(field_goals_attempted, na.rm = TRUE), 2),
    ts_pct = sum(points, na.rm = TRUE) / (2 * (sum(field_goals_attempted, na.rm = TRUE) + 0.44 * sum(free_throws_attempted, na.rm = TRUE))),
    `3pa` = round(mean(three_point_field_goals_attempted, na.rm = TRUE), 2),
    `3p_pct` = round(sum(three_point_field_goals_made, na.rm = TRUE) / sum(three_point_field_goals_attempted, na.rm = TRUE), 2),
    `2pa` = round(mean(field_goals_attempted - three_point_field_goals_attempted, na.rm = TRUE), 2),
    `2p_pct` = round(sum(field_goals_made -  three_point_field_goals_made, na.rm = TRUE) / sum(field_goals_attempted-three_point_field_goals_attempted, na.rm = TRUE), 2),
    fta = round(mean(free_throws_attempted, na.rm = TRUE), 2),
    `ft%` = round(sum(free_throws_made, na.rm = TRUE) / sum(free_throws_attempted, na.rm = TRUE), 2),
    bpg = round(mean(blocks, na.rm = TRUE), 2),
    spg = round(mean(steals, na.rm = TRUE), 2),
    tpg = round(mean(turnovers, na.rm = TRUE), 2),
    fpg = round(mean(fouls, na.rm = TRUE), 2)
    ) |> left_join(league_averages, by = "season") |> 
    mutate(
      ts_plus = round(100 * (ts_pct / league_ts_pct),2)
    )
    
}

bane_by_season <- bane_box_scores |>
  group_by(season) |>
  make_stats()
