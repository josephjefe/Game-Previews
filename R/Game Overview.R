# library(tidyverse)
# library(nflverse)
# library(gt)
# library(gtExtras)

# Data-----

# f_year <- get_current_season()
# f_week <- get_current_week()
# f_team <- "KC"
#
# f_sched <- load_f_schedules(seasons = f_year)

overview_function <- function(
  f_sched = sched,
  f_year = get_current_season(),
  f_week = get_current_week(),
  f_team = "KC"
) {
  game_selected <- filter(
    f_sched,
    week == f_week,
    home_team == f_team | away_team == f_team
  )

  game_id_selected <- game_selected$game_id[1]

  game_data <- f_sched |>
    mutate(
      calc_home = if_else(
        home_moneyline < away_moneyline,
        abs(home_moneyline),
        100
      )
    ) |>
    mutate(
      calc_away = if_else(
        away_moneyline < home_moneyline,
        abs(away_moneyline),
        100
      )
    ) |>
    mutate(vig_home = calc_home / (abs(home_moneyline) + 100)) |>
    mutate(vig_away = calc_away / (abs(away_moneyline) + 100)) |>
    mutate(home_wp = vig_home / (vig_home + vig_away)) |>
    mutate(away_wp = vig_away / (vig_home + vig_away)) |>
    select(
      game_id,
      home_team,
      away_team,
      home_wp,
      away_wp,
      home_rest,
      away_rest
    ) |>
    clean_homeaway() |>
    arrange(desc(location)) |>
    select(game_id, team, location, wp = team_wp, rest = team_rest)

  pbp_raw <- load_pbp(seasons = f_year) |>
    filter(week <= f_week)

  drive_stats <-
    pbp_raw |>
    filter(
      !is.na(posteam),
      !is.na(drive_play_count),
      !play_type %in% c("kickoff", "punt")
    ) |>
    summarize(
      fixed_drive_result = first(fixed_drive_result),
      drive_play_count = max(drive_play_count),
      series_result = last(series_result),
      drive_inside20 = first(drive_inside20),
      .by = c(game_id, fixed_drive, posteam)
    ) |>
    mutate(
      kneel_down_drive = if_else(
        fixed_drive_result == "End of half" &
          series_result == "QB kneel" &
          drive_play_count <= 3,
        1,
        0,
        missing = 0
      )
    ) |>
    filter(kneel_down_drive != 1) |>
    summarize(
      redzone_attempts = sum(drive_inside20, na.rm = TRUE),
      redzone_conversions = sum(
        fixed_drive_result == "Touchdown" & drive_inside20 == 1,
        na.rm = TRUE
      ),
      .by = posteam
    ) |>
    mutate(redzone_td_rate = redzone_conversions / redzone_attempts) |>
    select(
      team = posteam,
      redzone_attempts,
      redzone_conversions,
      redzone_td_rate
    )

  schedule <- f_sched |>
    filter(!is.na(result), week <= f_week)

  standings_calculation <- nflseedR::nfl_standings(
    schedule,
    ranks = "CONF",
    tiebreaker_depth = "POINTS"
  )

  standings <- standings_calculation |>
    mutate(
      record = if_else(
        ties == 0,
        paste0(true_wins, "-", losses),
        paste0(true_wins, "-", losses, "-", ties)
      )
    ) |>
    mutate(ppg = pf / games) |>
    select(
      season,
      team,
      record,
      team_points = pf,
      opp_points = pa,
      point_diff = pd,
      ppg
    )

  team_calculations <- calculate_stats(
    seasons = f_year,
    summary_level = "season",
    stat_type = "team",
    pbp = pbp_raw
  ) |>
    mutate(
      turnovers_lost = passing_interceptions + fumbles_lost_total,
      turnovers_gained = def_interceptions + fumble_recovery_opp,
      net_turnovers = turnovers_gained - turnovers_lost,
      penalties_per_game = penalties / games
    )

  nfl_data <- team_calculations |>
    left_join(standings, by = c("team")) |>
    left_join(drive_stats, by = c("team")) |>
    select(
      team_abbr = team,
      games,
      record,
      team_points,
      opp_points,
      turnovers_lost,
      turnovers_gained,
      redzone_attempts,
      redzone_conversions,
      penalties,
      ppg,
      point_diff,
      net_turnovers,
      redzone_td_rate,
      penalties_per_game
    )

  nfl_data_table <- game_data |>
    filter(game_id == game_id_selected) |>
    left_join(nfl_data, by = c("team" = "team_abbr")) |>
    mutate(wp = wp * 100) |>
    mutate(ppg = ppg) |>
    mutate(redzone_td_rate = redzone_td_rate * 100) |>
    mutate(
      location = case_when(
        game_selected$location[1] == "Neutral" ~ "Neutral",
        location == "home" ~ "Home",
        location == "away" ~ "Away",
        location == "neutral" ~ "Neutral",
        TRUE ~ location
      )
    ) |>
    select(
      team,
      record,
      location,
      rest,
      wp,
      ppg,
      point_diff,
      net_turnovers,
      redzone_td_rate,
      penalties_per_game
    )

  # Table-----
  hulk_pal <- c(
    "#762a83",
    "#af8dc3",
    "#e7d4e8",
    "#f7f7f7",
    "#d9f0d3",
    "#7fbf7b",
    "#1b7837"
  )

  (overview_tab <-
    gt(nfl_data_table) |>
    gt_theme_538() |>
    sub_missing(missing_text = "") |>
    gt_nfl_logos("team") |>
    cols_label(
      team = "",
      record = "W-L",
      location = "loc",
      rest = html("Rest<br>Days"),
      wp = html("win<br>probability"),
      ppg = html("Points<br>Per Game"),
      point_diff = html("point<br>differential"),
      net_turnovers = html("net<br>turnovers"),
      redzone_td_rate = html("Red Zone<br>TD Rate"),
      penalties_per_game = html("penalties<br>per game")
    ) |>
    gtExtras::gt_color_box(
      columns = wp,
      domain = range(
        (min(game_data$wp, na.rm = TRUE) * 100) - 0.1,
        (max(game_data$wp, na.rm = TRUE) * 100) + 0.1
      ),
      accuracy = 0.1,
      suffix = "%"
    ) |>
    gtExtras::gt_color_box(
      columns = ppg,
      domain = range(
        (min(nfl_data$ppg, na.rm = TRUE) - 0.1),
        (max(nfl_data$ppg, na.rm = TRUE) + 0.1)
      ),
      accuracy = 0.1
    ) |>
    gtExtras::gt_color_box(
      columns = point_diff,
      domain = range(
        min(nfl_data$point_diff, na.rm = TRUE),
        max(nfl_data$point_diff, na.rm = TRUE)
      ),
      style_positive = "plus",
      style_negative = "minus"
    ) |>
    gtExtras::gt_color_box(
      columns = net_turnovers,
      domain = range(
        min(nfl_data$net_turnovers, na.rm = TRUE),
        max(nfl_data$net_turnovers, na.rm = TRUE)
      ),
      style_positive = "plus",
      style_negative = "minus"
    ) |>
    gtExtras::gt_color_box(
      columns = redzone_td_rate,
      domain = range(
        (min(nfl_data$redzone_td_rate, na.rm = TRUE) * 100) - 0.1,
        (max(nfl_data$redzone_td_rate, na.rm = TRUE) * 100) + 0.1
      ),
      accuracy = 0.1,
      suffix = "%"
    ) |>
    gtExtras::gt_color_box(
      columns = penalties_per_game,
      domain = range(
        (min(nfl_data$penalties_per_game, na.rm = TRUE) - 0.1),
        (max(nfl_data$penalties_per_game, na.rm = TRUE)) + 0.1
      ),
      accuracy = 0.1,
      palette = rev(hulk_pal)
    ) |>
    fmt_number(columns = penalties_per_game, decimals = 1) |>
    # Column Label format
    tab_style(
      style = cell_text(
        align = "center",
        weight = "bold",
        font = google_font("Barlow Condensed"),
        size = px(18)
      ),
      locations = cells_column_labels(everything())
    ) |>
    tab_style(
      style = cell_text(
        weight = "bold",
        font = google_font("Barlow Condensed"),
        size = px(18)
      ),
      locations = cells_body(everything())
    ) |>
    tab_style(
      style = cell_text(align = "center"),
      locations = cells_body(columns = "record")
    ))

  gtsave(
    overview_tab,
    path = "./images",
    filename = paste0("Overview.png"),
    expand = c(5, 10, 5, 10)
  )
}

