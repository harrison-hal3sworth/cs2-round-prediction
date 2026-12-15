library(tidyverse)
library(stringr)
library(stringi)
library(data.table)

first_round_kill <- function(rounds, kills) {
  res <- kills |>
          filter(!is.na(attacker_side), attacker_side != "") |>
          select(
              file_id,
              map_name,
              round_num,
              attacker_side,
              tick) |>
          group_by(file_id, map_name, round_num) |>
          slice_min(tick, n = 1, with_ties = FALSE) |>
          ungroup() |> 
          select(-tick) |> 
          rename(first_kill_by = attacker_side) |>
          inner_join(rounds, by = c("file_id", "map_name", "round_num"))
  
  return(res)
}

get_round_type <- function(data) {
  data |>
    mutate(
      round_type_team_1 = case_when(
        round_num %in% c(1, 13) ~ "pistol",
        team_1_purchase_cost <= 5000 ~ "eco",
        team_1_purchase_cost <= 16250 ~ "half buy",
        team_1_purchase_cost > 16250 ~ "full buy"
      ),
      round_type_team_2 = case_when(
        round_num %in% c(1, 13) ~ "pistol",
        team_2_purchase_cost <= 5000 ~ "eco",
        team_2_purchase_cost <= 16250 ~ "half buy",
        team_2_purchase_cost > 16250 ~ "full buy"
      )
    )
}

remove_overtime <- function(data) {
  output <- data |>
    filter(round_num <= 24)

  return(output)
}

get_team_names <- function(file_name) {
  
  maps <- c(
    "dust2", "mirage", "inferno", "nuke",
    "ancient", "anubis", "overpass", "train",
    "vertigo", "cache"
  )
  
  file_name <- basename(file_name)
  
  # Extract team names
  team_1_name <- sub("-vs-.*$", "", file_name)
  team_2_name <- sub("^.*-vs-", "", file_name)
  
  # Remove extension
  team_2_name <- sub("\\.dem$", "", team_2_name)
  
  # Remove map or match suffix
  if (grepl("-m[0-9]+", team_2_name)) {
    
    team_2_name <- sub("-m[0-9]+.*$", "", team_2_name)
    
  } else {
    
    map_pattern <- paste0(
      "-(",
      paste(maps, collapse = "|"),
      ")$"
    )
    
    team_2_name <- sub(map_pattern, "", team_2_name)
  }
  
  # Standardize team names
  team_1_name <- tolower(team_1_name)
  team_2_name <- tolower(team_2_name)
  
  # Correct known spelling inconsistencies
  team_1_name <- sub("^familcao$", "famalicao", team_1_name)
  team_2_name <- sub("^familcao$", "famalicao", team_2_name)
  
  return(list(
    team_1_name = team_1_name,
    team_2_name = team_2_name
  ))
}

plot_team_game_distribution <- function(sample_kills) {
  
  team_games <- sample_kills %>%
    distinct(file_name) %>%
    mutate(
      team_1 = map_chr(file_name, ~ get_team_names(.x)$team_1_name),
      team_2 = map_chr(file_name, ~ get_team_names(.x)$team_2_name)
    ) %>%
    select(team_1, team_2) %>%
    pivot_longer(
      cols = everything(),
      values_to = "team"
    ) %>%
    count(team, name = "games") %>%
    arrange(desc(games))
  
  # Plot distribution
  p <- ggplot(team_games, aes(
    x = reorder(team, games),
    y = games
  )) +
    geom_col() +
    coord_flip() +
    labs(
      title = "Distribution of Games by CS2 Team",
      x = "Team",
      y = "Number of Games"
    ) +
    theme_minimal()
  
  return(list(
    data = team_games,
    plot = p
  ))
}
 
create_player_team_matrix <- function(kills) {
  
  # Extract teams for each unique match
  matches <- kills %>%
    distinct(file_id, file_name) %>%
    mutate(
      team_1 = purrr::map_chr(file_name, ~ get_team_names(.x)$team_1_name),
      team_2 = purrr::map_chr(file_name, ~ get_team_names(.x)$team_2_name)
    )
  
  # Collect unique player appearances
  players <- kills %>%
    mutate(across(ends_with("steamid"), as.character)) %>%
    select(file_id, file_name, attacker_steamid,
           victim_steamid, assister_steamid) %>%
    pivot_longer(
      cols = -c(file_id, file_name),
      values_to = "steamid"
    ) %>%
    mutate(steamid = trimws(steamid)) %>%
    filter(
      !is.na(steamid),
      steamid != "",
      steamid != "0"
    ) %>%
    distinct(file_id, file_name, steamid)
  
  # Associate each player with both teams in each match
  player_matches <- players %>%
    inner_join(matches, by = c("file_id", "file_name")) %>%
    pivot_longer(
      cols = c(team_1, team_2),
      values_to = "team"
    ) %>%
    filter(!is.na(team), team != "") %>%
    distinct(file_id, file_name, steamid, team)
  
  # Calculate team proportions
  team_counts <- player_matches %>%
    count(steamid, team, name = "matches")
  
  player_totals <- players %>%
    count(steamid, name = "total_matches")
  
  team_proportions <- team_counts %>%
    left_join(player_totals, by = "steamid") %>%
    mutate(proportion = matches / total_matches)
  
  # Classify players and record why
  player_classification <- team_proportions %>%
    group_by(steamid) %>%
    summarise(
      total_matches = first(total_matches),
      best_proportion = max(proportion),
      n_top_teams = sum(proportion == max(proportion)),
      
      team_name = {
        exact_ones <- team[proportion == 1]
        best_teams <- team[proportion == max(proportion)]
        
        if (length(exact_ones) == 1) {
          exact_ones
        } else if (length(exact_ones) > 1) {
          "not enough games"
        } else if (length(best_teams) == 1) {
          best_teams
        } else {
          "not enough games"
        }
      },
      
      classification_reason = {
        exact_ones <- team[proportion == 1]
        best_teams <- team[proportion == max(proportion)]
        
        if (length(exact_ones) == 1) {
          "One team appears in every match"
        } else if (length(exact_ones) > 1) {
          "Multiple teams appear in every match"
        } else if (length(best_teams) == 1) {
          "Unique highest proportion"
        } else {
          "Tie for highest proportion"
        }
      },
      
      .groups = "drop"
    )
  
  # Create wide team-proportion matrix
  team_matrix <- team_proportions %>%
    select(steamid, team, proportion) %>%
    pivot_wider(
      names_from = team,
      values_from = proportion,
      values_fill = 0
    )
  
  # Add classification information
  team_matrix %>%
    left_join(player_classification, by = "steamid")
}

identify_team_1_side <- function(sample_kills) {
  
  # Infer player teams
  player_teams <- create_player_team_matrix(sample_kills) %>%
    select(steamid, team_name) %>%
    filter(
      !is.na(team_name),
      team_name != "not enough games"
    )
  
  # Extract player-side observations
  player_sides <- sample_kills %>%
    mutate(across(ends_with("steamid"), as.character)) %>%
    select(
      file_id,
      file_name,
      round_num,
      attacker_steamid, attacker_side,
      victim_steamid, victim_side,
      assister_steamid, assister_side
    ) %>%
    pivot_longer(
      cols = -c(file_id, file_name, round_num),
      names_to = c("player_type", ".value"),
      names_pattern = "(attacker|victim|assister)_(steamid|side)"
    ) %>%
    filter(
      !is.na(steamid),
      steamid != "",
      steamid != "0",
      !is.na(side)
    ) %>%
    left_join(player_teams, by = "steamid") %>%
    filter(!is.na(team_name))
  
  # Identify each team's starting side using rounds 1-12
  starting_sides <- player_sides %>%
    filter(round_num <= 12) %>%
    count(file_id, file_name, team_name, side,
          name = "observations") %>%
    group_by(file_id, file_name, team_name) %>%
    slice_max(observations, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(file_id, file_name, team_name, starting_side = side)
  
  # Extract team names from filenames
  matches <- sample_kills %>%
    distinct(file_id, file_name) %>%
    mutate(
      team_1 = purrr::map_chr(
        file_name, ~ get_team_names(.x)$team_1_name
      ),
      team_2 = purrr::map_chr(
        file_name, ~ get_team_names(.x)$team_2_name
      )
    )
  
  # Determine Team 1's starting side
  team_1_starting_side <- matches %>%
    left_join(
      starting_sides,
      by = c("file_id", "file_name", "team_1" = "team_name")
    ) %>%
    select(file_id, file_name,
           team_1_starting_side = starting_side)
  
  sample_kills %>%
    left_join(matches, by = c("file_id", "file_name")) %>%
    left_join(
      team_1_starting_side,
      by = c("file_id", "file_name")
    ) %>%
    mutate(
      team_1_side = case_when(
        is.na(team_1_starting_side) ~ NA_character_,
        round_num <= 12 ~ tolower(team_1_starting_side),
        round_num >= 13 &
          tolower(team_1_starting_side) == "terrorist" ~
          "counter-terrorist",
        round_num >= 13 &
          tolower(team_1_starting_side) == "counter-terrorist" ~
          "terrorist"
      )
    ) %>%
    select(-team_1_starting_side)
}

remove_incomplete_round_sequences <- function(data) {
  complete_matches <- data |>
    group_by(file_id, file_name) |>
    summarise(
      first_round = min(round_num, na.rm = TRUE),
      has_gap = any(diff(sort(unique(round_num))) > 1),
      .groups = "drop"
    ) |>
    filter(first_round == 1, !has_gap) |>
    select(file_id, file_name)
  
  data |>
    semi_join(
      complete_matches,
      by = c("file_id", "file_name")
    )
}

add_previous_round_winner <- function(data) {
  
  previous_rounds <- data |>
    select(
      file_id, file_name, map_name,
      round_num,
      team_1_win
    ) |>
    mutate(round_num = round_num + 1) |>
    rename(team_1_won_previous = team_1_win)
  
  data |>
    left_join(
      previous_rounds,
      by = c("file_id", "file_name", "map_name", "round_num")
    ) |>
    mutate(
      team_1_won_previous = if_else(
        round_num %in% c(1, 13),
        NA,
        team_1_won_previous
      )
    )
}

clean_data <- function(
    rounds, 
    kills, 
    rankings,
    log_scale_equip_gap = FALSE,
    log_scale_skill_gap = FALSE,
    include_pistol = TRUE,
    split = TRUE,
    seed = 0318
    ) {
  
  # Remove incomplete games
  incomplete_files <- rounds |>
    filter(!str_ends(file_name, "incomplete.dem")) |>
    pull(file_name) |>
    unique()
  
  # If a round number appears more than once in a particular file, remove
  bad_rounds <- rounds |> count(file_name, round_num, file_id) |> filter(n == 2)
  
  rounds <- rounds |> anti_join(bad_rounds, by = c("file_name", "file_id"))
  
  rounds <- rounds |>
    filter(!str_starts(file_name, "incomplete.dem"))
  
  kills <- kills |>
    filter(!str_starts(file_name, "incomplete.dem"))
  
  # Fix map names
  maps <- c(
    "dust2", "mirage", "inferno", "nuke",
    "ancient", "anubis", "overpass", "train",
    "vertigo", "cache"
  )
  
  rounds <- rounds |>
    mutate(
      map_name = case_when(
        map_name %in% maps ~ map_name,
        str_detect(map_name, str_c(maps, collapse = "|")) ~
          str_extract(map_name, str_c(maps, collapse = "|")),
        TRUE ~ map_name
      )
    )
  
  # Other manual fixes for map names
  rounds <- rounds |>
    mutate(
      map_name = recode(
        map_name,
        "dust" = "dust2",
        "dus2" = "dust2",
        "dust-p1" = "dust2"
      )
    )
  
  # Identify team names independently of kill events
  matches <- rounds |>
    distinct(file_id, file_name) |>
    mutate(
      team_1 = map_chr(file_name, ~ get_team_names(.x)$team_1_name),
      team_2 = map_chr(file_name, ~ get_team_names(.x)$team_2_name)
    )
  
  # Identify Team 1's side using available kill events
  team_sides <- identify_team_1_side(kills) |>
    select(file_id, file_name, round_num, team_1_side) |>
    distinct()
  
  # Join team names and sides onto round data
  rounds <- rounds |>
    left_join(matches, by = c("file_id", "file_name")) |>
    left_join(
      team_sides,
      by = c("file_id", "file_name", "round_num")
    )
  
  # Extract team points
  rounds <- get_historical_team_points(rounds, rankings)
  
  # If a team has no ranking or HLTV score of 0, don't include
  rounds <- rounds |> 
    mutate(
      team_1_points = if_else(is.na(team_1_points), 0, team_1_points),
      team_2_points = if_else(is.na(team_2_points), 0, team_2_points)
    )
  
  # Don't include overtime games
  rounds <- remove_overtime(rounds)
  
  # ct_purchase_cost and t_purchase_cost being NA means no one on the team bought new equip
  rounds <- rounds |>
    mutate(
      ct_purchase_cost = if_else(is.na(ct_purchase_cost), 0, ct_purchase_cost),
      t_purchase_cost = if_else(is.na(t_purchase_cost), 0, t_purchase_cost),
      purchase_cost_gap_ct = ct_purchase_cost - t_purchase_cost
    )
  
  
  # If a match has a round that's missing t_equip, ct_equip then remove
  # If a match has a round that's missing team 1 side, remove
  bad_matches <- rounds |>
    group_by(file_id, file_name) |>
    summarise(
      na_equip = sum(is.na(equip_gap_ct)),
      na_team_side = sum(is.na(team_1_side)),
      .groups = "drop"
    ) |>
    filter(na_equip > 0 | na_team_side > 0) |>
    select(file_id, file_name)
  
  rounds <- rounds |>
    anti_join(bad_matches, by = c("file_id", "file_name"))
  
  # Calculate log diff equip
  rounds <- rounds |>
    mutate(log_diff_equip_gap_ct = log((ct_equip + 1) / (t_equip + 1)))
  
  
  # Create team-relative economy variables
  rounds <- rounds |>
    mutate(
      team_1_starting_cash = if_else(
        team_1_side == "counter-terrorist",
        ct_starting_cash, t_starting_cash
      ),
      team_2_starting_cash = if_else(
        team_1_side == "counter-terrorist",
        t_starting_cash, ct_starting_cash
      ),
      team_1_carried_equip = if_else(
        team_1_side == "counter-terrorist",
        ct_carried_equip, t_carried_equip
      ),
      team_2_carried_equip = if_else(
        team_1_side == "counter-terrorist",
        t_carried_equip, ct_carried_equip
      ),
      team_1_purchase_cost = if_else(
        team_1_side == "counter-terrorist",
        ct_purchase_cost, t_purchase_cost
      ),
      team_2_purchase_cost = if_else(
        team_1_side == "counter-terrorist",
        t_purchase_cost, ct_purchase_cost
      ),
      team_1_equip = if_else(
        team_1_side == "counter-terrorist",
        ct_equip, t_equip
      ),
      team_2_equip = if_else(
        team_1_side == "counter-terrorist",
        t_equip, ct_equip
      )
    )
  
  # Find round type for each team
  rounds <- get_round_type(rounds)
  
  
  # Denote whether team_1 wins or loses
  # Denote team_1 equip gap (standard and log)
  
  rounds <- rounds |> 
    mutate(
      team_1_win = if_else(winner == team_1_side, TRUE, FALSE),
      team_1_equip_gap = if_else(team_1_side == "counter-terrorist", equip_gap_ct, -equip_gap_ct),
      team_1_log_diff_equip_gap = if_else(team_1_side == "counter-terrorist", log_diff_equip_gap_ct, -log_diff_equip_gap_ct)
    )
  
  

  # Add whether team 1 won previous round (momentum)
  rounds <- add_previous_round_winner(rounds) |>
    remove_incomplete_round_sequences()
  
  # Use diff/log diff
  
  if (log_scale_equip_gap) {
    rounds$team_1_equip_gap <- rounds$team_1_log_diff_equip_gap
  }
  
  if (log_scale_skill_gap) {
    rounds$team_1_points_gap <- log((rounds$team_1_points + 1) / (rounds$team_2_points + 1))
  } else {
    rounds$team_1_points_gap <- rounds$team_1_points - rounds$team_2_points
  }
  
  # Create map_and_team_1_side variable with dust2_counterterrorist as reference
  rounds <- rounds |>
    mutate(
      map_and_team_1_side = interaction(map_name, team_1_side, sep = "_"),
      map_and_team_1_side = relevel(map_and_team_1_side, ref = "dust2_counter-terrorist")
    )

  # Select columns
  rounds <- rounds |>
    select(
      file_id,
      file_name,
      map_name,
      team_1_side,
      map_and_team_1_side,
      team_1,
      team_2,
      team_1_points,
      team_2_points,
      team_1_points_gap,
      round_num,
      round_type_team_1,
      round_type_team_2,
      team_1_win,
      team_1_won_previous,
      winner,
      reason,
      planted,
      team_1_starting_cash,
      team_2_starting_cash,
      team_1_carried_equip,
      team_2_carried_equip,
      team_1_purchase_cost,
      team_2_purchase_cost,
      team_1_equip,
      team_2_equip,
      team_1_equip_gap
    )
  
  # Remove pistol rounds that do not have starting cash of 4000 for each team
  bad_rounds <- rounds |>
    filter(
      round_type_team_1 == "pistol",
      team_1_starting_cash != 4000 | team_2_starting_cash != 4000
    ) |>
    distinct(file_id, file_name)
  
  rounds <- rounds |>
    anti_join(bad_rounds, by = c("file_id", "file_name"))
  
  # Split the data
  
  if (split) {
    rounds <- train_validate_test_split(data = rounds, seed = seed)
    
    # Remove pistol rounds from training only
    if (!include_pistol) {
      rounds$train_data <- rounds$train_data |>
        filter(round_type_team_1 != "pistol")
    }
    
    return(rounds)
  }
    
  if (!include_pistol) {
    rounds <- rounds |>
      filter(round_type_team_1 != "pistol")
  }
  
  # Select columns
  rounds <- rounds |>
    select(
      file_id,
      file_name,
      map_name,
      team_1_side,
      map_and_team_1_side,
      team_1,
      team_2,
      team_1_points,
      team_2_points,
      team_1_points_gap,
      round_num,
      round_type_team_1,
      round_type_team_2,
      team_1_win,
      team_1_won_previous,
      winner,
      reason,
      planted,
      team_1_starting_cash,
      team_2_starting_cash,
      team_1_carried_equip,
      team_2_carried_equip,
      team_1_purchase_cost,
      team_2_purchase_cost,
      team_1_equip,
      team_2_equip,
      team_1_equip_gap
    ) 

  
  return(rounds)
}

get_historical_team_points <- function(rounds, historical_points) {
  # Prepare historical points data
  points <- historical_points %>%
    transmute(
      date = as.Date(date),
      team = str_to_lower(
        stri_trans_general(str_trim(team), "Latin-ASCII")
      ) %>%
        str_replace_all("\\s+", "-"),
      points
    ) %>%
    distinct(date, team, .keep_all = TRUE)
  
  # Prepare round data
  result <- rounds %>%
    mutate(
      date = as.Date(date),
      team_1 = str_to_lower(
        stri_trans_general(str_trim(team_1), "Latin-ASCII")
      ) %>%
        str_replace_all("\\s+", "-"),
      team_2 = str_to_lower(
        stri_trans_general(str_trim(team_2), "Latin-ASCII")
      ) %>%
        str_replace_all("\\s+", "-"),
      row_id = row_number()
    )
  
  # Create lookup tables
  team_1_lookup <- result %>%
    select(row_id, date, team = team_1) %>%
    as.data.table()
  
  team_2_lookup <- result %>%
    select(row_id, date, team = team_2) %>%
    as.data.table()
  
  # Prepare historical data for rolling joins
  points_dt <- as.data.table(points)
  setkey(points_dt, team, date)
  
  # Retrieve latest available ratings
  team_1_points <- points_dt[
    team_1_lookup,
    on = .(team, date),
    roll = Inf,
    x.points
  ]
  
  team_2_points <- points_dt[
    team_2_lookup,
    on = .(team, date),
    roll = Inf,
    x.points
  ]
  
  # Return results
  result |>
    mutate(
      team_1_points = team_1_points,
      team_2_points = team_2_points
    ) |>
    select(-row_id)
  
}

plot_equipment_by_first_winner <- function(sample_rounds, first_winner) {
  
  first_round_results <- sample_rounds |>
    filter(round_num == 1) |>
    group_by(file_id, file_name, map_name) |>
    summarise(
      first_round_winner = first(winner),
      .groups = "drop"
    )
  
  plot_data <- sample_rounds |>
    inner_join(
      first_round_results,
      by = c("file_id", "file_name", "map_name")
    ) |>
    filter(
      first_round_winner == first_winner,
      round_num >= 1,
      round_num <= 12
    ) |>
    pivot_longer(
      cols = c(ct_equip, t_equip),
      names_to = "side",
      values_to = "cash"
    )
  
  mean_data <- plot_data |>
    group_by(round_num, side) |>
    summarise(
      n = sum(!is.na(cash)),
      mean_cash = mean(cash, na.rm = TRUE),
      sd_cash = sd(cash, na.rm = TRUE),
      se = sd_cash / sqrt(n),
      t_critical = qt(0.975, df = n - 1),
      lower = mean_cash - t_critical * se,
      upper = mean_cash + t_critical * se,
      .groups = "drop"
    )
  
  g <- ggplot() +
    geom_line(
      data = plot_data,
      aes(
        x = round_num,
        y = cash,
        color = side,
        group = interaction(file_id, map_name, side)
      ),
      alpha = 0.10,
      linewidth = 0.4
    ) +
    geom_errorbar(
      data = mean_data,
      aes(
        x = round_num,
        ymin = lower,
        ymax = upper,
        color = side
      ),
      width = 0.15,
      linewidth = 0.8
    ) +
    geom_line(
      data = mean_data,
      aes(x = round_num, y = mean_cash, color = side),
      linewidth = 1.4
    ) +
    geom_point(
      data = mean_data,
      aes(x = round_num, y = mean_cash, color = side),
      size = 2
    ) +
    scale_color_manual(
      values = c(ct_equip = "blue", t_equip = "red"),
      labels = c(ct_equip = "CT", t_equip = "T"),
      name = "Side"
    ) +
    scale_x_continuous(breaks = 1:12) +
    scale_y_continuous(labels = scales::label_dollar()) +
    labs(
      title = paste(
        "Equipment Value When",
        ifelse(first_winner == "counter-terrorist", "CT", "T"),
        "Wins Round 1"
      ),
      subtitle = "Individual matches in faint lines; bold lines show means with 95% confidence intervals",
      x = "Round",
      y = "Mean Team Equipment Value ($)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "top"
    )
  
  return(g)
}


train_validate_test_split <- function(data, seed = 0318) {
  set.seed(seed)
  
  maps <- data |>
    distinct(file_name)
  
  # 60% train
  train_size <- round(nrow(maps) * 0.6)
  
  train_maps <- maps |>
    slice_sample(n = train_size)
  
  maps <- maps |>
    anti_join(train_maps, by = "file_name")
  
  # 20% validate
  validate_size <- round(nrow(maps) * 0.5)
  
  validate_maps <- maps |>
    slice_sample(n = validate_size)
  
  # 20% test
  test_maps <- maps |>
    anti_join(validate_maps, by = "file_name")
  
  train_data <- data |>
    semi_join(train_maps, by = "file_name")
  
  validate_data <- data |>
    semi_join(validate_maps, by = "file_name")
  
  test_data <- data |>
    semi_join(test_maps, by = "file_name")
  
  return(
    list(
      train_data = train_data,
      validate_data = validate_data,
      test_data = test_data
    )
  )
}
