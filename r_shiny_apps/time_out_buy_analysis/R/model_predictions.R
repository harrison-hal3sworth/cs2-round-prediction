
# ============================================================
# Model Predictions
# ============================================================


# Convert app map names into model map names

get_model_map_name <- function(map_name) {
  
  map_names <- c(
    "Ancient" = "ancient",
    "Anubis" = "anubis",
    "Cache" = "cache",
    "Dust II" = "dust2",
    "Inferno" = "inferno",
    "Mirage" = "mirage",
    "Nuke" = "nuke"
  )
  
  result <- unname(map_names[map_name])
  
  if (length(result) == 0 || is.na(result)) {
    return(NULL)
  }
  
  result
}


# ============================================================
# Calculate Equipment Totals for CT and T
# ============================================================

calculate_side_equipment <- function(
    team_1_players,
    team_2_players,
    team_1_side
) {
  
  team_1_equipment <- sum(vapply(
    team_1_players,
    calculate_equipment_value,
    numeric(1)
  ))
  
  team_2_equipment <- sum(vapply(
    team_2_players,
    calculate_equipment_value,
    numeric(1)
  ))
  
  if (team_1_side == "CT") {
    
    ct_equipment <- team_1_equipment
    t_equipment <- team_2_equipment
    
  } else {
    
    ct_equipment <- team_2_equipment
    t_equipment <- team_1_equipment
  }
  
  list(
    ct_equipment = ct_equipment,
    t_equipment = t_equipment,
    team_1_equipment = team_1_equipment,
    team_2_equipment = team_2_equipment
  )
}


# ============================================================
# Predict Team 1 Win Probability
# ============================================================

predict_team_1_win <- function(
    team_1_players,
    team_2_players,
    team_1_side,
    map_name,
    team_1_points,
    team_2_points,
    logistic_model
) {
  
  model_map <- get_model_map_name(map_name)
  
  if (is.null(model_map)) {
    return(NA_real_)
  }
  
  side_name <- if (team_1_side == "CT") {
    "counter-terrorist"
  } else {
    "terrorist"
  }
  
  map_and_side <- paste(
    model_map,
    side_name,
    sep = "_"
  )
  
  # Check model training levels
  model_levels <- logistic_model$xlevels[["map_and_team_1_side"]]
  
  if (
    length(model_levels) == 0 ||
    !(map_and_side %in% model_levels)
  ) {
    return(NA_real_)
  }
  
  # Calculate equipment
  equipment <- calculate_side_equipment(
    team_1_players = team_1_players,
    team_2_players = team_2_players,
    team_1_side = team_1_side
  )
  
  # Team 1 equipment relative to Team 2 equipment
  team_1_equip_gap <- log(
    (equipment$team_1_equipment + 1) /
      (equipment$team_2_equipment + 1)
  )
  
  team_1_points_gap <- log(
    (team_1_points + 1) /
      (team_2_points + 1)
  )
  
  # Construct model data
  new_data <- data.frame(
    
    map_and_team_1_side = factor(
      map_and_side,
      levels = model_levels
    ),
    
    team_1_equip_gap = team_1_equip_gap,
    
    team_1_points_gap = team_1_points_gap
  )
  
  # Predict probability
  as.numeric(predict(
    logistic_model,
    newdata = new_data,
    type = "response"
  ))
}


# ============================================================
# Simulate Purchases for an Entire Team
# ============================================================

simulate_team_buy <- function(
    players,
    side
) {
  
  lapply(
    players,
    function(player) {
      
      simulate_player_buy(
        player = player,
        side = side
      )
      
    }
  )
}


# ============================================================
# Calculate Probabilities for Four Scenarios
# ============================================================

calculate_win_probabilities <- function(
    team_1_players,
    team_2_players,
    team_1_side,
    map_name,
    team_1_points,
    team_2_points,
    logistic_model
) {
  
  # Determine opposing side
  team_2_side <- if (team_1_side == "CT") {
    "T"
  } else {
    "CT"
  }
  
  
  # ----------------------------------------------------------
  # Scenario 1: Both Teams Save
  # ----------------------------------------------------------
  
  save_probability <- predict_team_1_win(
    team_1_players = team_1_players,
    team_2_players = team_2_players,
    team_1_side = team_1_side,
    map_name = map_name,
    team_1_points = team_1_points,
    team_2_points = team_2_points,
    logistic_model = logistic_model
  )
  
  
  # ----------------------------------------------------------
  # Scenario 2: Team 1 Saves, Team 2 Buys
  # ----------------------------------------------------------
  
  simulated_team_2 <- simulate_team_buy(
    players = team_2_players,
    side = team_2_side
  )
  
  simulated_team_2_players <- lapply(
    simulated_team_2,
    function(result) result$player
  )
  
  force_probability <- predict_team_1_win(
    team_1_players = team_1_players,
    team_2_players = simulated_team_2_players,
    team_1_side = team_1_side,
    map_name = map_name,
    team_1_points = team_1_points,
    team_2_points = team_2_points,
    logistic_model = logistic_model
  )
  
  
  # ----------------------------------------------------------
  # Scenario 3: Team 1 Buys, Team 2 Saves
  # ----------------------------------------------------------
  
  simulated_team_1 <- simulate_team_buy(
    players = team_1_players,
    side = team_1_side
  )
  
  simulated_team_1_players <- lapply(
    simulated_team_1,
    function(result) result$player
  )
  
  buy_vs_save_probability <- predict_team_1_win(
    team_1_players = simulated_team_1_players,
    team_2_players = team_2_players,
    team_1_side = team_1_side,
    map_name = map_name,
    team_1_points = team_1_points,
    team_2_points = team_2_points,
    logistic_model = logistic_model
  )
  
  
  # ----------------------------------------------------------
  # Scenario 4: Both Teams Buy
  # ----------------------------------------------------------
  
  buy_vs_buy_probability <- predict_team_1_win(
    team_1_players = simulated_team_1_players,
    team_2_players = simulated_team_2_players,
    team_1_side = team_1_side,
    map_name = map_name,
    team_1_points = team_1_points,
    team_2_points = team_2_points,
    logistic_model = logistic_model
  )
  
  
  # ----------------------------------------------------------
  # Equipment Totals
  # ----------------------------------------------------------
  
  # Both teams save
  save_equipment <- calculate_side_equipment(
    team_1_players = team_1_players,
    team_2_players = team_2_players,
    team_1_side = team_1_side
  )
  
  # Team 1 saves, Team 2 buys
  force_equipment <- calculate_side_equipment(
    team_1_players = team_1_players,
    team_2_players = simulated_team_2_players,
    team_1_side = team_1_side
  )
  
  # Team 1 buys, Team 2 saves
  buy_vs_save_equipment <- calculate_side_equipment(
    team_1_players = simulated_team_1_players,
    team_2_players = team_2_players,
    team_1_side = team_1_side
  )
  
  # Both teams buy
  buy_vs_buy_equipment <- calculate_side_equipment(
    team_1_players = simulated_team_1_players,
    team_2_players = simulated_team_2_players,
    team_1_side = team_1_side
  )
  
  
  # ----------------------------------------------------------
  # Return Results
  # ----------------------------------------------------------
  
  list(
    
    # Win probabilities
    save_probability = save_probability,
    force_probability = force_probability,
    
    buy_vs_save_probability = buy_vs_save_probability,
    buy_vs_buy_probability = buy_vs_buy_probability,
    
    
    # Equipment totals
    save_equipment = save_equipment,
    force_equipment = force_equipment,
    
    buy_vs_save_equipment = buy_vs_save_equipment,
    buy_vs_buy_equipment = buy_vs_buy_equipment,
    
    
    # Simulated purchases
    simulated_team_1 = simulated_team_1,
    simulated_team_1_players = simulated_team_1_players,
    
    simulated_team_2 = simulated_team_2,
    simulated_team_2_players = simulated_team_2_players
    
  )
}
