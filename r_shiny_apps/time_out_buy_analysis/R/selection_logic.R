# ============================================================
# Selection Logic
# ============================================================


# Retrieve equipment information

get_equipment <- function(id) {
  
  catalog <- equipment_catalog()
  
  result <- catalog[catalog$id == id, ]
  
  if (nrow(result) == 0) {
    return(NULL)
  }
  
  result
}


# ============================================================
# Calculate Equipment Value
# ============================================================

calculate_equipment_value <- function(player) {
  
  catalog <- equipment_catalog()
  
  selected <- c(
    
    player$primary,
    player$pistol,
    
    if (!is.null(player$armor) &&
        player$armor != "none") {
      player$armor
    },
    
    if (isTRUE(player$defuse_kit)) {
      "defuse"
    },
    
    if (isTRUE(player$zeus)) {
      "zeus"
    }
  )
  
  # Add utilities using their named counts
  if (length(player$utilities) > 0) {
    
    utility_ids <- rep(
      names(player$utilities),
      times = as.integer(player$utilities)
    )
    
    selected <- c(selected, utility_ids)
  }
  
  selected <- selected[
    !is.na(selected) & selected != ""
  ]
  
  if (length(selected) == 0) {
    return(0)
  }
  
  sum(
    catalog$price[match(selected, catalog$id)],
    na.rm = TRUE
  )
}


# ============================================================
# Count Total Utilities
# ============================================================

count_utilities <- function(player) {
  
  sum(player$utilities)
}


# ============================================================
# Calculate the cost of custom equipment added beyond carried gear
# ============================================================

calculate_custom_purchase_cost <- function(player, base_player) {
  catalog <- equipment_catalog()
  total <- 0

  # A replacement primary or pistol is a custom purchase and is charged.
  if (!is.null(player$primary) && !identical(player$primary, base_player$primary)) {
    item <- catalog[catalog$id == player$primary, , drop = FALSE]
    if (nrow(item)) total <- total + item$price[[1]]
  }

  if (!is.null(player$pistol) && !identical(player$pistol, base_player$pistol)) {
    item <- catalog[catalog$id == player$pistol, , drop = FALSE]
    if (nrow(item)) total <- total + item$price[[1]]
  }

  base_armor <- if (is.null(base_player$armor)) "none" else base_player$armor
  current_armor <- if (is.null(player$armor)) "none" else player$armor
  if (current_armor != "none" && identical(base_armor, "none")) {
    # Armor is charged only when the player had no armor in the baseline.
    item <- catalog[catalog$id == current_armor, , drop = FALSE]
    if (nrow(item)) total <- total + item$price[[1]]
  } else if (identical(base_armor, "kevlar") &&
             identical(current_armor, "helmet")) {
    # The only paid change from an existing armor loadout is the helmet upgrade.
    total <- total + 350
  }

  if (isTRUE(player$defuse_kit) && !isTRUE(base_player$defuse_kit)) {
    total <- total + 400
  }
  if (isTRUE(player$zeus) && !isTRUE(base_player$zeus)) {
    total <- total + 200
  }

  current_utilities <- player$utilities
  base_utilities <- base_player$utilities
  utility_ids <- union(names(current_utilities), names(base_utilities))
  for (utility_id in utility_ids) {
    current_count <- if (utility_id %in% names(current_utilities)) {
      as.integer(current_utilities[[utility_id]])
    } else 0L
    base_count <- if (utility_id %in% names(base_utilities)) {
      as.integer(base_utilities[[utility_id]])
    } else 0L
    added_count <- max(0L, current_count - base_count)
    if (added_count > 0L) {
      item <- catalog[catalog$id == utility_id, , drop = FALSE]
      if (nrow(item)) total <- total + added_count * item$price[[1]]
    }
  }

  total
}


# ============================================================
# Apply a Selection or Deselection
# ============================================================

apply_selection <- function(
    players,
    player_index,
    item_id,
    action,
    side,
    enforce_affordability = FALSE,
    base_player = NULL
) {
  
  player <- players[[player_index]]
  
  item <- get_equipment(item_id)
  
  if (is.null(item)) {
    
    return(list(
      players = players,
      message = "Unknown equipment."
    ))
  }
  
  
  # Check side restrictions
  if (!(item$side %in% c("Both", side))) {
    
    return(list(
      players = players,
      message = "This item is unavailable on this side."
    ))
  }
  
  
  slot <- item$slot
  
  
  # ----------------------------------------------------------
  # SELECT
  # ----------------------------------------------------------
  
  if (action == "select") {
    
    if (slot == "primary") {
      
      player$primary <- item_id
      
    } else if (slot == "pistol") {
      
      player$pistol <- item_id
      
    } else if (slot == "armor") {
      
      player$armor <- item_id
      
    } else if (slot == "defuse") {
      
      player$defuse_kit <- TRUE
      
    } else if (slot == "zeus") {
      
      player$zeus <- TRUE
      
    } else if (slot == "utility") {
      
      current_count <- count_utilities(player)
      
      if (current_count >= 4) {
        
        return(list(
          players = players,
          message = "Maximum of four utilities reached."
        ))
      }
      
      
      # Maximum of two flashbangs
      if (item_id == "flash") {
        
        flash_count <- player$utilities["flash"]
        
        if (
          length(flash_count) > 0 &&
          !is.na(flash_count) &&
          flash_count >= 2
        ) {
          
          return(list(
            players = players,
            message = "Maximum of two flashbangs reached."
          ))
        }
      }
      
      
      # Add utility
      if (is.na(player$utilities[item_id])) {
        player$utilities[item_id] <- 0L
      }
      
      player$utilities[item_id] <-
        player$utilities[item_id] + 1L
      
    }
  }
  
  
  # ----------------------------------------------------------
  # DESELECT
  # ----------------------------------------------------------

  else if (action == "deselect") {

    if (isTRUE(enforce_affordability) && !is.null(base_player)) {
      if (slot == "primary" && identical(player$primary, item_id) &&
          identical(base_player$primary, item_id)) {
        return(list(players = players, message = "Starting weapons cannot be removed in the custom-buy editor."))
      }
      if (slot == "pistol" && identical(player$pistol, item_id) &&
          identical(base_player$pistol, item_id)) {
        return(list(players = players, message = "Starting pistols cannot be removed in the custom-buy editor."))
      }
      if (slot == "armor" && identical(player$armor, item_id) &&
          identical(base_player$armor, item_id)) {
        return(list(players = players, message = "Starting armor cannot be removed in the custom-buy editor."))
      }
    }

    if (
      slot == "primary" &&
      identical(player$primary, item_id)
    ) {
      if (isTRUE(enforce_affordability) && !is.null(base_player) &&
          !is.null(base_player$primary)) {
        # Undoing a purchased replacement restores the original weapon.
        player$primary <- base_player$primary
      } else {
        player$primary <- NULL
      }
      
    } else if (
      slot == "pistol" &&
      identical(player$pistol, item_id)
    ) {
      if (isTRUE(enforce_affordability) && !is.null(base_player) &&
          !is.null(base_player$pistol)) {
        player$pistol <- base_player$pistol
      } else {
        player$pistol <- NULL
      }
      
    } else if (
      slot == "armor" &&
      identical(player$armor, item_id)
    ) {
      if (isTRUE(enforce_affordability) && !is.null(base_player) &&
          !is.null(base_player$armor) && base_player$armor != "none") {
        player$armor <- base_player$armor
      } else {
        player$armor <- "none"
      }
      
    } else if (slot == "defuse") {
      if (isTRUE(enforce_affordability) && !is.null(base_player) &&
          isTRUE(base_player$defuse_kit)) {
        return(list(players = players, message = "This defuse kit is part of the starting loadout."))
      }
      player$defuse_kit <- FALSE
      
    } else if (slot == "zeus") {
      if (isTRUE(enforce_affordability) && !is.null(base_player) &&
          isTRUE(base_player$zeus)) {
        return(list(players = players, message = "This Zeus is part of the starting loadout."))
      }
      player$zeus <- FALSE
      
    } else if (slot == "utility") {
      
      current <- player$utilities[item_id]
      
      base_count <- if (!is.null(base_player) && item_id %in% names(base_player$utilities)) {
        as.integer(base_player$utilities[[item_id]])
      } else 0L

      if (isTRUE(enforce_affordability) && !is.null(base_player) &&
          length(current) > 0 && !is.na(current) && current <= base_count) {
        return(list(players = players, message = "Starting utilities cannot be removed in the custom-buy editor."))
      }

      if (
        length(current) > 0 &&
        !is.na(current) &&
        current > 0
      ) {
        
        player$utilities[item_id] <- current - 1L
        
        if (player$utilities[item_id] == 0) {
          
          player$utilities <- player$utilities[
            names(player$utilities) != item_id
          ]
          
        }
      }
    }
  }
  
  
  # Custom-mode-only affordability check. The normal team editor keeps its
  # original behavior because enforce_affordability defaults to FALSE.
  if (isTRUE(enforce_affordability)) {
    if (is.null(base_player)) {
      base_player <- player
    }

    purchase_cost <- calculate_custom_purchase_cost(player, base_player)
    # Budget is fixed to the player's starting cash when custom mode began.
    available_cash <- as.numeric(base_player$starting_cash)

    if (purchase_cost > available_cash) {
      return(list(
        players = players,
        message = paste0(
          "Not enough cash. This custom loadout costs $",
          format(purchase_cost, big.mark = ","),
          " of the $",
          format(available_cash, big.mark = ","),
          " available."
        )
      ))
    }
  }

  # Save updated player
  players[[player_index]] <- player
  
  list(
    players = players,
    message = NULL
  )
}