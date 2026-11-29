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
# Apply a Selection or Deselection
# ============================================================

apply_selection <- function(
    players,
    player_index,
    item_id,
    action,
    side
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
    
    if (
      slot == "primary" &&
      identical(player$primary, item_id)
    ) {
      
      player$primary <- NULL
      
    } else if (
      slot == "pistol" &&
      identical(player$pistol, item_id)
    ) {
      
      player$pistol <- NULL
      
    } else if (
      slot == "armor" &&
      identical(player$armor, item_id)
    ) {
      
      player$armor <- "none"
      
    } else if (slot == "defuse") {
      
      player$defuse_kit <- FALSE
      
    } else if (slot == "zeus") {
      
      player$zeus <- FALSE
      
    } else if (slot == "utility") {
      
      current <- player$utilities[item_id]
      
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
  
  
  # Save updated player
  players[[player_index]] <- player
  
  list(
    players = players,
    message = NULL
  )
}