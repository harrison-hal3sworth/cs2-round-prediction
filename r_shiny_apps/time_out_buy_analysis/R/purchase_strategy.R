# ============================================================
# Purchase Strategy
# ============================================================


# Retrieve catalog item

get_catalog_item <- function(item_id, catalog) {
  
  item <- catalog |>
    dplyr::filter(id == item_id)
  
  if (nrow(item) == 0) {
    return(NULL)
  }
  
  item[1, ]
}


# ============================================================
# Convert Player Utilities to Item IDs
# ============================================================

get_player_utility_ids <- function(player, catalog) {
  
  utilities <- player$utilities
  
  if (length(utilities) == 0) {
    return(character())
  }
  
  rep(
    names(utilities),
    times = as.integer(utilities)
  )
}


# ============================================================
# Calculate Projected Equipment Value
# ============================================================

calculate_projected_equipment_value <- function(
    player,
    catalog
) {
  
  total <- 0
  
  item_ids <- c(
    
    player$primary,
    player$pistol,
    
    if (!is.null(player$armor)) {
      player$armor
    },
    
    if (isTRUE(player$zeus)) {
      "zeus"
    },
    
    if (isTRUE(player$defuse_kit)) {
      "defuse"
    },
    
    get_player_utility_ids(player, catalog)
  )
  
  item_ids <- item_ids[
    !is.na(item_ids) &
      item_ids != "none" &
      item_ids != ""
  ]
  
  for (item_id in item_ids) {
    
    item <- get_catalog_item(item_id, catalog)
    
    if (!is.null(item)) {
      total <- total + item$price[[1]]
    }
  }
  
  total
}


# ============================================================
# Get Strongest Affordable Primary Weapon
# ============================================================

get_best_affordable_primary <- function(
    remaining_cash,
    side,
    catalog
) {
  
  weapon_priority <- if (side == "CT") {
    
    c(
      "awp",
      "m4a4",
      "m4a1s",
      "aug",
      "scar20",
      "famas",
      "ssg08",
      "mp9",
      "mp7",
      "mp5sd",
      "ump45",
      "p90",
      "bizon",
      "mag7",
      "nova",
      "xm1014"
    )
    
  } else {
    
    c(
      "awp",
      "ak47",
      "sg553",
      "g3sg1",
      "galil",
      "ssg08",
      "mac10",
      "mp7",
      "mp5sd",
      "ump45",
      "p90",
      "bizon",
      "sawedoff",
      "nova",
      "xm1014"
    )
  }
  
  
  available_weapons <- catalog |>
    dplyr::filter(
      id %in% weapon_priority,
      slot == "primary",
      .data$side %in% c("Both", side),
      price <= remaining_cash
    ) |>
    dplyr::mutate(
      priority = match(id, weapon_priority)
    ) |>
    dplyr::arrange(priority)
  
  
  if (nrow(available_weapons) == 0) {
    return(NULL)
  }
  
  available_weapons[1, ]
}


# ============================================================
# Simulate One Player's Aggressive Buy
# ============================================================

simulate_player_buy <- function(
    player,
    side,
    catalog = equipment_catalog()
) {
  
  stopifnot(side %in% c("CT", "T"))
  
  updated_player <- player
  
  remaining_cash <- player$starting_cash
  
  purchases <- data.frame(
    item_id = character(),
    label = character(),
    purchase_cost = numeric(),
    equipment_value_added = numeric(),
    stringsAsFactors = FALSE
  )
  
  
  # ----------------------------------------------------------
  # Purchase helper
  # ----------------------------------------------------------
  
  make_purchase <- function(
    item_id,
    purchase_cost,
    equipment_value_added = NULL
  ) {
    
    item <- get_catalog_item(item_id, catalog)
    
    if (
      is.null(item) ||
      remaining_cash < purchase_cost
    ) {
      return(FALSE)
    }
    
    remaining_cash <<- remaining_cash - purchase_cost
    
    if (is.null(equipment_value_added)) {
      equipment_value_added <- item$price[[1]]
    }
    
    purchases <<- rbind(
      purchases,
      data.frame(
        item_id = item_id,
        label = item$label[[1]],
        purchase_cost = purchase_cost,
        equipment_value_added = equipment_value_added,
        stringsAsFactors = FALSE
      )
    )
    
    TRUE
  }
  
  
  # ----------------------------------------------------------
  # 1. Armor
  # ----------------------------------------------------------
  
  current_armor <- player$armor
  
  if (
    is.null(current_armor) ||
    length(current_armor) == 0 ||
    is.na(current_armor) ||
    current_armor == "none"
  ) {
    
    # Buy helmet armor if affordable
    if (remaining_cash >= 1000) {
      
      if (make_purchase(
        "helmet",
        purchase_cost = 1000,
        equipment_value_added = 1000
      )) {
        
        updated_player$armor <- "helmet"
      }
      
    } else if (remaining_cash >= 650) {
      
      if (make_purchase("kevlar", 650)) {
        updated_player$armor <- "kevlar"
      }
    }
    
  } else if (current_armor == "kevlar") {
    
    # Upgrade existing Kevlar for $350
    if (make_purchase(
      "helmet",
      purchase_cost = 350,
      equipment_value_added = 350
    )) {
      
      updated_player$armor <- "helmet"
    }
  }
  
  
  # ----------------------------------------------------------
  # 2. Primary Weapon
  # ----------------------------------------------------------
  
  if (
    is.null(player$primary) ||
    length(player$primary) == 0 ||
    is.na(player$primary)
  ) {
    
    weapon <- get_best_affordable_primary(
      remaining_cash = remaining_cash,
      side = side,
      catalog = catalog
    )
    
    if (!is.null(weapon)) {
      
      if (make_purchase(
        weapon$id[[1]],
        weapon$price[[1]]
      )) {
        
        updated_player$primary <- weapon$id[[1]]
      }
    }
  }
  
  
  # ----------------------------------------------------------
  # 3. Grenades
  # ----------------------------------------------------------
  
  existing_utilities <- get_player_utility_ids(
    updated_player,
    catalog
  )
  
  grenade_priority <- if (side == "CT") {
    
    c(
      "smoke",
      "flash",
      "he",
      "incendiary",
      "decoy"
    )
    
  } else {
    
    c(
      "smoke",
      "flash",
      "he",
      "molotov",
      "decoy"
    )
  }
  
  
  # Maximum four grenades per player
  # Maximum two flashbangs
  
  while (length(existing_utilities) < 4) {
    
    # Remove grenades already owned.
    # Flashbangs are allowed twice.
    
    available_grenades <- grenade_priority[
      vapply(
        grenade_priority,
        function(id) {
          
          if (id == "flash") {
            return(
              sum(existing_utilities == "flash") < 2
            )
          }
          
          !(id %in% existing_utilities)
        },
        logical(1)
      )
    ]
    
    
    if (length(available_grenades) == 0) {
      break
    }
    
    
    # Respect side restrictions
    available_grenades <- available_grenades[
      vapply(
        available_grenades,
        function(id) {
          
          item <- get_catalog_item(id, catalog)
          
          !is.null(item) &&
            item$side[[1]] %in% c("Both", side)
        },
        logical(1)
      )
    ]
    
    
    if (length(available_grenades) == 0) {
      break
    }
    
    
    # Find the first affordable grenade in priority order
    affordable_grenades <- available_grenades[
      vapply(
        available_grenades,
        function(id) {
          
          item <- get_catalog_item(id, catalog)
          
          !is.null(item) &&
            item$price[[1]] <= remaining_cash
        },
        logical(1)
      )
    ]
    
    
    if (length(affordable_grenades) == 0) {
      break
    }
    
    
    grenade_id <- affordable_grenades[1]
    
    grenade <- get_catalog_item(
      grenade_id,
      catalog
    )
    
    
    if (make_purchase(
      grenade_id,
      grenade$price[[1]]
    )) {
      
      existing_utilities <- c(
        existing_utilities,
        grenade_id
      )
      
      
      # Update named utility count
      if (is.na(updated_player$utilities[grenade_id])) {
        updated_player$utilities[grenade_id] <- 0L
      }
      
      updated_player$utilities[grenade_id] <-
        updated_player$utilities[grenade_id] + 1L
    }
  }
  
  
  # ----------------------------------------------------------
  # Update Remaining Cash
  # ----------------------------------------------------------
  
  updated_player$starting_cash <- remaining_cash
  
  
  # ----------------------------------------------------------
  # Return Results
  # ----------------------------------------------------------
  
  list(
    player = updated_player,
    purchases = purchases,
    remaining_cash = remaining_cash,
    equipment_value = calculate_projected_equipment_value(
      updated_player,
      catalog
    )
  )
}