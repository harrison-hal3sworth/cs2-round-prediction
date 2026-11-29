
player_buy_menu_server <- function(id,
                                   players,
                                   selected_player,
                                   side,
                                   custom_players = NULL,
                                   use_custom_players = NULL,
                                   custom_base_players = NULL,
                                   edit_custom = NULL) {
  
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns

    # The left-side player cards always edit the actual team. Only a click on
    # a custom purchase on the right opens the isolated custom-buy editor.
    is_custom_editor <- function() {
      !is.null(edit_custom) && isTRUE(edit_custom())
    }

    get_players <- function() {
      if (is_custom_editor()) custom_players() else players()
    }

    set_players <- function(updated_players, sync_equipment_index = NULL) {
      if (is_custom_editor()) {
        custom_players(updated_players)
      } else {
        players(updated_players)

        if (!is.null(custom_players) && !is.null(use_custom_players) &&
            isTRUE(use_custom_players()) && !is.null(custom_base_players)) {
          custom_current <- custom_players()
          custom_base <- custom_base_players()

          # Keep names/cash synchronized without erasing custom purchases.
          for (i in seq_along(updated_players)) {
            custom_current[[i]]$name <- updated_players[[i]]$name
            custom_current[[i]]$starting_cash <- updated_players[[i]]$starting_cash
            custom_base[[i]]$name <- updated_players[[i]]$name
            custom_base[[i]]$starting_cash <- updated_players[[i]]$starting_cash
          }

          # An equipment edit from a left-side player card changes that
          # player's actual starting loadout and therefore their custom-buy
          # baseline. Other players' custom decisions remain untouched.
          if (!is.null(sync_equipment_index)) {
            custom_current[[sync_equipment_index]] <- updated_players[[sync_equipment_index]]
            custom_base[[sync_equipment_index]] <- updated_players[[sync_equipment_index]]
          }

          custom_players(custom_current)
          custom_base_players(custom_base)
        }
      }
    }

    # Open popup
    observeEvent(selected_player(), {
      
      req(selected_player())
      
      showModal(
        modalDialog(
          title = if (is_custom_editor()) "CUSTOM BUY MENU" else "CURRENT TEAM EQUIPMENT",
          uiOutput(ns("menu_content")),
          footer = actionButton(
            ns("close"),
            "DONE",
            class = "close-menu"
          ),
          size = "l",
          easyClose = FALSE,
          fade = FALSE
        )
      )
      
    }, ignoreInit = TRUE)
    
    
    # Close popup
    observeEvent(input$close, {
      
      removeModal()
      selected_player(NULL)
      
    })
    
    
    # Update player information
    observeEvent(input$player_name, {
      
      index <- selected_player()
      req(index)
      
      current <- get_players()
      current[[index]]$name <- input$player_name
      
      set_players(current)
      
    }, ignoreInit = TRUE)
    
    
    observeEvent(input$starting_cash, {
      
      # Starting cash is fixed while editing a custom loadout. It is inherited
      # from the player's original state when custom mode is enabled.
      if (is_custom_editor()) {
        return()
      }
      
      index <- selected_player()
      req(index)
      
      current <- get_players()
      
      current[[index]]$starting_cash <-
        as.numeric(input$starting_cash)
      
      set_players(current)
      
    }, ignoreInit = TRUE)
    
    
    # Process equipment selection
    observeEvent(input$select_item, {
      
      index <- selected_player()
      req(index)
      
      payload <- input$select_item
      req(!is.null(payload$item))
      
      result <- apply_selection(
        players = get_players(),
        player_index = index,
        item_id = payload$item,
        action = "select",
        side = side(),
        enforce_affordability = is_custom_editor(),
        base_player = if (is_custom_editor() && !is.null(custom_base_players)) {
          custom_base_players()[[index]]
        } else NULL
      )
      
      if (!is.null(result$message)) {
        
        showNotification(
          result$message,
          type = "warning"
        )
        
      } else {
        
        set_players(result$players, sync_equipment_index = index)
        
      }
      
    }, ignoreInit = TRUE)
    
    
    # Process equipment deselection
    observeEvent(input$deselect_item, {
      
      index <- selected_player()
      req(index)
      
      payload <- input$deselect_item
      req(!is.null(payload$item))
      
      result <- apply_selection(
        players = get_players(),
        player_index = index,
        item_id = payload$item,
        action = "deselect",
        side = side(),
        enforce_affordability = is_custom_editor(),
        base_player = if (is_custom_editor() && !is.null(custom_base_players)) {
          custom_base_players()[[index]]
        } else NULL
      )
      
      if (!is.null(result$message)) {
        
        showNotification(
          result$message,
          type = "warning"
        )
        
      } else {
        
        set_players(result$players, sync_equipment_index = index)
        
      }
      
    }, ignoreInit = TRUE)
    
    
    # Create an equipment tile
    create_item_button <- function(item, player, base_player = NULL) {
      
      selected <- FALSE
      quantity <- 0L
      carried <- FALSE
      
      if (item$slot == "primary") {
        selected <- identical(player$primary, item$id)
        carried <- !is.null(base_player) &&
          !is.null(base_player$primary) &&
          identical(base_player$primary, item$id)
      }
      
      if (item$slot == "pistol") {
        selected <- identical(player$pistol, item$id)
        carried <- !is.null(base_player) &&
          !is.null(base_player$pistol) &&
          identical(base_player$pistol, item$id)
      }
      
      if (item$slot == "armor") {
        selected <- identical(player$armor, item$id)
        carried <- !is.null(base_player) &&
          !is.null(base_player$armor) &&
          base_player$armor != "none" &&
          identical(player$armor, base_player$armor)
      }
      
      if (item$slot == "defuse") {
        selected <- isTRUE(player$defuse_kit)
        carried <- !is.null(base_player) && isTRUE(base_player$defuse_kit)
      }
      
      if (item$slot == "zeus") {
        selected <- isTRUE(player$zeus)
        carried <- !is.null(base_player) && isTRUE(base_player$zeus)
      }
      
      if (item$slot == "utility") {
        
        quantity <- player$utilities[item$id]
        
        if (length(quantity) == 0 || is.na(quantity)) {
          quantity <- 0L
        }
        
        selected <- quantity > 0
        if (!is.null(base_player) && item$id %in% names(base_player$utilities)) {
          carried <- as.integer(base_player$utilities[[item$id]]) > 0L && selected
        }
      }
      
      tags$button(
        
        type = "button",
        
        class = paste(
          "buy-item",
          if (selected) "selected" else "",
          if (selected && carried) "carried" else ""
        ),
        
        `data-item` = item$id,
        `data-select-input` = ns("select_item"),
        `data-deselect-input` = ns("deselect_item"),
        
        tags$span(
          class = "item-name",
          item$label
        ),
        
        tags$span(
          class = "item-price",
          paste0("$", format(item$price, big.mark = ","))
        ),
        
        if (quantity > 0) {
          tags$span(
            class = "item-quantity",
            paste0("x", quantity)
          )
        }
      )
    }
    
    
    # Build a category section
    create_category <- function(category, catalog, player, base_player = NULL) {
      
      items <- catalog[catalog$category == category, ]
      
      if (nrow(items) == 0) {
        return(NULL)
      }
      
      div(
        class = "menu-category",
        
        h4(category),
        
        div(
          class = "item-grid",
          
          lapply(seq_len(nrow(items)), function(i) {
            
            create_item_button(items[i, ], player, base_player)
            
          })
        )
      )
    }
    
    
    # Render the buy menu
    output$menu_content <- renderUI({
      
      index <- selected_player()
      req(index)
      
      player <- get_players()[[index]]
      is_custom_edit <- is_custom_editor() && !is.null(custom_base_players)
      base_player <- if (is_custom_edit) custom_base_players()[[index]] else NULL
      
      catalog <- equipment_catalog()
      
      current_side <- side()
      
      catalog <- catalog[
        catalog$side %in% c("Both", current_side),
      ]
      
      # Current equipment value and (in custom mode) remaining buy budget
      equipment_value <- calculate_equipment_value(player)
      custom_cash_remaining <- NULL
      if (is_custom_edit) {
        base_player_for_budget <- custom_base_players()[[index]]
        custom_cash_remaining <- base_player_for_budget$starting_cash -
          calculate_custom_purchase_cost(
            player,
            base_player_for_budget
          )
      }
      
      # Three CS2-inspired columns
      div(
        
        class = "buy-menu",
        
        # Player information
        div(
          class = "player-settings",
          
          textInput(
            ns("player_name"),
            "PLAYER",
            value = player$name
          ),
          
          div(
            class = "form-group shiny-input-container",
            style = "width: 100%;",
            tags$label(
              class = "control-label",
              `for` = ns("starting_cash"),
              "STARTING CASH"
            ),
            tags$input(
              id = ns("starting_cash"),
              type = "number",
              # Match Shiny's numericInput binding so changes are sent to
              # input$starting_cash and handled by the observer above.
              class = "form-control shiny-input-number",
              value = player$starting_cash,
              min = 0,
              max = 16000,
              step = 50,
              disabled = if (is_custom_edit) "disabled" else NULL
            )
          ),
          
          div(
            class = "current-value",
            
            span("EQUIPMENT VALUE"),
            
            h3(
              paste0(
                "$",
                format(equipment_value, big.mark = ",")
              )
            )
          ),
          if (!is.null(custom_cash_remaining)) {
            div(
              class = "current-value",
              span("CUSTOM CASH REMAINING"),
              h3(
                paste0(
                  "$",
                  format(custom_cash_remaining, big.mark = ",")
                )
              )
            )
          }
        ),
        
        # Three equipment columns
        div(
          class = "buy-columns",
          
          # 1. Equipment
          div(
            class = "buy-column",
            create_category("Armor", catalog, player, base_player),
            create_category("Equipment", catalog, player, base_player)
          ),
          
          # 2. Pistols
          div(
            class = "buy-column",
            create_category("Pistols", catalog, player, base_player)
          ),
          
          # 3. Mid-tier
          div(
            class = "buy-column",
            create_category("SMGs", catalog, player, base_player),
            create_category("Heavy", catalog, player, base_player)
          ),
          
          # 4. Rifles
          div(
            class = "buy-column",
            create_category("Rifles", catalog, player, base_player)
          ),
          
          # 5. Grenades
          div(
            class = "buy-column",
            create_category("Utilities", catalog, player, base_player)
          )
        ),
        
        div(
          class = "menu-instructions",
          
          "LEFT CLICK: SELECT",
          span(" | "),
          "RIGHT CLICK: DESELECT",
          span(" | "),
          paste0(
            "UTILITIES: ",
            count_utilities(player),
            "/4"
          )
        )
      )
    })
    
  })
}
