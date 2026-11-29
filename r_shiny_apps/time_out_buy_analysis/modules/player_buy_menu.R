
player_buy_menu_server <- function(id,
                                   players,
                                   selected_player,
                                   side) {
  
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    
    # Open popup
    observeEvent(selected_player(), {
      
      req(selected_player())
      
      showModal(
        modalDialog(
          title = "PLAYER BUY MENU",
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
      
      current <- players()
      current[[index]]$name <- input$player_name
      
      players(current)
      
    }, ignoreInit = TRUE)
    
    
    observeEvent(input$starting_cash, {
      
      index <- selected_player()
      req(index)
      
      current <- players()
      
      current[[index]]$starting_cash <-
        as.numeric(input$starting_cash)
      
      players(current)
      
    }, ignoreInit = TRUE)
    
    
    # Process equipment selection
    observeEvent(input$select_item, {
      
      index <- selected_player()
      req(index)
      
      payload <- input$select_item
      req(!is.null(payload$item))
      
      result <- apply_selection(
        players = players(),
        player_index = index,
        item_id = payload$item,
        action = "select",
        side = side()
      )
      
      if (!is.null(result$message)) {
        
        showNotification(
          result$message,
          type = "warning"
        )
        
      } else {
        
        players(result$players)
        
      }
      
    }, ignoreInit = TRUE)
    
    
    # Process equipment deselection
    observeEvent(input$deselect_item, {
      
      index <- selected_player()
      req(index)
      
      payload <- input$deselect_item
      req(!is.null(payload$item))
      
      result <- apply_selection(
        players = players(),
        player_index = index,
        item_id = payload$item,
        action = "deselect",
        side = side()
      )
      
      if (!is.null(result$message)) {
        
        showNotification(
          result$message,
          type = "warning"
        )
        
      } else {
        
        players(result$players)
        
      }
      
    }, ignoreInit = TRUE)
    
    
    # Create an equipment tile
    create_item_button <- function(item, player) {
      
      selected <- FALSE
      quantity <- 0L
      
      if (item$slot == "primary") {
        selected <- identical(player$primary, item$id)
      }
      
      if (item$slot == "pistol") {
        selected <- identical(player$pistol, item$id)
      }
      
      if (item$slot == "armor") {
        selected <- identical(player$armor, item$id)
      }
      
      if (item$slot == "defuse") {
        selected <- isTRUE(player$defuse_kit)
      }
      
      if (item$slot == "zeus") {
        selected <- isTRUE(player$zeus)
      }
      
      if (item$slot == "utility") {
        
        quantity <- player$utilities[item$id]
        
        if (length(quantity) == 0 || is.na(quantity)) {
          quantity <- 0L
        }
        
        selected <- quantity > 0
      }
      
      tags$button(
        
        type = "button",
        
        class = paste(
          "buy-item",
          if (selected) "selected" else ""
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
    create_category <- function(category, catalog, player) {
      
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
            
            create_item_button(items[i, ], player)
            
          })
        )
      )
    }
    
    
    # Render the buy menu
    output$menu_content <- renderUI({
      
      index <- selected_player()
      req(index)
      
      player <- players()[[index]]
      
      catalog <- equipment_catalog()
      
      current_side <- side()
      
      catalog <- catalog[
        catalog$side %in% c("Both", current_side),
      ]
      
      # Current equipment value
      equipment_value <- calculate_equipment_value(player)
      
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
          
          numericInput(
            ns("starting_cash"),
            "STARTING CASH",
            value = player$starting_cash,
            min = 0,
            max = 16000,
            step = 50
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
          )
        ),
        
        # Three equipment columns
        div(
          class = "buy-columns",
          
          # 1. Equipment
          div(
            class = "buy-column",
            create_category("Armor", catalog, player),
            create_category("Equipment", catalog, player)
          ),
          
          # 2. Pistols
          div(
            class = "buy-column",
            create_category("Pistols", catalog, player)
          ),
          
          # 3. Mid-tier
          div(
            class = "buy-column",
            create_category("SMGs", catalog, player),
            create_category("Heavy", catalog, player)
          ),
          
          # 4. Rifles
          div(
            class = "buy-column",
            create_category("Rifles", catalog, player)
          ),
          
          # 5. Grenades
          div(
            class = "buy-column",
            create_category("Utilities", catalog, player)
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
