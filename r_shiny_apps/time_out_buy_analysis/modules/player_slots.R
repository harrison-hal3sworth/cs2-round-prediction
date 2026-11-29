
player_slots_ui <- function(id) {
  
  ns <- NS(id)
  
  uiOutput(ns("slots"))
}


player_slots_server <- function(id, players, selected_player, on_select = NULL) {
  
  moduleServer(id, function(input, output, session) {
    
    output$slots <- renderUI({
      
      current_players <- players()
      
      div(
        class = "player-grid",
        
        lapply(seq_along(current_players), function(i) {
          
          player <- current_players[[i]]
          
          primary_name <- if (is.null(player$primary)) {
            "No primary weapon"
          } else {
            get_equipment(player$primary)$label
          }
          
          pistol_name <- if (is.null(player$pistol)) {
            "No pistol"
          } else {
            get_equipment(player$pistol)$label
          }
          
          armor_name <- switch(
            player$armor,
            "kevlar" = "Kevlar",
            "helmet" = "Kevlar + Helmet",
            "No armor"
          )
          
          utilities <- count_utilities(player)
          
          equipment_value <- calculate_equipment_value(player)
          
          actionButton(
            session$ns(paste0("edit_", i)),
            
            label = tagList(
              
              div(
                class = "player-card-header",
                span(player$name),
                span(class = "edit-indicator", "EDIT")
              ),
              
              div(
                class = "player-cash",
                paste0(
                  "$",
                  format(player$starting_cash, big.mark = ",")
                )
              ),
              
              div(
                class = "player-equipment",
                primary_name,
                tags$br(),
                pistol_name,
                tags$br(),
                armor_name
              ),
              
              div(
                class = "player-card-footer",
                span(paste("Utilities:", utilities)),
                span(
                  paste0(
                    "$",
                    format(equipment_value, big.mark = ",")
                  )
                )
              )
            ),
            
            class = "player-card"
          )
        })
      )
    })
    
    # Open the selected player's popup
    
    for (i in seq_len(5)) {
      
      local({
        
        player_index <- i
        
        observeEvent(
          input[[paste0("edit_", player_index)]],
          {
            if (!is.null(on_select)) on_select(player_index)
            selected_player(player_index)
          },
          ignoreInit = TRUE
        )
        
      })
    }
    
  })
}
