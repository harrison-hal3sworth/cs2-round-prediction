
library(shiny)

source("R/player_data.R")
source("R/selection_logic.R")
source("R/purchase_strategy.R")
source("R/model_predictions.R")

source("modules/player_slots.R")
source("modules/player_buy_menu.R")

logistic_model <- readRDS("models/logistic_model.rds")


ui <- fluidPage(
  
  tags$head(
    tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "styles.css"
    ),
    tags$script(src = "interactions.js")
  ),
  
  # Application header
  div(
    class = "app-header",
    
    div(
      h2("TIME-OUT BUY ANALYSIS"),
      p("CS2 Team Economy & Equipment Manager")
    ),
    
    div(
      class = "header-controls",
      
      selectInput(
        "side",
        "Current Side",
        choices = c("T", "CT"),
        selected = "T",
        width = "100px"
      ),
      
      selectInput(
        "map",
        "Map",
        choices = c(
          "Ancient",
          "Anubis",
          "Cache",
          "Dust II",
          "Inferno",
          "Mirage",
          "Nuke",
          "Overpass",
          "Train",
          "Vertigo",
          "Other"
        ),
        selected = "Mirage",
        width = "150px"
      )
    )
  ),
  
  # Main dashboard
  div(
    class = "main-container",
    
    fluidRow(
      
      # ======================================================
      # LEFT SIDE: TEAM MANAGEMENT (2/3 WIDTH)
      # ======================================================
      
      column(
        width = 8,
        
        # YOUR TEAM
        div(
          class = "team-section",
          
          div(
            class = "team-section-header",
            
            h4("YOUR TEAM"),
            
            numericInput(
              "your_hltv_points",
              "HLTV POINTS",
              value = 0,
              min = 0,
              step = 1,
              width = "150px"
            )
          ),
          
          player_slots_ui("players"),
          
          uiOutput("team_summary")
        ),
        
        # ENEMY TEAM
        div(
          class = "team-section",
          
          div(
            class = "team-section-header",
            
            h4("ENEMY TEAM"),
            
            numericInput(
              "enemy_hltv_points",
              "HLTV POINTS",
              value = 0,
              min = 0,
              step = 1,
              width = "150px"
            )
          ),
          
          player_slots_ui("enemy_players"),
          
          uiOutput("enemy_summary")
        )
      ),
      
      # ======================================================
      # RIGHT SIDE: MATCHUP ANALYSIS (1/3 WIDTH)
      # ======================================================
      
      column(
        width = 4,
        
        div(
          class = "team-section matchup-section",
          
          h4("MATCHUP ANALYSIS"),
          
          uiOutput("win_probability")
        )
      )
    ),
    
    # Footer
    div(
      class = "footer-text",
      "Select a player to edit their starting cash and equipment."
    )
  )
)


server <- function(input, output, session) {
  
  # Independent player data
  players <- reactiveVal(initial_players())
  enemy_players <- reactiveVal(initial_players())
  
  # Independent selected-player tracking
  selected_player <- reactiveVal(NULL)
  selected_enemy_player <- reactiveVal(NULL)
  
  
  # YOUR TEAM
  player_slots_server(
    "players",
    players,
    selected_player
  )
  
  player_buy_menu_server(
    "buy_menu",
    players,
    selected_player,
    reactive(input$side)
  )
  
  
  # ENEMY TEAM
  player_slots_server(
    "enemy_players",
    enemy_players,
    selected_enemy_player
  )
  
  player_buy_menu_server(
    "enemy_buy_menu",
    enemy_players,
    selected_enemy_player,
    reactive(if (input$side == "T") "CT" else "T")
  )
  
  
  # ==========================================================
  # TEAM SUMMARY
  # ==========================================================
  
  create_team_summary <- function(current_players) {
    
    total_cash <- sum(vapply(
      current_players,
      function(x) x$starting_cash,
      numeric(1)
    ))
    
    total_equipment <- sum(vapply(
      current_players,
      calculate_equipment_value,
      numeric(1)
    ))
    
    div(
      class = "team-summary",
      
      div(
        class = "summary-item",
        span("TEAM STARTING CASH"),
        h3(paste0("$", format(total_cash, big.mark = ",")))
      ),
      
      div(
        class = "summary-item",
        span("TEAM EQUIPMENT VALUE"),
        h3(paste0("$", format(total_equipment, big.mark = ",")))
      )
    )
  }
  
  
  # Your team summary
  output$team_summary <- renderUI({
    
    create_team_summary(players())
    
  })
  
  
  # Enemy team summary
  output$enemy_summary <- renderUI({
    
    create_team_summary(enemy_players())
    
  })
  
  
  # ==========================================================
  # WIN PROBABILITY
  # ==========================================================
  
  output$win_probability <- renderUI({
    
    req(
      input$side,
      input$map,
      input$your_hltv_points,
      input$enemy_hltv_points
    )
    
    # Current player data
    current_players <- players()
    current_enemy_players <- enemy_players()
    
    # Calculate all four scenarios
    results <- calculate_win_probabilities(
      team_1_players = current_players,
      team_2_players = current_enemy_players,
      team_1_side = input$side,
      map_name = input$map,
      team_1_points = input$your_hltv_points,
      team_2_points = input$enemy_hltv_points,
      logistic_model = logistic_model
    )
    
    
    # --------------------------------------------------------
    # Formatting helpers
    # --------------------------------------------------------
    
    format_probability <- function(probability) {
      
      if (is.na(probability)) {
        return("Unavailable")
      }
      
      paste0(
        round(100 * probability, 1),
        "%"
      )
    }
    
    
    format_equipment <- function(equipment) {
      
      paste0(
        "CT: $",
        format(
          equipment$ct_equipment,
          big.mark = ","
        ),
        " | T: $",
        format(
          equipment$t_equipment,
          big.mark = ","
        )
      )
    }
    
    
    format_cash <- function(amount) {
      
      paste0(
        "$",
        format(
          amount,
          big.mark = ",",
          scientific = FALSE,
          trim = TRUE
        )
      )
    }
    
    
    format_cash_change <- function(remaining, original) {
      
      change <- remaining - original
      
      change_text <- if (change > 0) {
        
        paste0(
          "+",
          format_cash(change)
        )
        
      } else if (change < 0) {
        
        paste0(
          "-",
          format_cash(abs(change))
        )
        
      } else {
        
        "$0"
      }
      
      paste0(
        format_cash(remaining),
        " (",
        change_text,
        ")"
      )
    }
    
    
    # --------------------------------------------------------
    # Purchase breakdown for one player
    # --------------------------------------------------------
    
    create_player_purchase <- function(
    original_player,
    simulated_result,
    player_number
    ) {
      
      purchases <- simulated_result$purchases
      
      purchase_text <- if (nrow(purchases) == 0) {
        
        "No purchases"
        
      } else {
        
        paste(
          purchases$label,
          collapse = ", "
        )
      }
      
      remaining_cash <- simulated_result$remaining_cash
      
      original_cash <- original_player$starting_cash
      
      div(
        class = "purchase-player",
        
        div(
          class = "purchase-player-header",
          
          span(
            class = "purchase-player-name",
            paste("PLAYER", player_number)
          ),
          
          span(
            class = "purchase-player-cash",
            format_cash_change(
              remaining = remaining_cash,
              original = original_cash
            )
          )
        ),
        
        div(
          class = "purchase-player-items",
          purchase_text
        )
      )
    }
    
    
    # --------------------------------------------------------
    # Build all five player purchase breakdowns
    # --------------------------------------------------------
    
    player_purchases <- lapply(
      seq_along(results$simulated_team_1),
      function(i) {
        
        create_player_purchase(
          original_player = current_players[[i]],
          simulated_result = results$simulated_team_1[[i]],
          player_number = i
        )
        
      }
    )
    
    
    # --------------------------------------------------------
    # Matchup analysis display
    # --------------------------------------------------------
    
    tagList(
      
      # ======================================================
      # GROUP 1: YOUR TEAM SAVES
      # ======================================================
      
      div(
        class = "probability-group",
        
        h5("IF YOUR TEAM SAVES"),
        
        div(
          class = "probability-comparison",
          
          # Enemy also saves
          div(
            class = "probability-option",
            
            h6("ENEMY ALSO SAVES"),
            
            h2(
              format_probability(results$save_probability)
            ),
            
            p(
              format_equipment(results$save_equipment)
            )
          ),
          
          # Enemy forces / full buys
          div(
            class = "probability-option",
            
            h6("ENEMY FORCES / FULL BUYS"),
            
            h2(
              format_probability(results$force_probability)
            ),
            
            p(
              format_equipment(results$force_equipment)
            )
          )
        ),
        
        p(
          class = "probability-description",
          "Estimated chance YOUR TEAM wins in each scenario."
        )
      ),
      
      
      # ======================================================
      # GROUP 2: YOUR TEAM BUYS
      # ======================================================
      
      div(
        class = "probability-group",
        
        h5("IF YOUR TEAM FORCE / FULL BUYS"),
        
        div(
          class = "probability-comparison",
          
          # Enemy saves
          div(
            class = "probability-option",
            
            h6("ENEMY SAVES"),
            
            h2(
              format_probability(
                results$buy_vs_save_probability
              )
            ),
            
            p(
              format_equipment(
                results$buy_vs_save_equipment
              )
            )
          ),
          
          # Enemy also buys
          div(
            class = "probability-option",
            
            h6("ENEMY ALSO FORCES / FULL BUYS"),
            
            h2(
              format_probability(
                results$buy_vs_buy_probability
              )
            ),
            
            p(
              format_equipment(
                results$buy_vs_buy_equipment
              )
            )
          )
        ),
        
        p(
          class = "probability-description",
          "Estimated chance YOUR TEAM wins in each scenario."
        ),
        
        
        # ----------------------------------------------------
        # YOUR TEAM'S SIMULATED PURCHASES
        # ----------------------------------------------------
        
        div(
          class = "purchase-breakdown",
          
          h5("YOUR TEAM'S PURCHASES"),
          
          div(
            class = "purchase-player-list",
            player_purchases
          )
        )
      )
    )
  })
  
}


shinyApp(ui, server)
