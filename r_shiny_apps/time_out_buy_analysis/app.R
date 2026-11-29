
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
  players <- reactiveVal(initial_players("T"))
  enemy_players <- reactiveVal(initial_players("CT"))

  custom_players <- reactiveVal(initial_players("T"))
  custom_base_players <- reactiveVal(initial_players("T"))
  menu_edit_custom <- reactiveVal(FALSE)

  custom_mode <- reactive({
    !is.null(input$estimate_force_buy) &&
      !isTRUE(input$estimate_force_buy)
  })

  observeEvent(input$estimate_force_buy, {
    if (identical(input$estimate_force_buy, FALSE)) {
      carried_players <- players()
      custom_players(carried_players)
      custom_base_players(carried_players)
    }
  }, ignoreInit = TRUE)



  # Changing the side or map starts a fresh round setup for both teams.
  # Team 1 receives the selected side's default pistol; Team 2 receives the
  # opposite side's default pistol. Custom loadouts reset to the same baseline.
  observeEvent(list(input$side, input$map), {
    req(input$side, input$map)
    enemy_side <- if (identical(input$side, "T")) "CT" else "T"
    fresh_team_1 <- initial_players(input$side)
    fresh_team_2 <- initial_players(enemy_side)
    players(fresh_team_1)
    enemy_players(fresh_team_2)
    custom_players(fresh_team_1)
    custom_base_players(fresh_team_1)
    menu_edit_custom(FALSE)
    selected_player(NULL)
    selected_enemy_player(NULL)
    removeModal()
  }, ignoreInit = TRUE)

  # Independent selected-player tracking
  selected_player <- reactiveVal(NULL)
  selected_enemy_player <- reactiveVal(NULL)
  
  
  # YOUR TEAM
  player_slots_server(
    "players",
    players,
    selected_player,
    on_select = function(i) menu_edit_custom(FALSE)
  )

  player_buy_menu_server(
    "buy_menu",
    players,
    selected_player,
    reactive(input$side),
    custom_players = custom_players,
    use_custom_players = custom_mode,
    custom_base_players = custom_base_players,
    edit_custom = reactive(menu_edit_custom())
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
  
  
  # Clicking a theoretical purchase opens that player's existing buy menu.
  # The user then makes custom equipment changes in the menu on the left.
  for (i in seq_len(5)) {
    local({
      player_index <- i
      observeEvent(input[[paste0("apply_custom_buy_", player_index)]], {
        req(isTRUE(custom_mode()))
        menu_edit_custom(TRUE)
        selected_player(player_index)
      }, ignoreInit = TRUE)
    })
  }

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
    player_number,
    clickable = FALSE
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
      
      purchase_content <- tagList(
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

      if (clickable) {
        actionButton(
          inputId = paste0("apply_custom_buy_", player_number),
          label = purchase_content,
          class = "purchase-player purchase-player-button",
          width = "100%"
        )
      } else {
        div(
          class = "purchase-player",
          purchase_content
        )
      }
    }
    
    
    # --------------------------------------------------------
    # Build all five player purchase breakdowns
    # --------------------------------------------------------
    
    purchase_source_players <- if (isTRUE(custom_mode())) {
      custom_players()
    } else {
      current_players
    }

    if (isTRUE(custom_mode())) {
      # Build a readable list of equipment added beyond each player's
      # carried-in loadout. Carried equipment is not listed as a purchase.
      custom_purchase_rows <- function(player, base_player) {
        catalog <- equipment_catalog()
        labels <- character()

        add_label <- function(item_id, quantity = 1L) {
          item <- catalog[catalog$id == item_id, , drop = FALSE]
          if (nrow(item) && quantity > 0L) {
            labels <<- c(labels, if (quantity > 1L) {
              paste0(item$label[[1]], " x", quantity)
            } else item$label[[1]])
          }
        }

        if (!identical(player$primary, base_player$primary) && !is.null(player$primary)) {
          add_label(player$primary)
        }
        if (!identical(player$pistol, base_player$pistol) && !is.null(player$pistol)) {
          add_label(player$pistol)
        }

        base_armor <- if (is.null(base_player$armor)) "none" else base_player$armor
        current_armor <- if (is.null(player$armor)) "none" else player$armor
        if (current_armor != "none" && !identical(current_armor, base_armor)) {
          if (identical(base_armor, "kevlar") && identical(current_armor, "helmet")) {
            labels <- c(labels, "Helmet upgrade")
          } else {
            add_label(current_armor)
          }
        }

        if (isTRUE(player$defuse_kit) && !isTRUE(base_player$defuse_kit)) {
          add_label("defuse")
        }
        if (isTRUE(player$zeus) && !isTRUE(base_player$zeus)) {
          add_label("zeus")
        }

        utility_ids <- union(names(player$utilities), names(base_player$utilities))
        for (utility_id in utility_ids) {
          current_count <- if (utility_id %in% names(player$utilities)) {
            as.integer(player$utilities[[utility_id]])
          } else 0L
          base_count <- if (utility_id %in% names(base_player$utilities)) {
            as.integer(base_player$utilities[[utility_id]])
          } else 0L
          add_label(utility_id, max(0L, current_count - base_count))
        }

        data.frame(label = labels, stringsAsFactors = FALSE)
      }

      # In custom mode, show the carried-over loadout and remaining custom
      # budget. Do not run the automatic force/full-buy strategy for Team 1.
      purchase_simulations <- lapply(seq_along(purchase_source_players), function(i) {
        player <- purchase_source_players[[i]]
        base_player <- custom_base_players()[[i]]
        spent <- calculate_custom_purchase_cost(player, base_player)
        list(
          purchases = custom_purchase_rows(player, base_player),
          remaining_cash = max(0, player$starting_cash - spent),
          player = player,
          equipment_value = calculate_equipment_value(player)
        )
      })
    } else {
      purchase_simulations <- simulate_team_buy(
        players = purchase_source_players,
        side = input$side
      )
    }

    player_purchases <- lapply(
      seq_along(purchase_simulations),
      function(i) {
        create_player_purchase(
          original_player = purchase_source_players[[i]],
          simulated_result = purchase_simulations[[i]],
          player_number = i,
          clickable = isTRUE(custom_mode())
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
        
        h5(if (isTRUE(custom_mode())) {
          "YOUR TEAM'S CUSTOM LOADOUT"
        } else {
          "IF YOUR TEAM FORCE / FULL BUYS"
        }),
        
        checkboxInput(
          "estimate_force_buy",
          "Estimate force/full buy",
          value = is.null(input$estimate_force_buy) ||
            isTRUE(input$estimate_force_buy)
        ),

        {
          if (isTRUE(custom_mode())) {
            custom_current <- custom_players()

            custom_vs_save <- predict_team_1_win(
              team_1_players = custom_current,
              team_2_players = current_enemy_players,
              team_1_side = input$side,
              map_name = input$map,
              team_1_points = input$your_hltv_points,
              team_2_points = input$enemy_hltv_points,
              logistic_model = logistic_model
            )

            custom_vs_buy <- predict_team_1_win(
              team_1_players = custom_current,
              team_2_players = results$simulated_team_2_players,
              team_1_side = input$side,
              map_name = input$map,
              team_1_points = input$your_hltv_points,
              team_2_points = input$enemy_hltv_points,
              logistic_model = logistic_model
            )

            custom_save_equipment <- calculate_side_equipment(
              custom_current,
              current_enemy_players,
              input$side
            )

            custom_buy_equipment <- calculate_side_equipment(
              custom_current,
              results$simulated_team_2_players,
              input$side
            )

            div(
              class = "probability-comparison",
              div(
                class = "probability-option",
                h6("ENEMY SAVES"),
                h2(format_probability(custom_vs_save)),
                p(format_equipment(custom_save_equipment))
              ),
              div(
                class = "probability-option",
                h6("ENEMY FORCES / FULL BUYS"),
                h2(format_probability(custom_vs_buy)),
                p(format_equipment(custom_buy_equipment))
              )
            )
          } else {
            div(
              class = "probability-comparison",
              div(
                class = "probability-option",
                h6("ENEMY SAVES"),
                h2(format_probability(results$buy_vs_save_probability)),
                p(format_equipment(results$buy_vs_save_equipment))
              ),
              div(
                class = "probability-option",
                h6("ENEMY ALSO FORCES / FULL BUYS"),
                h2(format_probability(results$buy_vs_buy_probability)),
                p(format_equipment(results$buy_vs_buy_equipment))
              )
            )
          }
        },

        p(
          class = "probability-description",
          if (isTRUE(custom_mode())) {
            "Click a player card on the left to edit the team's current equipment. Click a purchase row below to edit that player's separate custom buy."
          } else {
            "Estimated chance YOUR TEAM wins in each scenario."
          }
        ),
        
        
        # ----------------------------------------------------
        # YOUR TEAM'S SIMULATED PURCHASES
        # ----------------------------------------------------
        
        div(
          class = "purchase-breakdown",
          
          h5(if (isTRUE(custom_mode())) {
            "CUSTOM PLAYER LOADOUTS"
          } else {
            "YOUR TEAM'S PURCHASES"
          }),
          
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
