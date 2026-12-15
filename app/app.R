library(shiny)
library(tidyverse)
library(DT)
library(bslib)

addResourcePath("visualizations", "visualizations")

shots <- readRDS("../data/processed/ppwwp_shots_2026.rds") |>
  mutate(game_margin = abs(score_diff))

game_dates <- tibble(
  game_id = c("GM1","GM3","GM4","GM5","GM9","GM10","GM11","GM12",
              "GM16","GM17","GM18","GM20","GM22","GM24","GM25","GM27",
              "GM33","GM35"),
  game_date = as.Date(c(
    "2026-01-17","2026-01-30","2026-01-31","2026-01-31",
    "2026-02-14","2026-02-15","2026-02-15","2026-02-25",
    "2026-03-06","2026-03-06","2026-03-07","2026-03-11",
    "2026-03-14","2026-03-15","2026-03-15","2026-03-18",
    "2026-04-08","2026-04-18"
  ))
)

home_games <- shots |>
  distinct(game_id, opponent, pp_score, opp_score, win_loss,
           opponent_rank, ranking_group) |>
  left_join(game_dates, by = "game_id") |>
  mutate(
    margin = abs(pp_score - opp_score),
    date_label = format(game_date, "%b %d"),
    ranking_label = if_else(is.na(opponent_rank),
                            "Unranked",
                            paste0("#", opponent_rank)),
    result_label = paste0(win_loss, " ", pp_score, "-", opp_score),
    margin_label = if_else(win_loss == "W",
                           paste0("Won by ", margin),
                           paste0("Lost by ", margin))
  ) |>
  arrange(game_date)

home_total_games <- n_distinct(home_games$game_id)
home_total_shots <- nrow(shots)
home_wins <- sum(home_games$win_loss == "W")
home_losses <- sum(home_games$win_loss == "L")

shooter_choices <- shots |>
  distinct(shooter) |>
  mutate(num = suppressWarnings(as.numeric(shooter))) |>
  arrange(is.na(num), num) |>
  pull(shooter)

shot_zone_choices <- c(as.character(1:8), "Half-court", "Unsure", "N/A")
shot_zone_choices <- shot_zone_choices[
  shot_zone_choices %in% unique(shots$shot_zone)
]

individual_opponents <- sort(unique(shots$opponent))

opponent_choices <- list(
  "Opponent Groups" = c(
    "All Opponents" = "__ALL__",
    "Top 10" = "__TOP10__",
    "11–25" = "__11_25__",
    "Unranked" = "__UNRANKED__"),
  
  "Individual Opponents" = setNames(
    individual_opponents,
    individual_opponents)
)

opponent_group_values <- c("__ALL__", "__TOP10__", "__11_25__", "__UNRANKED__" )

game_breakdowns <- list(
  "Basic" = c(
    "Overall" = "none",
    "Player" = "shooter",
    "Situation" = "advantage",
    "Shot Zone" = "shot_zone",
    "Cage Side" = "cage_side",
    "Shooting Location" = "location"
  ),
  "Shot Details" = c(
    "Shot Type" = "shot_type",
    "Shot Direction + Type" = "shot_combo",
    "Shot Prep" = "shot_prep",
    "Defense" = "defense"
  )
)

breakdown_names <- c(
  shooter = "Player",
  advantage = "Situation",
  shot_zone = "Shot Zone",
  shot_type = "Shot Type",
  shot_combo = "Shot Direction + Type",
  shot_prep = "Shot Prep",
  defense = "Defense",
  cage_side = "Cage Side",
  opponent = "Opponent"
)

metric_card <- function(label, id) {
  div(
    class = "metric-card",
    div(class = "metric-label", label),
    div(class = "metric-value", textOutput(id, inline = TRUE))
  )
}

stat_card <- function(label, value) {
  div(
    class = "metric-card",
    div(class = "metric-label", label),
    div(class = "metric-value", value)
  )
}

definition <- function(title, text) {
  div(
    class = "quick-definition",
    div(class = "quick-definition-title", title),
    div(class = "quick-definition-text", text)
  )
}

app_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  bg = "#f6f8fa",
  fg = "#263442",
  primary = "#0057B8"
)

ui <- navbarPage(
  id = "main_nav",
  title = "PPWWP Shot Analysis",
  selected = "home",
  theme = app_theme,
  
  header = tags$head(
    includeCSS("style/style.css"),
    tags$script(HTML("
      $(document).on('click', '.navbar-brand', function(e) {
        e.preventDefault();
        Shiny.setInputValue('brand_home_click', Date.now(),
                            {priority: 'event'});
      });
    ")
    )
  ),
  
  tabPanel(
    "Home",
    value = "home",
    
    div(
      class = "page-wrap",
      
      div(
        class = "home-hero",
        h1("PPWWP 2026 Shot Analysis"),
        p("This dashboard analyzes Pomona-Pitzer Women's Water Polo shooting performance using 18 selected games from the 2026 season. The dataset has 502 observations, with each observation marking one shot attempt. The dataset combines already recorded information from Hudl Sportscode with additional shot characteristics I manually coded from game film."),
        br(),
        p("The dashboard is designed to make this detailed shot analysis easier to explore using filters such as game number, opponent, player, situation, shooting location, shot type, preparation, defensive pressure, and other shot characteristics.")
      ),
      
      fluidRow(
        column(3, stat_card("Games Analyzed", home_total_games)),
        column(3, stat_card("Shots", home_total_shots)),
        column(3, stat_card("Wins", home_wins)),
        column(3, stat_card("Losses", home_losses))
      ),
      
      div(
        class = "home-section",
        h3("About the Data"),
        
        div(
          class = "content-card",
          p("The dataset includes 14 games against 12 ranked opponents, according to the final 2026 CWPA Top 25, and four games against Pomona-Pitzer's (PP) rival Claremont-Mudd-Scripps (CMS). These games were picked to focus specifically on games played against nationally ranked opponents, per the PPWWP coaching staff's request."),
          p("Opponent rankings throughout the dashboard are sourced from the final 2026 CWPA national rankings."),
          
          div(
            class = "home-note",
            strong("Important note: "),
            "This sample does not encompass PPWWP's full 2026 season. The NCAA Division III Championship game against CMS is not included in the dataset. Results in this dashboard describe only the 18 selected games rather than the team's entire season."
          ),
          
          div(
            class = "home-note",
            strong("Goal definition note: "),
            "There are three shots that entered the cage during a live play but were not counted in the official score due to a late referee call. These shots are still included because they are still relevant to the analysis. The dashboard allows users to choose between All Goals and Official Goals."
          )
        )
      ),
      
      div(
        class = "home-section",
        h3("Selected Games"),
        p(class = "section-subtitle",
          "Games selected to be in the shot-analysis dataset, game schedule timeline, opponent ranking, and resulting box score."),
        
        div(
          class = "timeline",
          
          lapply(seq_len(nrow(home_games)), function(i) {
            div(
              class = "timeline-item",
              
              div(class = "timeline-dot"),
              
              div(
                class = "timeline-card",
                
                div(
                  class = "timeline-top",
                  div(
                    div(class = "timeline-date",
                        home_games$date_label[i]),
                    div(class = "timeline-opponent",
                        home_games$opponent[i])
                  ),
                  
                  div(
                    class = ifelse(
                      home_games$win_loss[i] == "W",
                      "result-badge result-win",
                      "result-badge result-loss"
                    ),
                    home_games$result_label[i]
                  )
                ),
                
                div(
                  class = "timeline-details",
                  paste0(
                    "Final CWPA ranking: ",
                    home_games$ranking_label[i],
                    " • ",
                    home_games$margin_label[i]
                  )
                )
              )
            )
          })
        )
      ),
      
      div(
        class = "home-section",
        h3("Definitions"),
        
        div(
          class = "content-card",
          
          definition(
            "All Goals",
            "All shots that went in the cage, including goals that referees did not count due to late calls."
          ),
          
          definition(
            "Official Goals",
            "Shots that resulted in a goal and were counted in the official box score."
          ),
          
          definition(
            "Final CWPA Ranking",
            "The opponent's ranking in the final 2026 CWPA national Top 25 poll. CMS is treated as unranked because they were not included in the final national Top 25."
          ),
          
          definition(
            "Score Differential",
            "The absolute difference between Pomona-Pitzer's final score and the opponent's final score."
          ),
          
          definition(
            "Near-side",
            "A shot aimed toward the side of the goal closest to the shooter's side of the pool."
          ),
          
          definition(
            "Cross-cage",
            "A shot aimed across the cage toward the side opposite the shooter's position."
          ),
          
          definition(
            "6v5",
            "Pomona-Pitzer has an offensive possession with a one-player advantage."
          ),
          
          definition(
            "7v6",
            "Pomona-Pitzer has an offensive possession with an extra player after pulling the goalkeeper."
          )
        )
      )
    )
  ),
  
  tabPanel(
    "Game Analysis",
    
    div(
      class = "page-wrap",
      
      div(
        class = "page-heading",
        h2("Game Analysis"),
        p("Analysis of shooting performance across all games, wins, or losses")
      ),
      
      fluidRow(
        column(
          3,
          
          div(
            class = "filter-card",
            
            div(class = "filter-title", "Games"),
            
            selectInput(
              "game_scope",
              NULL,
              c(
                "All Games" = "All",
                "Wins" = "W",
                "Losses" = "L"
              ),
              "All"
            ),
            
            conditionalPanel(
              "input.game_scope == 'All'",
              
              sliderInput(
                "game_margin",
                "Score Differential",
                0,
                max(shots$game_margin),
                c(0, max(shots$game_margin)),
                step = 1
              ),
              
              p(
                class = "margin-note",
                "Ex. 0-4 means games with a score differential of 4 goals or less"
              )
            ),
            
            hr(),
            
            div(class = "filter-title", "Shot Filters"),
            
            selectInput(
              "game_shooter",
              "Player",
              c("All", shooter_choices),
              "All"
            ),
            
            selectInput(
              "game_advantage",
              "Situation",
              c("All", "even", "6v5", "7v6", "penalty"),
              "All"
            ),
            
            selectInput(
              "game_zone",
              "Shot Zone",
              c("All", shot_zone_choices),
              "All"
            ),
            
            tags$details(
              tags$summary("More filters"),
              
              selectInput(
                "game_shot_type",
                "Shot Type",
                c("All", sort(unique(shots$shot_type))),
                "All"
              ),
              
              selectInput(
                "game_shot_prep",
                "Shot Prep",
                c("All", sort(unique(shots$shot_prep))),
                "All"
              ),
              
              selectInput(
                "game_defense",
                "Defense",
                c("All", sort(unique(shots$defense))),
                "All"
              ),
              
              selectInput(
                "game_cage_side",
                "Cage Side",
                c("All", "Near-side", "Cross-cage", "Center"),
                "All"
              )
            ),
            hr(),
            
            
            div(class = "filter-title", "Goal Definition"),
            
            radioButtons(
              "game_goal_definition",
              NULL,
              c(
                "All Goals" = "goal",
                "Official Goals" = "official_goal"
              ),
              "goal"
            ),
            
            actionButton(
              "reset_game",
              "Reset Filters",
              class = "btn-light reset-button"
            ),
            
            uiOutput("game_selection_note")
          )
        ),
        
        column(
          9,
          
          fluidRow(
            column(3, metric_card("Games", "game_count")),
            column(3, metric_card("Average Shots / Game",
                                  "game_avg_shots")),
            column(3, metric_card("Average Goals / Game",
                                  "game_avg_goals")),
            column(3, metric_card("Average Shooting % / Game",
                                  "game_avg_pct"))
          ),
          
          p(
            class = "metric-note",
            "Average shots and goals include all selected games. Average shooting percentage only includes games where at least one shot matches the selected filters. The chart percentage uses all selected shots combined."
          ),
          
          div(
            class = "chart-card",
            
            fluidRow(
              column(
                7,
                div(
                  class = "analysis-title",
                  textOutput("game_chart_title", inline = TRUE)
                ),
                div(
                  class = "analysis-subtitle",
                  textOutput("game_context", inline = TRUE)
                )
              ),
              
              column(
                5,
                selectInput(
                  "game_breakdown",
                  "Shooting Percentage By",
                  game_breakdowns,
                  "none"
                )
              )
            ),
            
            plotOutput("game_plot", height = "510px"),
            uiOutput("game_breakdown_note"),
            uiOutput("game_shot_reference")
          )
        )
      )
    )
  ),
  
  tabPanel(
    "Opponent Analysis",
    
    div(
      class = "page-wrap",
      
      div(
        class = "page-heading",
        h2("Opponent Analysis"),
        p("Shot analysis of opponents by ranking groups or individual teams")
      ),
      
      div(
        class = "filter-card",
        
        fluidRow(
          column(
            5,
            selectInput(
              "opp_select",
              "Opponent Group or Team",
              opponent_choices,
              "__ALL__"
            )
          ),
          
          column(
            4,
            uiOutput("opp_breakdown_ui")
          ),
          
          column(
            3,
            radioButtons(
              "opp_goal_definition",
              "Goal Definition",
              c(
                "All Goals" = "goal",
                "Official Goals" = "official_goal"
              ),
              "goal"
            )
          )
        ),
        
        uiOutput("opp_selection_note"),
        uiOutput("opp_game_ui")
      ),
      
      fluidRow(
        column(3, metric_card("Games", "opp_games")),
        column(3, metric_card("Shots", "opp_shots")),
        column(3, metric_card("Goals", "opp_goals")),
        column(3, metric_card("Shooting %", "opp_pct"))
      ),
      
      div(
        class = "chart-card",
        
        div(
          class = "analysis-title",
          textOutput("opp_chart_title", inline = TRUE)
        ),
        
        div(
          class = "analysis-subtitle",
          textOutput("opp_context", inline = TRUE)
        ),
        
        plotOutput("opp_plot", height = "510px"),
        uiOutput("opp_breakdown_note"),
        uiOutput("opp_shot_reference")
      )
    )
  ),
  
  tabPanel(
    "Dataset",
    
    div(
      class = "page-wrap",
      
      div(
        class = "page-heading",
        h2("Dataset"),
        p("Shot-level dataset used in analysis. This table shows all 502 shot attempts and does not change based on filters used on the other pages.")
      ),
      
      div(
        class = "content-card",
        downloadButton(
          "download_dataset",
          "Download Full Dataset"
        ),
        br(),
        br(),
        DTOutput("shot_table")
      )
    )
  ),
  
  tabPanel(
    "Definitions & Shot Map References",
    
    div(
      class = "page-wrap",
      
      div(
        class = "page-heading",
        h2("Definitions & Shot Map"),
        p("Definitions and references for the variables and coding used and mentioned throughout the dashboard")
      ),
      
      fluidRow(
        column(
          5,
          
          div(
            class = "content-card",
            
            definition(
              "All Goals",
              "All shots that resulted in a goal, including goals that officials did not count"
            ),
            
            definition(
              "Official Goals",
              "Shots that resulted in a goal that officials counted"
            ),
            
            definition(
              "Score Differential",
              "The absolute difference between Pomona-Pitzer's final score and the opponent's final score"
            ),
            
            definition(
              "Near-side",
              "A shot aimed towards the side of the goal closest to the shooter's side of the pool."
            ),
            
            definition(
              "Cross-cage",
              "A shot aimed across the cage toward the side opposite the shooter's position."
            ),
            
            definition(
              "Center-cage",
              "A shot aimed toward the center of the goal."
            ),
            
            definition(
              "Shot Direction + Type",
              "Combines whether the shot was Near-side or Cross-cage with whether the shot was Direct, Skip, or Lob."
            ),
            
            definition("Even", "A standard 7on7 possession"),
            
            definition(
              "6v5",
              "Pomona-Pitzer has an offensive possession with a one-player advantage."
            ),
            
            definition(
              "7v6",
              "Pomona-Pitzer has an offensive possession with an extra player (the goalkeeper pulled)"
            ),
            
            definition(
              "Open",
              "The shooter has no meaningful defense that impacts their shot."
            ),
            
            definition(
              "Pressured",
              "The shooter is actively pressured by an opponent"
            ),
            
            definition(
              "Dropped Back",
              "The defender is not actively pressuring the shooter and is dropped back"
            )
          )
        ),
        
        column(
          7,
          
          div(
            class = "content-card",
            
            h4("Shot Zone Map"),
            tags$img(
              src = "visualizations/shot_zones.png",
              class = "map-image"
            ),
            
            hr(),
            
            h4("Goal Target Map"),
            tags$img(
              src = "visualizations/goal_location.png",
              class = "map-image"
            )
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$brand_home_click, {
    updateNavbarPage(session, "main_nav", selected = "home")
  })
  
  shot_reference <- function(view) {
    
    if (view == "shot_zone") {
      return(
        div(
          class = "shot-reference",
          h4("Shot Zone Reference"),
          p("Shot zones refer to the position where the shot was taken."),
          tags$img(
            src = "visualizations/shot_zones.png",
            class = "map-image"
          )
        )
      )
    }
    
    if (view == "location") {
      return(
        div(
          class = "shot-reference",
          
          h4("Shooting Location Reference"),
          
          p("Shooting location compares where the shot was taken with whether it was aimed near-side, cross-cage, or center-cage."),
          
          fluidRow(
            column(
              6,
              h5("Shot Zone"),
              tags$img(
                src = "visualizations/shot_zones.png",
                class = "map-image"
              )
            ),
            
            column(
              6,
              h5("Goal Target"),
              tags$img(
                src = "visualizations/goal_location.png",
                class = "map-image"
              )
            )
          )
        )
      )
    }
    
    NULL
  }
  
  breakdown_note <- function(view) {
    
    if (view == "location") {
      return(
        p(
          class = "metric-note",
          "This graph only uses shots from Zones 1–8 where the shot direction was known."
        )
      )
    }
    
    if (view %in% c(
      "shot_zone", "shot_type", "shot_combo",
      "shot_prep", "defense", "cage_side"
    )) {
      return(
        p(
          class = "metric-note",
          "N/A and Unsure are left out of this graph."
        )
      )
    }
    
    NULL
  }
  
  make_pct_plot <- function(data, variable, goal_var) {
    
    validate(
      need(
        nrow(data) > 0,
        "No shots match these selections."
      )
    )
    
    if (variable == "none") {
      
      plot_data <- data |>
        summarise(
          category = "Overall",
          shots = n(),
          goals = sum(.data[[goal_var]], na.rm = TRUE),
          pct = goals / shots
        )
      
    } else {
      
      plot_data <- data |>
        filter(
          !is.na(.data[[variable]]),
          !.data[[variable]] %in% c("N/A", "Unsure")
        ) |>
        group_by(category = .data[[variable]]) |>
        summarise(
          shots = n(),
          goals = sum(.data[[goal_var]], na.rm = TRUE),
          pct = goals / shots,
          .groups = "drop"
        )
    }
    
    validate(
      need(
        nrow(plot_data) > 0,
        "No shots match these selections."
      )
    )
    
    if (variable == "shot_zone") {
      levels <- c(as.character(1:8), "Half-court")
      plot_data$category <- factor(
        plot_data$category,
        levels = levels[levels %in% plot_data$category]
      )
    } else if (variable == "shooter") {
      levels <- plot_data |>
        mutate(num = suppressWarnings(as.numeric(category))) |>
        arrange(is.na(num), num) |>
        pull(category)
      
      plot_data$category <- factor(
        plot_data$category,
        levels = levels
      )
    } else {
      plot_data$category <- fct_reorder(
        plot_data$category,
        plot_data$pct
      )
    }
    
    ggplot(
      plot_data,
      aes(category, pct * 100)
    ) +
      geom_col(
        width = .65,
        fill = "#0057B8"
      ) +
      geom_text(
        aes(
          label = paste0(
            round(pct * 100, 1),
            "%\n(",
            goals,
            "/",
            shots,
            ")"
          )
        ),
        vjust = -.35,
        size = 4
      ) +
      scale_y_continuous(
        limits = c(0, 115),
        breaks = seq(0, 100, 20)
      ) +
      labs(
        x = NULL,
        y = "Shooting Percentage (%)"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(
          color = "#3f4b55"
        )
      )
  }
  
  make_location_plot <- function(data, goal_var) {
    
    plot_data <- data |>
      filter(
        shot_zone %in% as.character(1:8),
        cage_side %in%
          c("Near-side", "Cross-cage", "Center")
      ) |>
      group_by(shot_zone, cage_side) |>
      summarise(
        shots = n(),
        goals = sum(.data[[goal_var]], na.rm = TRUE),
        pct = goals / shots,
        .groups = "drop"
      ) |>
      mutate(
        shot_zone = factor(
          shot_zone,
          levels = as.character(1:8)
        )
      )
    
    validate(
      need(
        nrow(plot_data) > 0,
        "No shots match these selections."
      )
    )
    
    ggplot(
      plot_data,
      aes(
        shot_zone,
        pct * 100,
        fill = cage_side
      )
    ) +
      geom_col(
        position = "dodge",
        width = .7
      ) +
      geom_text(
        aes(
          label = paste0(
            round(pct * 100, 1),
            "%\n(",
            goals,
            "/",
            shots,
            ")"
          )
        ),
        position = position_dodge(.9),
        vjust = -.4,
        size = 3
      ) +
      scale_y_continuous(
        limits = c(0, 115),
        breaks = seq(0, 100, 20)
      ) +
      labs(
        x = "Shot Zone",
        y = "Shooting Percentage (%)",
        fill = "Shot Direction"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        legend.position = "top",
        panel.grid.minor = element_blank()
      )
  }
  
  game_base <- reactive({
    
    data <- shots
    
    if (input$game_scope == "W") {
      data <- filter(data, win_loss == "W")
    }
    
    if (input$game_scope == "L") {
      data <- filter(data, win_loss == "L")
    }
    
    if (input$game_scope == "All") {
      data <- filter(
        data,
        game_margin >= input$game_margin[1],
        game_margin <= input$game_margin[2]
      )
    }
    
    data
  })
  
  output$game_selection_note <- renderUI({
    
    games <- game_base() |>
      distinct(
        game_id,
        opponent,
        pp_score,
        opp_score,
        win_loss
      ) |>
      mutate(
        num = as.numeric(
          str_remove(game_id, "GM")
        ),
        label = paste0(
          opponent,
          " (",
          win_loss,
          " ",
          pp_score,
          "-",
          opp_score,
          ")"
        )
      ) |>
      arrange(num)
    
    if (nrow(games) == 0) {
      return(
        div(
          class = "selection-note",
          "No games match these selections."
        )
      )
    }
    
    div(
      class = "selection-note",
      strong("Included games: "),
      paste(
        games$label,
        collapse = ", "
      )
    )
  })
  
  game_data <- reactive({
    
    data <- game_base()
    
    if (input$game_shooter != "All") {
      data <- filter(
        data,
        shooter == input$game_shooter
      )
    }
    
    if (input$game_advantage != "All") {
      data <- filter(
        data,
        advantage == input$game_advantage
      )
    }
    
    if (input$game_zone != "All") {
      data <- filter(
        data,
        shot_zone == input$game_zone
      )
    }
    
    if (input$game_shot_type != "All") {
      data <- filter(
        data,
        shot_type == input$game_shot_type
      )
    }
    
    if (input$game_shot_prep != "All") {
      data <- filter(
        data,
        shot_prep == input$game_shot_prep
      )
    }
    
    if (input$game_defense != "All") {
      data <- filter(
        data,
        defense == input$game_defense
      )
    }
    
    if (input$game_cage_side != "All") {
      data <- filter(
        data,
        cage_side == input$game_cage_side
      )
    }
    
    data
  })
  
  game_summary <- reactive({
    
    all_games <- game_base() |>
      distinct(game_id)
    
    filtered <- game_data() |>
      group_by(game_id) |>
      summarise(
        shots = n(),
        goals = sum(
          .data[[input$game_goal_definition]],
          na.rm = TRUE
        ),
        .groups = "drop"
      )
    
    all_games |>
      left_join(filtered, by = "game_id") |>
      mutate(
        shots = replace_na(shots, 0),
        goals = replace_na(goals, 0),
        pct = if_else(
          shots > 0,
          goals / shots,
          NA_real_
        )
      )
  })
  
  observeEvent(input$reset_game, {
    
    updateSelectInput(
      session,
      "game_scope",
      selected = "All"
    )
    
    updateSliderInput(
      session,
      "game_margin",
      value = c(
        0,
        max(shots$game_margin)
      )
    )
    
    updateSelectInput(
      session,
      "game_shooter",
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "game_advantage",
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "game_zone",
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "game_shot_type",
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "game_shot_prep",
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "game_defense",
      selected = "All"
    )
    
    updateSelectInput(
      session,
      "game_cage_side",
      selected = "All"
    )
    
    updateRadioButtons(
      session,
      "game_goal_definition",
      selected = "goal"
    )
    
    updateSelectInput(
      session,
      "game_breakdown",
      selected = "none"
    )
  })
  
  output$game_count <- renderText(
    n_distinct(
      game_base()$game_id
    )
  )
  
  output$game_avg_shots <- renderText({
    round(
      mean(
        game_summary()$shots
      ),
      1
    )
  })
  
  output$game_avg_goals <- renderText({
    round(
      mean(
        game_summary()$goals
      ),
      1
    )
  })
  
  output$game_avg_pct <- renderText({
    
    x <- game_summary()$pct
    
    if (all(is.na(x))) {
      return("N/A")
    }
    
    paste0(
      round(
        mean(
          x,
          na.rm = TRUE
        ) * 100,
        1
      ),
      "%"
    )
  })
  
  output$game_chart_title <- renderText({
    
    if (input$game_breakdown == "none") {
      return(
        "Overall Shooting Percentage"
      )
    }
    
    if (input$game_breakdown == "location") {
      return(
        "Shooting Percentage by Shooting Location"
      )
    }
    
    paste0(
      "Shooting Percentage by ",
      breakdown_names[
        input$game_breakdown
      ]
    )
  })
  
  output$game_context <- renderText({
    
    data <- game_data()
    games <- n_distinct(
      game_base()$game_id
    )
    
    if (nrow(data) == 0) {
      return(
        paste(
          games,
          "games • No shots match the selected shot filters"
        )
      )
    }
    
    goals <- sum(
      data[[
        input$game_goal_definition
      ]],
      na.rm = TRUE
    )
    
    paste0(
      games,
      ifelse(games == 1, " game", " games"),
      " • ",
      nrow(data),
      " shots • ",
      goals,
      ifelse(goals == 1, " goal", " goals"),
      " • ",
      round(
        goals / nrow(data) * 100,
        1
      ),
      "% across selected shots"
    )
  })
  
  output$game_plot <- renderPlot({
    
    if (input$game_breakdown == "location") {
      make_location_plot(
        game_data(),
        input$game_goal_definition
      )
    } else {
      make_pct_plot(
        game_data(),
        input$game_breakdown,
        input$game_goal_definition
      )
    }
  })
  
  output$game_breakdown_note <- renderUI(
    breakdown_note(
      input$game_breakdown
    )
  )
  
  output$game_shot_reference <- renderUI(
    shot_reference(
      input$game_breakdown
    )
  )
  
  is_opponent_group <- reactive(
    input$opp_select %in%
      opponent_group_values
  )
  
  opponent_data <- reactive({
    
    data <- shots
    
    if (input$opp_select == "__TOP10__") {
      data <- filter(
        data,
        ranking_group == "Top 10"
      )
    } else if (
      input$opp_select == "__11_25__"
    ) {
      data <- filter(
        data,
        ranking_group == "11-25"
      )
    } else if (
      input$opp_select == "__UNRANKED__"
    ) {
      data <- filter(
        data,
        ranking_group == "Unranked"
      )
    } else if (
      input$opp_select != "__ALL__"
    ) {
      data <- filter(
        data,
        opponent == input$opp_select
      )
    }
    
    if (
      !is_opponent_group() &&
      !is.null(input$opp_game) &&
      input$opp_game != "All"
    ) {
      data <- filter(
        data,
        game_id == input$opp_game
      )
    }
    
    data
  })
  
  output$opp_selection_note <- renderUI({
    
    if (input$opp_select == "__ALL__") {
      return(
        div(
          class = "selection-note",
          paste0(
            "Includes all ",
            n_distinct(shots$opponent),
            " opponents in the dataset."
          )
        )
      )
    }
    
    if (
      input$opp_select %in%
      c(
        "__TOP10__",
        "__11_25__",
        "__UNRANKED__"
      )
    ) {
      
      group <- case_when(
        input$opp_select == "__TOP10__" ~
          "Top 10",
        input$opp_select == "__11_25__" ~
          "11-25",
        TRUE ~
          "Unranked"
      )
      
      teams <- shots |>
        filter(
          ranking_group == group
        ) |>
        distinct(
          opponent,
          opponent_rank
        ) |>
        arrange(
          opponent_rank,
          opponent
        ) |>
        mutate(
          label = if_else(
            is.na(opponent_rank),
            opponent,
            paste0(
              opponent,
              " (#",
              opponent_rank,
              ")"
            )
          )
        )
      
      return(
        div(
          class = "selection-note",
          strong("Included teams: "),
          paste(
            teams$label,
            collapse = ", "
          )
        )
      )
    }
    
    ranking <- shots |>
      filter(
        opponent ==
          input$opp_select
      ) |>
      pull(opponent_rank) |>
      unique()
    
    div(
      class = "selection-note",
      strong("Final ranking: "),
      ifelse(
        all(is.na(ranking)),
        "Unranked",
        paste0(
          "#",
          ranking[1]
        )
      )
    )
  })
  
  output$opp_breakdown_ui <- renderUI({
    
    choices <- c(
      "Overall" = "none",
      "Player" = "shooter",
      "Situation" = "advantage",
      "Shot Zone" = "shot_zone",
      "Shooting Location" = "location",
      "Shot Type" = "shot_type",
      "Shot Direction + Type" = "shot_combo",
      "Shot Prep" = "shot_prep",
      "Defense" = "defense",
      "Cage Side" = "cage_side"
    )
    
    if (is_opponent_group()) {
      choices <- append(
        choices,
        c("Opponent" = "opponent"),
        after = 1
      )
    }
    
    selectInput(
      "opp_breakdown",
      "Shooting Percentage By",
      choices,
      "none"
    )
  })
  
  output$opp_game_ui <- renderUI({
    
    if (is_opponent_group()) {
      return(NULL)
    }
    
    games <- shots |>
      filter(
        opponent ==
          input$opp_select
      ) |>
      distinct(
        game_id,
        pp_score,
        opp_score,
        win_loss
      )
    
    if (nrow(games) <= 1) {
      return(NULL)
    }
    
    games <- games |>
      mutate(
        label = paste0(
          game_id,
          " · ",
          win_loss,
          " ",
          pp_score,
          "-",
          opp_score
        )
      )
    
    radioButtons(
      "opp_game",
      "Game",
      c(
        "All Games" = "All",
        setNames(
          games$game_id,
          games$label
        )
      ),
      "All",
      inline = TRUE
    )
  })
  
  output$opp_games <- renderText(
    n_distinct(
      opponent_data()$game_id
    )
  )
  
  output$opp_shots <- renderText(
    nrow(
      opponent_data()
    )
  )
  
  output$opp_goals <- renderText({
    sum(
      opponent_data()[[
        input$opp_goal_definition
      ]],
      na.rm = TRUE
    )
  })
  
  output$opp_pct <- renderText({
    
    data <- opponent_data()
    
    if (nrow(data) == 0) {
      return("N/A")
    }
    
    goals <- sum(
      data[[
        input$opp_goal_definition
      ]],
      na.rm = TRUE
    )
    
    paste0(
      round(
        goals / nrow(data) * 100,
        1
      ),
      "%"
    )
  })
  
  output$opp_chart_title <- renderText({
    
    if (input$opp_breakdown == "none") {
      return(
        "Overall Shooting Percentage"
      )
    }
    
    if (input$opp_breakdown == "location") {
      return(
        "Shooting Percentage by Shooting Location"
      )
    }
    
    paste0(
      "Shooting Percentage by ",
      breakdown_names[
        input$opp_breakdown
      ]
    )
  })
  
  output$opp_context <- renderText({
    
    data <- opponent_data()
    
    if (nrow(data) == 0) {
      return(
        "No shots match these selections."
      )
    }
    
    goals <- sum(
      data[[
        input$opp_goal_definition
      ]],
      na.rm = TRUE
    )
    
    games <- n_distinct(
      data$game_id
    )
    
    paste0(
      games,
      ifelse(
        games == 1,
        " game",
        " games"
      ),
      " • ",
      nrow(data),
      " shots • ",
      goals,
      ifelse(
        goals == 1,
        " goal",
        " goals"
      ),
      " • ",
      round(
        goals / nrow(data) * 100,
        1
      ),
      "% overall shooting"
    )
  })
  
  output$opp_plot <- renderPlot({
    
    if (input$opp_breakdown == "location") {
      make_location_plot( opponent_data(), input$opp_goal_definition)
    } else {
      make_pct_plot( opponent_data(), input$opp_breakdown, input$opp_goal_definition)
    }
  })
  
  output$opp_breakdown_note <- renderUI(
    breakdown_note(input$opp_breakdown)
  )
  
  output$opp_shot_reference <- renderUI(
    shot_reference(input$opp_breakdown)
  )
  
  output$shot_table <- renderDT({
    
    table <- shots |>
      mutate(
        `All Goal` =
          if_else(
            goal == 1,
            "Yes",
            "No" 
            ),
        `Official Goal` =
          if_else(
            official_goal == 1,
            "Yes",
            "No" )
        ) |>
      select(
        game_id,
        opponent,
        shooter,
        advantage,
        shot_zone,
        shot_type,
        shot_combo,
        shot_prep,
        target_loc,
        cage_side,
        defense,
        result,
        `All Goal`,
        `Official Goal` ) |>
      rename(
        Game = game_id,
        Opponent = opponent,
        Player = shooter,
        Situation = advantage,
        `Shot Zone` = shot_zone,
        `Shot Type` = shot_type,
        `Shot Direction + Type` = shot_combo,
        `Shot Prep` = shot_prep,
        `Target Location` = target_loc,
        `Cage Side` = cage_side,
        Defense = defense,
        Result = result )
    
    datatable(
      table,
      rownames = FALSE,
      class = "stripe hover",
      options = list(
        searching = FALSE,
        lengthChange = FALSE,
        pageLength = 15,
        scrollX = TRUE,
        dom = "tip")
    )
  })
  
  output$download_dataset <- downloadHandler(
    filename = function() {
      "ppwwp_shots_2026.csv"
    },
    content = function(file) {
      write_csv(
        shots,
        file )
    }
  )
}

shinyApp(ui, server)