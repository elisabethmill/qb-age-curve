library(shiny)
library(dplyr)
library(nflreadr)
library(ranger)
library(stringr)
library(purrr)
library(corrplot)
library(lubridate)
library(ggplot2)
library(tidyr)
library(treecomp)
library(DT)
library(plotly)
library(scales)

bundle <- readRDS("Data/model_bundle.rds")

data <- bundle$data
recent_data <- bundle$recent_data
similarities_2025 <- bundle$similarities_2025
rf <- bundle$rf
best_param <- bundle$best_param

# add next-season games to historical data
games_next_lookup <- data %>%
  select(player_display_name, season, games) %>%
  distinct() %>%
  transmute(
    player_display_name,
    season = season - 1,
    games_next = games
  )

data <- data %>%
  left_join(games_next_lookup, by = c("player_display_name", "season"))

# keep recent_data compatible even if next-season games do not exist yet
if (!"games_next" %in% names(recent_data)) {
  recent_data <- recent_data %>%
    mutate(games_next = NA_real_)
}

build_similarity_df_original <- function(similarity_matrix, newdata, refdata, target_name, year, top_n = 10) {
  idx <- which(newdata$player_display_name == target_name & newdata$season == year)
  if (length(idx) == 0) return(data.frame())
  idx <- idx[1]
  
  sim_scores <- similarity_matrix[idx, ]
  pred <- newdata$rf_prediction[idx]
  
  data.frame(
    Player = refdata$player_display_name,
    Season = refdata$season,
    Team = refdata$recent_team,
    Age = refdata$age,
    Games = refdata$games,
    Similarity = as.numeric(sim_scores),
    Comp_QBR = refdata$qbr,
    Comp_Next_QBR = refdata$y_next,
    row.names = NULL
  ) %>%
    filter(Similarity > 0) %>%
    arrange(desc(Similarity)) %>%
    mutate(
      Similarity_Percentage = round(100 * Similarity, 2),
      Predicted_Next_QBR = pred
    ) %>%
    select(
      Player,
      Season,
      Team,
      Age,
      Games,
      Similarity_Percentage,
      Comp_QBR,
      Comp_Next_QBR
    ) %>%
    slice_head(n = top_n)
}

build_similarity_df_hist <- function(holdout_season, target_name, top_n = 10) {
  train <- data %>%
    filter(season != holdout_season) %>%
    filter(
      !is.na(y_next),
      !is.na(qbr),
      !is.na(qb_plays),
      !is.na(pass_epa_rate),
      !is.na(rush_epa_rate),
      !is.na(rush_share),
      !is.na(age),
      !is.na(sack_rate),
      !is.na(recv_core_xyac_epa_pt),
      !is.na(oc_change),
      !is.na(hc_change)
    )
  
  test <- data %>%
    filter(season == holdout_season) %>%
    filter(
      !is.na(qbr),
      !is.na(qb_plays),
      !is.na(pass_epa_rate),
      !is.na(rush_epa_rate),
      !is.na(rush_share),
      !is.na(age),
      !is.na(sack_rate),
      !is.na(recv_core_xyac_epa_pt),
      !is.na(oc_change),
      !is.na(hc_change)
    )
  
  if (nrow(train) == 0 || nrow(test) == 0) {
    return(list(table = data.frame(), pred = NA_real_))
  }
  
  rf_holdout <- ranger(
    y_next ~ qbr + qb_plays + pass_epa_rate + rush_epa_rate + rush_share +
      age + sack_rate + recv_core_xyac_epa_pt + oc_change + hc_change,
    data = train,
    num.trees = 1000,
    importance = "permutation",
    seed = 123,
    keep.inbag = TRUE,
    min.node.size = best_param$min.node.size,
    mtry = best_param$mtry,
    max.depth = best_param$max.depth
  )
  
  similarities <- treecomp::extract_similarity(rf_holdout, newdata = test, refdata = train)
  colnames(similarities) <- paste(train$player_display_name, train$season)
  rownames(similarities) <- paste(test$player_display_name, test$season)
  
  idx <- which(test$player_display_name == target_name & test$season == holdout_season)
  if (length(idx) == 0) {
    return(list(table = data.frame(), pred = NA_real_))
  }
  idx <- idx[1]
  
  pred <- predict(rf_holdout, data = test[idx, , drop = FALSE])$predictions[1]
  sim_scores <- similarities[idx, ]
  
  comp_table <- data.frame(
    Player = train$player_display_name,
    Season = train$season,
    Team = train$recent_team,
    Age = train$age,
    Games = train$games,
    Similarity = as.numeric(sim_scores),
    Comp_QBR = train$qbr,
    Comp_Next_QBR = train$y_next,
    row.names = NULL
  ) %>%
    filter(Similarity > 0) %>%
    arrange(desc(Similarity)) %>%
    mutate(
      Similarity_Percentage = round(100 * Similarity, 2)
    ) %>%
    select(Player, Season, Team, Age, Games, Similarity_Percentage, Comp_QBR, Comp_Next_QBR) %>%
    slice_head(n = top_n)
  
  list(table = comp_table, pred = pred)
}

get_selected_row <- function(season_value, player_name) {
  if (season_value == 2025) {
    recent_data %>% filter(player_display_name == player_name) %>% slice(1)
  } else {
    data %>% filter(season == season_value, player_display_name == player_name) %>% slice(1)
  }
}

get_comps <- function(season_value, player_name, top_n = 10) {
  if (season_value == 2025) {
    refdata_2025 <- data %>%
      filter(!is.na(y_next))
    
    comp_table <- build_similarity_df_original(
      similarity_matrix = similarities_2025,
      newdata = recent_data,
      refdata = refdata_2025,
      target_name = player_name,
      year = 2025,
      top_n = top_n
    )
    
    idx <- which(recent_data$player_display_name == player_name & recent_data$season == 2025)
    pred <- if (length(idx) > 0) recent_data$rf_prediction[idx[1]] else NA_real_
    
    list(table = comp_table, pred = pred)
  } else {
    build_similarity_df_hist(season_value, player_name, top_n = top_n)
  }
}

ui <- fluidPage(
  titlePanel("QB comps app"),
  
  sidebarLayout(
    sidebarPanel(
      width = 2,
      
      selectInput(
        "season",
        "Season",
        choices = unname(as.character(sort(unique(c(data$season, recent_data$season))))),
        selected = "2025"
      ),
      
      uiOutput("player_ui"),
      
      numericInput(
        "top_n",
        "Top comps to display",
        value = 10,
        min = 1,
        max = 25
      ),
      
      actionButton("fit_btn", "Show comps", width = "100%")
    ),
    
    mainPanel(
      width = 10,
      
      fluidRow(
        column(
          12,
          h2(textOutput("title_text"), style = "margin-top: 10px; margin-bottom: 8px;"),
          h4(textOutput("player_age"), style = "margin-top: 0px; margin-bottom: 18px; color: #444;")
        )
      ),
      
      fluidRow(
        column(
          4,
          div(
            style = "
              padding: 12px 16px;
              border: 1px solid #ddd;
              border-radius: 8px;
              background: #fafafa;
              min-height: 92px;
            ",
            div(strong(textOutput("label_current_qbr")), style = "margin-bottom: 8px; color: #333;"),
            div(textOutput("current_qbr"), style = "font-size: 20px; font-weight: 700;")
          )
        ),
        column(
          4,
          div(
            style = "
              padding: 12px 16px;
              border: 1px solid #ddd;
              border-radius: 8px;
              background: #fafafa;
              min-height: 92px;
            ",
            div(strong(textOutput("label_actual_next_qbr")), style = "margin-bottom: 8px; color: #333;"),
            div(textOutput("actual_next_qbr"), style = "font-size: 20px; font-weight: 700;")
          )
        ),
        column(
          4,
          div(
            style = "
              padding: 12px 16px;
              border: 1px solid #ddd;
              border-radius: 8px;
              background: #fafafa;
              min-height: 92px;
            ",
            div(strong(textOutput("label_predicted_next_qbr")), style = "margin-bottom: 8px; color: #333;"),
            div(textOutput("predicted_next_qbr"), style = "font-size: 20px; font-weight: 700;")
          )
        )
      ),
      
      br(),
      
      fluidRow(
        column(
          12,
          h4("Career QBR + Projection", style = "margin-bottom: 8px;"),
          plotlyOutput("career_plot", height = "285px")
        )
      ),
      
      br(),
      
      fluidRow(
        column(
          5,
          h4("Top comps", style = "margin-bottom: 10px;"),
          DTOutput("comps_table")
        ),
        column(
          7,
          h4("Comp outcomes", style = "margin-bottom: 10px;"),
          plotlyOutput("comp_scatter", height = "420px")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  output$player_ui <- renderUI({
    season_num <- as.integer(input$season)
    
    season_players <- if (season_num == 2025) {
      recent_data %>%
        arrange(player_display_name) %>%
        distinct(player_display_name) %>%
        pull(player_display_name)
    } else {
      data %>%
        filter(season == season_num) %>%
        arrange(player_display_name) %>%
        distinct(player_display_name) %>%
        pull(player_display_name)
    }
    
    selectInput("player", "Player", choices = unname(as.character(season_players)))
  })
  
  career_data <- reactive({
    req(input$player, input$season)
    
    season_num <- as.integer(input$season)
    player_name <- input$player
    
    hist_df <- data %>%
      filter(player_display_name == player_name) %>%
      select(season, qbr) %>%
      distinct() %>%
      filter(!is.na(qbr))
    
    recent_df <- recent_data %>%
      filter(player_display_name == player_name) %>%
      select(season, qbr) %>%
      distinct() %>%
      filter(!is.na(qbr))
    
    bind_rows(hist_df, recent_df) %>%
      arrange(season) %>%
      distinct(season, .keep_all = TRUE) %>%
      filter(season <= season_num) %>%
      arrange(season)
  })
  
  comp_result <- eventReactive(input$fit_btn, {
    req(input$season, input$player)
    get_comps(as.integer(input$season), input$player, input$top_n)
  })
  
  selected_row <- reactive({
    req(input$season, input$player)
    get_selected_row(as.integer(input$season), input$player)
  })
  
  output$title_text <- renderText({
    req(input$player, input$season)
    paste0(input$player, " — ", input$season, " season")
  })
  
  output$player_age <- renderText({
    row <- selected_row()
    if (nrow(row) == 0 || is.na(row$age[1])) return("")
    paste("Age:", row$age[1])
  })
  
  output$label_current_qbr <- renderText({
    row <- selected_row()
    if (nrow(row) == 0) return("")
    
    games <- if ("games" %in% names(row) && !is.na(row$games[1])) row$games[1] else NA_real_
    
    if (!is.na(games)) {
      paste0(input$season, " QBR (Games: ", games, ")")
    } else {
      paste0(input$season, " QBR")
    }
  })
  
  output$label_actual_next_qbr <- renderText({
    row <- selected_row()
    if (nrow(row) == 0) return("")
    
    next_year <- as.integer(input$season) + 1
    games_next <- if ("games_next" %in% names(row) && !is.na(row$games_next[1])) row$games_next[1] else NA_real_
    
    if (!is.na(games_next)) {
      paste0(next_year, " QBR (actual, Games: ", games_next, ")")
    } else {
      paste0(next_year, " QBR (actual)")
    }
  })
  
  output$label_predicted_next_qbr <- renderText({
    req(input$season)
    next_year <- as.integer(input$season) + 1
    paste0(next_year, " QBR (predicted)")
  })
  
  output$current_qbr <- renderText({
    row <- selected_row()
    if (nrow(row) == 0) return("")
    sprintf("%.1f", row$qbr[1])
  })
  
  output$actual_next_qbr <- renderText({
    row <- selected_row()
    if (nrow(row) == 0) return("")
    if (as.integer(input$season) == 2025 || !"y_next" %in% names(row) || is.na(row$y_next[1])) return("Not available")
    sprintf("%.1f", row$y_next[1])
  })
  
  output$predicted_next_qbr <- renderText({
    res <- comp_result()
    if (is.null(res) || is.na(res$pred)) return("")
    sprintf("%.1f", res$pred)
  })
  
  output$comps_table <- renderDT({
    res <- comp_result()
    if (is.null(res)) return(NULL)
    
    tbl <- res$table
    if (nrow(tbl) == 0) return(NULL)
    
    tbl <- tbl %>%
      mutate(
        Age = round(Age, 0),
        Similarity_Percentage = paste0(round(Similarity_Percentage, 2), "%"),
        Comp_QBR = round(Comp_QBR, 1),
        Comp_Next_QBR = round(Comp_Next_QBR, 1)
      )
    
    datatable(
      tbl,
      rownames = FALSE,
      escape = FALSE,
      options = list(
        dom = "t",
        paging = FALSE,
        ordering = FALSE,
        scrollY = "410px",
        scrollCollapse = TRUE
      ),
      colnames = c(
        "Player",
        "Season",
        "Team",
        "Age",
        "Games",
        "Similarity",
        "QBR",
        "QBR<sub>next</sub>"
      )
    )
  })
  
  output$comp_scatter <- renderPlotly({
    res <- comp_result()
    row <- selected_row()
    
    if (is.null(res) || nrow(res$table) == 0 || nrow(row) == 0) return(NULL)
    
    df <- res$table %>%
      mutate(
        hover_text = paste0(
          "<b>", Player, " (", Season, ")</b>",
          "<br>Games: ", Games,
          "<br>Similarity: ", round(Similarity_Percentage, 2), "%",
          "<br>Season QBR: ", round(Comp_QBR, 1),
          "<br>Next Season QBR: ", round(Comp_Next_QBR, 1)
        ),
        marker_size = scales::rescale(Similarity_Percentage, to = c(12, 30))
      )
    
    curr_qbr <- row$qbr[1]
    pred_qbr <- res$pred
    
    p <- plot_ly() %>%
      add_trace(
        data = df,
        type = "scatter",
        mode = "markers",
        x = ~Comp_QBR,
        y = ~Comp_Next_QBR,
        text = ~hover_text,
        hoverinfo = "text",
        marker = list(
          size = df$marker_size,
          color = "#2b8cbe",
          opacity = 0.75
        ),
        name = "Comps"
      )
    
    if (!is.na(pred_qbr)) {
      p <- p %>%
        add_trace(
          type = "scatter",
          mode = "markers",
          x = curr_qbr,
          y = pred_qbr,
          text = paste0(
            "<b>", input$player, " (predicted)</b>",
            "<br>Season QBR: ", round(curr_qbr, 1),
            "<br>Next Season QBR: ", round(pred_qbr, 1)
          ),
          hoverinfo = "text",
          marker = list(
            symbol = "triangle-up-open",
            size = 16,
            color = "red"
          ),
          name = "Selected player projection"
        )
    }
    
    p %>%
      layout(
        margin = list(t = 40, r = 20, b = 55, l = 70),
        legend = list(
          orientation = "h",
          x = 0.5,
          xanchor = "center",
          y = 1.10,
          yanchor = "bottom"
        ),
        xaxis = list(
          title = "Season QBR",
          range = c(0, 100)
        ),
        yaxis = list(
          title = "Next Season QBR",
          range = c(0, 100)
        ),
        hoverlabel = list(align = "left")
      )
  })
  
  output$career_plot <- renderPlotly({
    req(input$player, input$season)
    
    res <- comp_result()
    actual_df <- career_data()
    
    if (nrow(actual_df) == 0) return(NULL)
    
    season_num <- as.integer(input$season)
    next_year <- season_num + 1
    pred_qbr <- if (!is.null(res)) res$pred else NA_real_
    
    last_actual <- actual_df %>%
      slice_tail(n = 1)
    
    p <- plot_ly() %>%
      add_trace(
        data = actual_df,
        x = ~season,
        y = ~qbr,
        type = "scatter",
        mode = "lines+markers",
        line = list(width = 2),
        marker = list(size = 7),
        text = ~paste0(
          "<b>", input$player, "</b>",
          "<br>Season: ", season,
          "<br>QBR: ", round(qbr, 1)
        ),
        hoverinfo = "text",
        name = "Actual QBR"
      )
    
    if (!is.na(pred_qbr) && nrow(last_actual) > 0) {
      segment_df <- data.frame(
        season = c(last_actual$season[1], next_year),
        qbr = c(last_actual$qbr[1], pred_qbr)
      )
      
      pred_df <- data.frame(
        season = next_year,
        qbr = pred_qbr
      )
      
      p <- p %>%
        add_trace(
          data = segment_df,
          x = ~season,
          y = ~qbr,
          type = "scatter",
          mode = "lines",
          line = list(dash = "dash", width = 2, color = "red"),
          hoverinfo = "skip",
          showlegend = FALSE
        ) %>%
        add_trace(
          data = pred_df,
          x = ~season,
          y = ~qbr,
          type = "scatter",
          mode = "markers",
          marker = list(
            symbol = "triangle-up-open",
            size = 16,
            color = "red"
          ),
          text = ~paste0(
            "<b>", input$player, " (predicted)</b>",
            "<br>Season: ", season,
            "<br>Projected QBR: ", round(qbr, 1)
          ),
          hoverinfo = "text",
          name = "Projected next season"
        )
    }
    
    p %>%
      layout(
        margin = list(t = 25, r = 20, b = 45, l = 60),
        legend = list(
          orientation = "h",
          x = 0.5,
          xanchor = "center",
          y = 1.10,
          yanchor = "bottom"
        ),
        xaxis = list(
          title = "Season",
          tickmode = "linear",
          dtick = 1
        ),
        yaxis = list(
          title = "QBR",
          range = c(0, 100)
        ),
        hoverlabel = list(align = "left")
      )
  })
}

shinyApp(ui = ui, server = server)

