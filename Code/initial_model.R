library(dplyr)
library(nflreadr)
library(ranger)
library(stringr)
library(purrr)
library(corrplot)
library(lubridate)
library(ggplot2)
library(tidyr)

# Load and clean data ----
norm_team <- function(x) {
  dplyr::recode(x, "STL" = "LA", "LAR" = "LA", "SD" = "LAC", "OAK" = "LV", .default = x)
}

rmse <- function(y, yhat) sqrt(mean((y - yhat)^2, na.rm = TRUE))
mae  <- function(y, yhat) mean(abs(y - yhat), na.rm = TRUE)

coach_data <- read.csv("pfr_coaches.csv", stringsAsFactors = FALSE)

pfr_to_nflreadr <- c(
  crd = "ARI", atl = "ATL", rav = "BAL", buf = "BUF", car = "CAR", chi = "CHI", cin = "CIN", cle = "CLE",
  dal = "DAL", den = "DEN", det = "DET", gnb = "GB",  htx = "HOU", clt = "IND", jax = "JAX", kan = "KC",
  sdg = "LAC", ram = "LA",  rai = "LV",  mia = "MIA", min = "MIN", nor = "NO",  nwe = "NE",  nyg = "NYG",
  nyj = "NYJ", phi = "PHI", pit = "PIT", sea = "SEA", sfo = "SF",  tam = "TB",  oti = "TEN", was = "WAS"
)

coach_flags <- coach_data %>%
  mutate(team_nflreadr = unname(pfr_to_nflreadr[team])) %>%
  filter(!is.na(team_nflreadr)) %>%
  arrange(team_nflreadr, season) %>%
  group_by(team_nflreadr) %>%
  mutate(
    hc_change = as.integer(head_coach != lag(head_coach)),
    oc_change = as.integer(offensive_coordinator != lag(offensive_coordinator)),
    hc_change = ifelse(is.na(hc_change), 0L, hc_change),
    oc_change = ifelse(is.na(oc_change), 0L, oc_change)
  ) %>%
  ungroup()

seasons <- 2006:2025
pbp <- load_pbp(2006:2025)

rec_season <- pbp %>%
  filter(pass_attempt == 1, !is.na(receiver_player_id), !is.na(posteam)) %>%
  mutate(success = as.integer(epa > 0), posteam = norm_team(posteam)) %>%
  group_by(season, posteam, receiver_player_id, receiver_player_name) %>%
  summarise(
    targets = n(),
    epa_sum = sum(epa, na.rm = TRUE),
    epa_per_target = epa_sum / targets,
    success_rate = mean(success, na.rm = TRUE),
    xyac_epa_pt = mean(xyac_epa, na.rm = TRUE),
    .groups = "drop"
  )

# Get receiver stats to create a receiver strength metric
recv_core <- rec_season %>%
  group_by(season, posteam) %>%
  mutate(team_targets = sum(targets), tgt_share = targets / team_targets) %>%
  arrange(season, posteam, desc(targets)) %>%
  slice_head(n = 4) %>%
  summarise(
    recv_core_epa_pt = sum(tgt_share * epa_per_target, na.rm = TRUE),
    recv_core_xyac_epa_pt = sum(tgt_share * xyac_epa_pt, na.rm = TRUE),
    top4_targets = sum(targets),
    .groups = "drop"
  ) %>%
  rename(recent_team = posteam)

ol_pass <- pbp %>%
  mutate(posteam = norm_team(posteam), dropback = pass_attempt == 1 | sack == 1) %>%
  filter(dropback, !is.na(posteam)) %>%
  group_by(season, posteam) %>%
  summarise(
    sack_rate_team = mean(sack == 1, na.rm = TRUE),
    hit_rate_team = if ("qb_hit" %in% names(pbp)) mean(qb_hit == 1, na.rm = TRUE) else NA_real_,
    .groups = "drop"
  ) %>%
  rename(recent_team = posteam)

qb_stats <- load_player_stats(seasons = seasons, summary_level = "reg") %>%
  filter(position == "QB") %>%
  mutate(recent_team = norm_team(recent_team)) %>%
  mutate(
    dropbacks = attempts + sacks_suffered,
    total_plays = dropbacks + carries,
    rush_share = carries / total_plays
  )

rosters <- load_rosters(seasons = seasons) %>%
  transmute(season, full_name, birth_date = as.Date(birth_date)) %>%
  distinct(full_name, season, .keep_all = TRUE)

qbr <- load_espn_qbr(seasons = 2006:2025) %>%
  filter(
    season_type == "Regular",
    qb_plays > 100,
    !is.na(qbr_total)
  )

qb <- qbr %>%
  arrange(name_display, season) %>%
  group_by(name_display) %>%
  mutate(y_next = lead(qbr_total)) %>%
  ungroup() %>%
  mutate(team_abb = norm_team(team_abb)) %>%
  left_join(rosters, by = c("name_display" = "full_name", "season" = "season")) %>%
  mutate(
    season_date = as.Date(paste0(season, "-09-01")),
    age_cont = as.numeric(difftime(season_date, birth_date, units = "days")) / 365.25,
    age = floor(age_cont)
  ) %>%
  filter(!is.na(age), !is.na(qbr_total), !is.na(qb_plays)) %>%
  transmute(
    season,
    player_display_name = name_display,
    team = team_abb,
    age,
    qb_plays,
    qbr = qbr_total,
    y_next
  )

data <- qb_stats %>%
  left_join(qb, by = c("player_display_name", "season")) %>%
  mutate(recent_team = norm_team(recent_team)) %>%
  filter(!is.na(qbr), !is.na(age), !is.na(qb_plays)) %>%
  select(
    player_display_name, season, recent_team,
    games, completions, attempts, passing_yards, passing_tds, passing_interceptions,
    sacks_suffered, sack_yards_lost, sack_fumbles, sack_fumbles_lost, passing_epa,
    rushing_yards, rushing_tds, rushing_fumbles, rushing_fumbles_lost, rushing_epa,
    age, qbr, qb_plays, y_next, rush_share
  ) %>%
  left_join(recv_core, by = c("season", "recent_team")) %>%
  left_join(ol_pass, by = c("season", "recent_team")) %>%
  left_join(coach_flags, by = c("season", "recent_team" = "team_nflreadr")) %>%
  mutate(
    sack_rate = sacks_suffered / qb_plays,
    rush_epa_rate = rushing_epa / qb_plays,
    pass_epa_rate = passing_epa / qb_plays
  ) %>%
  filter(!is.na(y_next))

# Clean QB panel for delta method only ----
qb_panel <- qb %>%
  select(player_display_name, season, age, qbr, qb_plays) %>%
  arrange(player_display_name, season)

build_delta_by_age <- function(qb_df) {
  qb_df %>%
    arrange(player_display_name, season) %>%
    group_by(player_display_name) %>%
    mutate(
      qbr_this = qbr,
      qbr_next = lead(qbr),
      w_this = qb_plays,
      w_next = lead(qb_plays),
      next_season = lead(season)
    ) %>%
    ungroup() %>%
    filter(
      !is.na(qbr_this),
      !is.na(qbr_next),
      !is.na(w_this),
      next_season == season + 1
    ) %>%
    mutate(delta = qbr_next - qbr_this) %>%
    group_by(age) %>%
    summarise(
      delta_hat = weighted.mean(delta, w_this, na.rm = TRUE),
      n_pairs = n(),
      total_w_next = sum(w_next, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(age)
}

# Full-sample delta curve for plotting / future prediction ----
delta_by_age_full <- build_delta_by_age(qb_panel)

{
  sputil::open_device("paper/figures/delta_curve.pdf", height = 5)
  plot <- ggplot(delta_by_age_full %>% filter(n_pairs > 15), aes(age, delta_hat)) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_point(
      aes(fill = n_pairs),
      shape = 21,
      color = "black",
      size = 3,
      stroke = 0.6
    ) +
    geom_smooth(
      aes(weight = total_w_next),
      method = "gam",
      formula = y ~ s(x, k = 8),
      se = TRUE
    ) +
    scale_fill_viridis_c(option = "plasma", name = "Number of\nQB pairs") +
    theme_minimal() +
    labs(
      title = "QB aging curve (delta method)",
      x = "Age",
      y = "Expected change in QBR"
    )  +
    theme(
      plot.title = element_text(face = "bold")
    )
  print(plot)
  dev.off()
}

make_temporal_folds <- function(df, year_col = "season",
                                first_test_year = NULL, last_test_year = NULL,
                                min_train_years = 3) {
  yrs <- sort(unique(df[[year_col]]))
  if (!is.null(first_test_year)) yrs <- yrs[yrs >= first_test_year]
  if (!is.null(last_test_year))  yrs <- yrs[yrs <= last_test_year]
  
  folds <- list()
  for (y in yrs) {
    train_idx <- which(df[[year_col]] != y)
    test_idx  <- which(df[[year_col]] == y)
    
    if (length(train_idx) == 0 || length(test_idx) == 0) next
    if (length(unique(df[[year_col]][train_idx])) < min_train_years) next
    
    folds[[as.character(y)]] <- list(train = train_idx, test = test_idx)
  }
  folds
}

folds <- make_temporal_folds(
  data,
  year_col = "season",
  first_test_year = 2006,
  last_test_year = 2024,
  min_train_years = 5
)

grid <- expand.grid(
  min.node.size = c(5, 10, 20, 40),
  mtry = c(2, 3, 4, 5, 6),
  max.depth = c(2, 4, 6, 8),
  stringsAsFactors = FALSE
)

all_results <- list()

for (i in seq_len(nrow(grid))) {
  
  pars <- grid[i, ]
  
  cat("\nGrid row", i, "of", nrow(grid),
      "| min.node.size =", pars$min.node.size,
      "| mtry =", pars$mtry,
      "| max.depth =", pars$max.depth)
  
  fold_preds <- list()
  
  for (y in names(folds)) {
    
    idx <- folds[[y]]
    train <- data[idx$train, ]
    test  <- data[idx$test, ]
    
    train <- train %>%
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
    
    test <- test %>%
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
    
    if (nrow(train) == 0 || nrow(test) == 0) next
    
    # -------------------
    # Delta model
    # -------------------
    test_year <- as.integer(y)
    
    qb_train_panel <- qb_panel %>%
      filter(season != test_year)
    
    delta_by_age_cv <- build_delta_by_age(qb_train_panel)
    
    test <- test %>%
      left_join(delta_by_age_cv %>% select(age, delta_hat), by = "age") %>%
      mutate(
        delta_hat = ifelse(is.na(delta_hat), 0, delta_hat),
        pred_delta = qbr + delta_hat
      )
    
    # -------------------
    # Random forest
    # -------------------
    rf <- ranger(
      y_next ~ qbr + qb_plays + pass_epa_rate + rush_epa_rate +
        rush_share + age + sack_rate + recv_core_xyac_epa_pt +
        oc_change + hc_change,
      data = train,
      num.trees = 500,
      min.node.size = pars$min.node.size,
      mtry = pars$mtry,
      max.depth = pars$max.depth,
      seed = 123
    )
    
    rf_basic <- ranger(
      y_next ~ qbr + age,
      data = train,
      num.trees = 500,
      seed = 123
    )
    
    test$pred_rf_basic <- predict(rf_basic, data = test)$predictions
    
    test$pred_rf <- predict(rf, data = test)$predictions
    
    fold_preds[[y]] <- test %>%
      select(y_next, pred_delta, pred_rf, pred_rf_basic)
  }
  
  pred_df <- bind_rows(fold_preds)
  
  all_results[[i]] <- data.frame(
    min.node.size = pars$min.node.size,
    mtry = pars$mtry,
    max.depth = pars$max.depth,
    delta_rmse = rmse(pred_df$y_next, pred_df$pred_delta),
    delta_mae  = mae(pred_df$y_next, pred_df$pred_delta),
    rf_rmse    = rmse(pred_df$y_next, pred_df$pred_rf),
    rf_mae     = mae(pred_df$y_next, pred_df$pred_rf),
    rf_basic_rmse    = rmse(pred_df$y_next, pred_df$pred_rf_basic),
    rf_basic_mae     = mae(pred_df$y_next, pred_df$pred_rf_basic)
  )
}

cv_results <- bind_rows(all_results) %>%
  arrange(rf_rmse)

cv_results

best_param <- cv_results %>% slice(1)
best_param

# ---------------------------
# Get predictions using best params
# ---------------------------
best_preds <- list()

for (y in names(folds)) {
  
  idx <- folds[[y]]
  train <- data[idx$train, ]
  test  <- data[idx$test, ]
  
  train <- train %>%
    filter(
      !is.na(y_next), !is.na(qbr), !is.na(qb_plays),
      !is.na(pass_epa_rate), !is.na(rush_epa_rate),
      !is.na(rush_share), !is.na(age),
      !is.na(sack_rate), !is.na(recv_core_xyac_epa_pt),
      !is.na(oc_change), !is.na(hc_change)
    )
  
  test <- test %>%
    filter(
      !is.na(y_next), !is.na(qbr), !is.na(qb_plays),
      !is.na(pass_epa_rate), !is.na(rush_epa_rate),
      !is.na(rush_share), !is.na(age),
      !is.na(sack_rate), !is.na(recv_core_xyac_epa_pt),
      !is.na(oc_change), !is.na(hc_change)
    )
  
  if (nrow(train) == 0 || nrow(test) == 0) next
  
  # ---- Delta ----
  qb_train_panel <- qb_panel %>% filter(season != as.integer(y))
  delta_by_age_cv <- build_delta_by_age(qb_train_panel)
  
  test <- test %>%
    left_join(delta_by_age_cv %>% select(age, delta_hat), by = "age") %>%
    mutate(
      delta_hat = ifelse(is.na(delta_hat), 0, delta_hat),
      pred_delta = qbr + delta_hat
    )
  
  # ---- RF full ----
  rf <- ranger(
    y_next ~ qbr + qb_plays + pass_epa_rate + rush_epa_rate +
      rush_share + age + sack_rate + recv_core_xyac_epa_pt +
      oc_change + hc_change,
    data = train,
    num.trees = 500,
    min.node.size = best_param$min.node.size,
    mtry = best_param$mtry,
    max.depth = best_param$max.depth,
    seed = 123
  )
  
  # ---- RF basic ----
  rf_basic <- ranger(
    y_next ~ qbr + age,
    data = train,
    num.trees = 500,
    seed = 123
  )
  
  test$pred_rf <- predict(rf, data = test)$predictions
  test$pred_rf_basic <- predict(rf_basic, data = test)$predictions
  
  best_preds[[y]] <- test %>%
    select(y_next, pred_delta, pred_rf, pred_rf_basic)
}

pred_plot_df <- bind_rows(best_preds)

plot_df <- pred_plot_df %>%
  pivot_longer(
    cols = c(pred_delta, pred_rf, pred_rf_basic),
    names_to = "model",
    values_to = "prediction"
  ) %>%
  mutate(
    model = recode(model,
                   pred_delta = "Delta",
                   pred_rf_basic = "Age & QBR RF",
                   pred_rf = "Full RF"
    )
  )

{sputil::open_device("paper/figures/pred_vs_act.pdf", height = 5)
  plot <- ggplot(plot_df, aes(x = prediction, y = y_next, color = model)) +
  geom_point(alpha = 0.25, size = 1.5) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", linewidth = 1) +
  coord_equal() +
  scale_color_manual(values = c(
    "Delta" = "#E69F00",
    "Age & QBR RF" = "#56B4E9",
    "Full RF" = "#009E73"
  )) +
  labs(
    x = "Predicted QBR",
    y = "Actual Next-Season QBR",
    title = "Predicted vs Actual QBR by Model",
    color = "Model"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "right",
    plot.title = element_text(face = "bold")
  )
print(plot)
dev.off()
}

final_results <- data.frame(
  Model = c("Delta", "Age \\& QBR Random Forest", "Random Forest"),
  RMSE = c(round(best_param$delta_rmse, 2), round(best_param$rf_basic_rmse, 2),
           round(best_param$rf_rmse, 2)),
  MAE  = c(round(best_param$delta_mae, 2),round(best_param$rf_basic_mae, 2), 
           round(best_param$rf_mae, 2)))

final_results %>%
  sputil::write_latex_table(
    file = "paper/tables/performance_comp.tex",
    colnames = c("Model", "RMSE", "MAE"),
    align = "l|r|r"
  )

rf <- ranger(
  y_next ~ qbr + qb_plays + pass_epa_rate + rush_epa_rate + rush_share +
    age + sack_rate + recv_core_xyac_epa_pt + oc_change + hc_change,
  data = data,
  num.trees = 1000,
  importance = "permutation",
  seed = 123,
  keep.inbag = TRUE,
  min.node.size = best_param$min.node.size,
  mtry = best_param$mtry,
  max.depth = best_param$max.depth
)

rf_basic <- ranger(
  y_next ~ qbr + age,
  data = data,
  num.trees = 1000,
  importance = "permutation",
  seed = 123,
  keep.inbag = TRUE,
)

importance_scores <- importance(rf)

variable_display <- c(
  qbr = "QBR",
  qb_plays = "Quarterback Plays",
  age = "Age",
  sack_rate = "Sacks/Dropback",
  pass_epa_rate = "Passing EPA/Play",
  rush_epa_rate = "Rushing EPA/Play",
  recv_core_xyac_epa_pt = "Receiving Core EPA Percentage",
  oc_change = "Change in Offensive Coordinator",
  hc_change = "Change in Head Coach",
  rush_share = "Percent Rush Plays"
)

importance_df <- data.frame(
  Variable   = names(importance_scores),
  Importance = as.numeric(importance_scores),
  row.names = NULL
)

{
  sputil::open_device("paper/figures/importance.pdf", height = 5)
  plot <- ggplot(importance_df, aes(x = reorder(Variable, Importance), y = Importance)) +
    geom_col() +
    coord_flip() +
    labs(title = "Variable Importance", x = "", y = "Importance") +
    scale_x_discrete(labels = variable_display) +
    theme_minimal()  +
    theme(
      plot.title = element_text(face = "bold")
    )
  
  print(plot)
  dev.off()
}

num_vars <- data %>%
  select(qbr, qb_plays, pass_epa_rate, rush_epa_rate,
         recv_core_xyac_epa_pt, sack_rate, oc_change, hc_change, rush_share)

corrplot(cor(num_vars, use = "pairwise.complete.obs"))

get_similarity_plot_data <- function(similarity_matrix, newdata, refdata, target_name, year) {
  idx <- which(newdata$player_display_name == target_name & newdata$season == year)
  sim_scores <- similarity_matrix[idx, ]
  data.frame(
    `Player-Season` = paste(refdata$season, refdata$player_display_name),
    `Similarity Score` = sim_scores,
    `QBR` = refdata$qbr,
    row.names = NULL
  ) %>%
    filter(`Similarity Score` > 0) %>%
    arrange(desc(`Similarity Score`))
}

delta_lookup <- setNames(delta_by_age_full$delta_hat, delta_by_age_full$age)

recent_data <- read.csv("Data/new_data.csv", stringsAsFactors = FALSE) %>%
  mutate(
    qbr = qbr_shrunk,
    qbr = as.numeric(qbr),
    age = as.numeric(age),
    delta_age = delta_lookup[as.character(age)],
    delta_age = ifelse(is.na(delta_age), 0, delta_age),
    pred_delta = qbr + delta_age
  )

recent_data$rf_prediction <- predict(rf, data = recent_data)$predictions
recent_data$basic_rf_prediction <- predict(rf_basic, data = recent_data)$predictions

recent_data %>%
  select(player_display_name, rf_prediction, basic_rf_prediction, pred_delta) %>%
  arrange(desc(rf_prediction)) %>%
  head(15) %>%
  sputil::write_latex_table(
    file = "paper/tables/top_predictions.tex",
    colnames = c("Player Name", "Full RF Prediction", "QBR \\& Age RF Prediction", "Delta Prediction"),
    align = "l|r|r|r"
  )

build_similarity_df <- function(similarity_matrix, newdata, refdata, target_name, year) {
  idx <- which(newdata$player_display_name == target_name & newdata$season == year)
  sim_scores <- similarity_matrix[idx, ]
  
  data.frame(
    `Player-Season` = paste(refdata$season, refdata$player_display_name),
    score = sim_scores,
    row.names = NULL
  ) %>%
    filter(score > 0) %>%
    arrange(desc(score)) %>%
    mutate(`Similarity Percentage` = paste0(sprintf("%.1f", 100 * score), "\\%")) %>%
    select(`Player.Season`, `Similarity Percentage`) %>%
    slice_head(n = 10)
}

similarities <- treecomp::extract_similarity(rf, newdata = recent_data, refdata = data)
colnames(similarities) <- paste(data$player_display_name, data$season)
rownames(similarities) <- paste(recent_data$player_display_name, recent_data$season)

dm <- build_similarity_df(similarities, recent_data, data, "Drake Maye", 2025)
jl <- build_similarity_df(similarities, recent_data, data, "Jordan Love", 2025)
ms <- build_similarity_df(similarities, recent_data, data, "Matthew Stafford", 2025)
bp <- build_similarity_df(similarities, recent_data, data, "Brock Purdy", 2025)
dp <- build_similarity_df(similarities, recent_data, data, "Dak Prescott", 2025)

cbind(dm, jl, ms, bp, dp) %>%
  sputil::write_latex_table(
    file = "paper/tables/comps.tex",
    colnames = rep(c("Comp", "Score"), times = 5),
    prefix_rows = "
      \\multicolumn{2}{c|}{Drake Maye} &
      \\multicolumn{2}{c|}{Jordan Love} &
      \\multicolumn{2}{c|}{Matthew Stafford} &
      \\multicolumn{2}{c|}{Brock Purdy} &
      \\multicolumn{2}{c}{Dak Prescott}
    ",
    align = "lr|lr|lr|lr|lr"
  )
