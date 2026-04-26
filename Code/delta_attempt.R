library(dplyr)
library(nflreadr)
library(lubridate)
library(ggplot2)

seasons <- 2006:2024

# Load ESPN QBR and Roster Data ----
qb <- load_espn_qbr(seasons = seasons) %>% filter(season_type == "Regular")

rosters <- load_rosters(seasons = seasons) %>%
  filter(position == "QB") %>%
  transmute(
    team,
    full_name,
    birth_date = as.Date(birth_date)
  ) %>%
  distinct(full_name, team, .keep_all = TRUE)


# Join DOB -> QBR and compute season age ----
qb_age <- qb %>%
  left_join(rosters, by = c("name_display" = "full_name", "team_abb" = "team")) %>%
  mutate(
    # Use an approximate season "anchor date" (Sept 1).
    season_date = as.Date(paste0(season, "-09-01")),
    age_cont = as.numeric(difftime(season_date, birth_date, units = "days")) / 365.25,
    age = floor(age_cont)
  ) %>%
  group_by(season) %>%
  mutate(
    league_mean = mean(qbr_total, na.rm = TRUE),
    qbr_shrunk =
      (qb_plays / (qb_plays + lambda)) * qbr_total +
      (lambda / (qb_plays + lambda)) * league_mean
  ) %>%
  ungroup() %>%
  filter(!is.na(age), !is.na(qbr_shrunk), !is.na(qb_plays))


# Season-adjust pts_added (removes era drift) ----
lambda <- 300

qb_age <- qb_age %>%
  group_by(season) %>%
  mutate(
    league_mean = mean(qbr_total, na.rm = TRUE),
    qbr_shrunk =
      (qb_plays / (qb_plays + lambda)) * qbr_total +
      (lambda / (qb_plays + lambda)) * league_mean
  ) %>%
  ungroup()


# Delta method: consecutive-season deltas, weighted by next-year plays
delta_by_age <- qb_age %>%
  arrange(player_id, season) %>%
  group_by(player_id) %>%
  mutate(
    pa_this = qbr_shrunk,
    pa_next = lead(qbr_shrunk),
    w_this = qb_plays,
    w_next = lead(qb_plays)
  ) %>%
  ungroup() %>%
  filter(!is.na(pa_next), !is.na(w_next), !is.na(pa_this), !is.na(w_this)) %>%
  group_by(age) %>%
  summarise(
    mean_next = weighted.mean(pa_next, w_next, na.rm = TRUE),
    mean_this = weighted.mean(pa_this, w_this, na.rm = TRUE),
    delta_hat = mean_next - mean_this,
    n_pairs   = n(),
    total_w_next = sum(w_next, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(age)


ggplot(delta_by_age %>% filter(n_pairs > 15), aes(age, delta_hat)) +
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
    y = "Expected change in shrunken QBR"
  )

