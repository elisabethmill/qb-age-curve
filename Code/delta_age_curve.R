library(dplyr)
library(nflreadr)
library(lubridate)
library(ggplot2)

seasons <- 2007:2024
anchor_age <- 27

# Load ESPN QBR and Roster Data ----
qb <- load_espn_qbr(seasons = seasons)

rosters <- load_rosters(seasons = seasons) %>%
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
  filter(!is.na(age), !is.na(pts_added), !is.na(qb_plays))


# Season-adjust pts_added (removes era drift) ----
qb_age <- qb_age %>%
  group_by(season) %>%
  mutate(pa_per_play = pts_added / qb_plays)%>%
  ungroup()

# Delta method: consecutive-season deltas, weighted by next-year plays
qb_age <- qb_age %>%
  group_by(season) %>%
  mutate(pa_per_play_adj = pa_per_play - mean(pa_per_play, na.rm = TRUE)) %>%
  ungroup()

# Delta method: consecutive-season deltas, weighted by next-year plays
delta_by_age <- qb_age %>%
  arrange(player_id, season) %>%
  group_by(player_id) %>%
  mutate(
    pa_next        = lead(pa_per_play_adj),
    qb_plays_next  = lead(qb_plays),
    qb_plays_this  = qb_plays,
    delta          = pa_next - pa_per_play_adj
  ) %>%
  filter(!is.na(delta)) %>%
  # cut tiny-sample seasons
  filter(qb_plays_this >= 200, qb_plays_next >= 200) %>%
  ungroup() %>%
  group_by(age) %>%
  summarise(
    delta_hat = weighted.mean(delta, w = qb_plays_next, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  ) %>%
  arrange(age)

# Build cumulative aging curve (anchor age = 0)
delta_by_age <- delta_by_age %>%
  mutate(curve_raw = cumsum(delta_hat)) %>%
  mutate(curve = curve_raw - curve_raw[match(anchor_age, age)])


# Delta-by-age plot (mean year-to-year change)
p_delta <- ggplot(delta_by_age, aes(x = age, y = delta_hat)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line() +
  geom_point() +
  labs(
    x = "Age",
    y = "Average change next season (delta in pts_added/play)",
    title = "QB delta aging curve (DOB-based age, season-adjusted pts_added/play)"
  )

# Cumulative aging curve (relative to anchor age)
p_curve <- ggplot(delta_by_age, aes(x = age, y = curve)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_line() +
  geom_point() +
  labs(
    x = "Age",
    y = "Expected performance relative to anchor age (pts_added/play)",
    title = "QB aging curve built from deltas (DOB-based, rate metric)"
  )

# Sample size by age
p_n <- ggplot(delta_by_age, aes(x = age, y = n)) +
  geom_col() +
  labs(
    x = "Age",
    y = "Number of QB season-pairs",
    title = "Sample size supporting each age delta"
  )

print(p_delta)
print(p_curve)
print(p_n)

