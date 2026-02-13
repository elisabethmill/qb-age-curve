library(rvest)
library(dplyr)
library(stringr)
library(purrr)

grab_field <- function(txt, label) {
  m <- str_match(txt, paste0("(?m)^", label, ":\\s*(.+)$"))
  ifelse(is.na(m[,2]), NA_character_, str_squish(m[,2]))
}


get_hc_oc <- function(team, season, min_sleep = 2, max_sleep = 6) {
  
  url <- paste0("https://www.pro-football-reference.com/teams/",
                team, "/", season, ".htm")
  
  message("Scraping: ", url)
  
  out <- tryCatch({
    
    page <- read_html(url)
    
    meta_text <- page %>%
      html_element("#meta") %>%
      html_text2()
    
    hc_raw <- grab_field(meta_text, "Coach")
    head_coach <- if (!is.na(hc_raw))
      str_squish(str_remove(hc_raw, "\\s*\\(.*\\)$"))
    else NA_character_
    
    offensive_coordinator <- grab_field(meta_text, "Offensive Coordinator")
    
    tibble(
      season = season,
      team = team,
      head_coach = head_coach,
      offensive_coordinator = offensive_coordinator
    )
    
  }, error = function(e) {
    tibble(
      season = season,
      team = team,
      head_coach = NA_character_,
      offensive_coordinator = NA_character_
    )
  })
  
  Sys.sleep(runif(1, 3, 6))
  
  out
}

# Teams (PFR abbreviations)
teams <- c(
  "crd","atl","rav", "buf","car","chi","cin","cle","dal","den","det","gnb",
  "htx","clt","jax","kan","sdg","ram","rai","mia","min","nor","nwe","nyg",
  "nyj","phi","pit","sea","sfo","tam","oti","was"
)

seasons <- 2008:2024

grid <- expand.grid(team = teams, season = seasons)


coach_data <- pmap_dfr(
  grid,
  ~ get_hc_oc(..1, ..2)
)

# Inspect
head(coach_data)

write.csv(coach_data, file = "pfr_coaches.csv", row.names = FALSE)
