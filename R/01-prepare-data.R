library(tidyverse)
# devtools::install_github("JaseZiv/worldfootballR")
library(worldfootballR)
library(here)

country_leagues <- c("GER", "ENG", "ESP", "FRA", "ITA")
season_end_years <- 2018:2024

## STEP 1: Retrieve pre-loaded match summaries (2017-18 to 2023-24 seasons)

match_summaries_pre_loaded <- map(
  country_leagues,
  function(x) 
    load_fb_match_summary(
    country = x,
    gender = "M",
    tier = "1st",
    season_end_year = season_end_years
    )
)
match_summaries_pre_loaded <- set_names(match_summaries_pre_loaded, 
                                        country_leagues)

# ENG M 1st league not available as .rds file, load csv from Github instead
match_summaries_pre_loaded[["ENG"]] <- read_csv(
  "https://github.com/JaseZiv/worldfootballR_data/releases/download/fb_match_summary/ENG_M_1st_match_summary.csv"
)

write_rds(match_summaries_pre_loaded, here("data", "match_summaries_pre_loaded.rds"))


## STEP 2: Retrieve match results for earlier seasons to identify matches with 
## one team scoring at least 6 goals, than retrieve match summaries for these 
## matches

# season_end_years <- 2005:2017
season_end_years <- 2016:2017
match_results <- map(
  country_leagues,
  function(x) {
    Sys.sleep(10)
    fb_match_results(
      country = x, 
      gender = "M", tier = "1st", 
      season_end_year = season_end_years
    )
  }
)
match_results <- set_names(match_results, country_leagues)
# write_rds(match_results, "~/Documents/buli-match-results-2005-2017.rds")
write_rds(match_results, "~/Documents/buli-match-results-2016-2017.rds")


match_urls <- match_results |>
  bind_rows() |>
  filter(HomeGoals >= 6 | AwayGoals >= 6) |>
  pull(MatchURL)
 
match_summaries <- map(
  match_urls,
  function(x) fb_match_summary(match_url = x, time_pause = 5)
)
match_summaries <- set_names(match_summaries, match_urls)

match_summaries |> 
  bind_rows(.id = "MatchURL") |> 
  View()

relevant_event_types <- c("Goal", "Own Goal", "Penalty")

# Calculate goal progression ids
match_summaries |> 
  bind_rows(.id = "MatchURL") |> 
  filter(Event_Type %in% relevant_event_types) |> 
  arrange(MatchURL, Event_Time) |> 
  select(MatchURL, Event_Time, Home_Away, Score_Progression) |> 
  group_by(MatchURL) |> 
  mutate(
    new_goal_progression = ifelse(
      Home_Away != lag(Home_Away, 1, default = ""),
      1, 0),
    goal_progression_id = cumsum(new_goal_progression)
      ) |> 
  ungroup() |> 
  View()

# Alternative approach: Identify matches with 6:0 or 0:6 scores during the match
match_urls_with_6_0_scores <- match_summaries |> 
  bind_rows(.id = "MatchURL") |> 
  filter(Event_Type %in% relevant_event_types) |> 
  arrange(MatchURL, Event_Time) |> 
  group_by(MatchURL) |> 
  mutate(is_6_0_score = Score_Progression == "6:0" | Score_Progression == "0:6") |> 
  summarize(has_6_0_score = max(is_6_0_score) == 1) |> 
  ungroup() |> 
  filter(has_6_0_score) |> 
  pull(MatchURL)

match_summaries |> 
  bind_rows(.id = "MatchURL") |> 
  filter(Event_Type %in% relevant_event_types) |> 
  filter(MatchURL %in% match_urls_with_6_0_scores) |> 
  View()
