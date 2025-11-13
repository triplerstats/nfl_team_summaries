library(tidyverse)
library(ggplot2)
library(RColorBrewer)
library(gt)
library(ggimage)
library(ggbeeswarm)
library(ggridges)
library(reshape2)
library(nflfastR)

# team logos
nfl_logos <- nflfastR::teams_colors_logos

# from NFL FastR Readme
## import play-by-play data from specified seasons
seasons <- 2025:2025

# from NFL FastR Readme
roster_df <- nflfastR::fast_scraper_roster(seasons)
roster_df$gsis_id <- str_trim(roster_df$gsis_id, side = c("left"))

pbp_data <- load_pbp(seasons = c(2025:2025))

########################################################################################################################
# league-wide conversion rate by down and distance
########################################################################################################################

# team_abbreviation is a string with the team's abbreviation (ex: SEA for Seattle Seahawks)
# team_var_name is a string with the variable name in the data frame for the team name
## should be 'posteam' or 'defteam'
get_team_summary <- function(pbp_df, season_year, weeks = c(1:18), team_var_name,
                             min_wp = 0, max_wp = 1, exclude_under_two_minutes = FALSE) {
  
  if(exclude_under_two_minutes == TRUE) {
    pbp_df <- pbp_df %>% filter(half_seconds_remaining > 120)
  }
  
  team_summary <- pbp_df %>%
    #mutate(team = ifelse(team_var_name == "defteam", defteam, posteam)) %>%
    filter(season == season_year) %>%
    filter(week %in% weeks) %>%
    #exclude 2-point conversions
    filter(!is.na(down)) %>%
    filter(pass == 1 | rush == 1) %>%
    ## should penalties be filtered out?
    #filter(play_type_nfl != "PENALTY") %>%
    filter(wp >= min_wp & wp <= max_wp) %>%
    group_by_at(team_var_name) %>%
    summarize(Plays = n(),
              `Average Yards To Go` = mean(ydstogo, na.rm = TRUE),
              `Yards Per Play` = mean(yards_gained, na.rm = TRUE),
              `Success Rate` = mean(success, na.rm = TRUE),
              `First Down %` = mean(first_down, na.rm = TRUE),
              `EPA Per Play` = mean(epa, na.rm = TRUE),
              `Rush Average Yards To Go` = sum(ydstogo * rush) / sum(rush, na.rm = TRUE),
              `Rush Yards Per Play` = sum(yards_gained * rush) / sum(rush, na.rm = TRUE),
              `Rush Success Rate` = sum(success * rush, na.rm = TRUE) / sum(rush, na.rm = TRUE),
              `Rush First Down %` = sum(first_down * rush) / sum(rush, na.rm = TRUE),
              `Rush EPA Per Play` = sum(epa * rush, na.rm = TRUE) / sum(rush, na.rm = TRUE),
              `Pass Average Yards To Go` = sum(ydstogo * pass, na.rm = TRUE) / sum(pass, na.rm = TRUE),
              `Pass Yards Per Play` = sum(yards_gained * pass, na.rm = TRUE) / sum(pass, na.rm = TRUE),
              `Pass Success Rate` = sum(success * pass, na.rm = TRUE) / sum(pass, na.rm = TRUE),
              `Pass First Down Rate` = sum(first_down * pass, na.rm = TRUE) / sum(pass, na.rm = TRUE),
              `Pass EPA Per Play` = sum(epa * pass, na.rm = TRUE) / sum(pass, na.rm = TRUE),
              `Rush %` = mean(rush, na.rm = TRUE),
              `Pass %` = mean(pass, na.rm = TRUE),
              `Expected Pass %` = mean(xpass, na.rm = TRUE),
              `First Down Success Rate` = sum(ifelse(down == 1, success, 0), na.rm = TRUE) / sum(ifelse(down == 1, 1, 0), na.rm = TRUE),
              `First Down EPA Per Play` = sum(ifelse(down == 1, epa, 0), na.rm = TRUE) / sum(ifelse(down == 1, 1, 0), na.rm = TRUE),
              `First Down Pass %` = sum(ifelse(down == 1, pass, 0), na.rm = TRUE) / sum(ifelse(down == 1, 1, 0), na.rm = TRUE),
              `First Down Expected Pass %` = sum(ifelse(down == 1, xpass, 0), na.rm = TRUE) / sum(ifelse(down == 1, 1, 0), na.rm = TRUE),
              `Early Down Success Rate` = sum(ifelse(down <= 2, success, 0), na.rm = TRUE) / sum(ifelse(down <= 2, 1, 0), na.rm = TRUE),
              `Early Down EPA Per Play` = sum(ifelse(down <= 2, epa, 0), na.rm = TRUE) / sum(ifelse(down <= 2, 1, 0), na.rm = TRUE),
              `Early Down Rush EPA Per Play` = sum(ifelse(down <= 2, rush * epa, 0), na.rm = TRUE) / sum(ifelse(down <= 2, rush, 0), na.rm = TRUE),
              `Early Down Pass EPA Per Play` = sum(ifelse(down <= 2, pass * epa, 0), na.rm = TRUE) / sum(ifelse(down <= 2, pass, 0), na.rm = TRUE),
              `Early Down First Down %` = sum(ifelse(down <= 2, first_down, 0), na.rm = TRUE) / sum(ifelse(down <= 2, 1, 0), na.rm = TRUE),
              `Early Down Pass %` = sum(ifelse(down <= 2, pass, 0), na.rm = TRUE) / sum(ifelse(down <= 2, 1, 0), na.rm = TRUE),
              `Early Down Expected Pass %` = sum(ifelse(down <= 2, xpass, 0), na.rm = TRUE) / sum(ifelse(down <= 2, 1, 0), na.rm = TRUE),
              `Third Down Average Yards To Go` = sum(ifelse(down == 3, ydstogo, 0), na.rm = TRUE) / sum(ifelse(down == 3, 1, 0), na.rm = TRUE),
              `Third Down Success Rate` = sum(ifelse(down == 3, success, 0), na.rm = TRUE) / sum(ifelse(down == 3, 1, 0), na.rm = TRUE),
              `Third Down EPA Per Play` = sum(ifelse(down == 3, epa, 0), na.rm = TRUE) / sum(ifelse(down == 3, 1, 0), na.rm = TRUE),
              `Third Down Rush EPA Per Play` = sum(ifelse(down == 3, rush * epa, 0), na.rm = TRUE) / sum(ifelse(down == 3, rush, 0), na.rm = TRUE),
              `Third Down Pass EPA Per Play` = sum(ifelse(down == 3, pass * epa, 0), na.rm = TRUE) / sum(ifelse(down == 3, pass, 0), na.rm = TRUE),
              `Third Down Pass %` = sum(ifelse(down == 3, pass, 0), na.rm = TRUE) / sum(ifelse(down == 3, 1, 0), na.rm = TRUE),
              `Third Down Expected Pass %` = sum(ifelse(down == 3, xpass, 0), na.rm = TRUE) / sum(ifelse(down == 3, 1, 0), na.rm = TRUE)
    ) %>%
    mutate(`Pass % Over Expected` = `Pass %` - `Expected Pass %`) %>%
    mutate(`First Down Pass % Over Expected` = `First Down Pass %` - `First Down Expected Pass %`)  %>%
    mutate(`Early Down Pass % Over Expected` = `Early Down Pass %` - `Early Down Expected Pass %`) %>%
    mutate(`Third Down Pass % Over Expected` = `Third Down Pass %` - `Third Down Expected Pass %`)
  
  team_summary <- as.data.frame(team_summary)
  
  # find columns to rank in ascending order
  colnames_ascending_rank <- grep("Yards To Go", colnames(team_summary), value = TRUE)
  
  team_summary_long <- team_summary %>% 
    pivot_longer(cols = !contains("team"), names_to = "stat_name", values_to = "value")
  
  team_summary_long <- as.data.frame(team_summary_long)
  
  # select metrics to be ranked in ascending order
  team_summary_long_asc_offense <- subset(team_summary_long, team_summary_long$stat_name %in% colnames_ascending_rank)
  
  # select metrics to be ranked in ascending order
  team_summary_long_desc_offense <- subset(team_summary_long, !(team_summary_long$stat_name %in% colnames_ascending_rank))
  
  if(team_var_name == "defteam") {
    team_summary_ranks_asc <- team_summary_long_desc_offense %>%
      group_by(stat_name) %>%
      mutate(stat_rank = rank(value))
    
    team_summary_ranks_desc <- team_summary_long_asc_offense %>%
      group_by(stat_name) %>%
      mutate(stat_rank = rank(-value))
    
    team_summary_ranks <- rbind(team_summary_ranks_asc, team_summary_ranks_desc)
  }
  
  if(team_var_name == "posteam") {
    team_summary_ranks_asc <- team_summary_long_asc_offense %>%
      group_by(stat_name) %>%
      mutate(stat_rank = rank(value))
    
    team_summary_ranks_desc <- team_summary_long_desc_offense %>%
      group_by(stat_name) %>%
      mutate(stat_rank = rank(-value))
    
    team_summary_ranks <- rbind(team_summary_ranks_asc, team_summary_ranks_desc)
  }
  
  # create widened data frame with team ranks in each stat
  #team_summary_wide <- team_summary_long %>%
    #select(-value) %>%
    #pivot_wider(names_from = stat_name, values_from = c(value, stat_rank))
  
  team_summary_ranks <- as.data.frame(team_summary_ranks)
  
  return(team_summary_ranks)
}

example_team_summary_offense <- get_team_summary(pbp_data, season_year = 2025, weeks = c(1:18), team_var_name = "posteam",
                                                 min_wp = 0, max_wp = 1, exclude_under_two_minutes = TRUE)

example_team_summary_defense <- get_team_summary(pbp_data, season_year = 2025, weeks = c(1:18), team_var_name = "defteam",
                                                 min_wp = 0, max_wp = 1, exclude_under_two_minutes = FALSE)

# combine the team summary offense and defense tables and widen combined table to create columns for...
# ...offense stat values/ranks and defense stat values/ranks
combine_team_summary_offense_defense <- function(pbp_df, season_year, weeks = c(1:18), min_wp = 0, max_wp = 1, 
                                                 exclude_under_two_minutes = FALSE) {
  
  team_summary_offense <- get_team_summary(pbp_df, season_year, weeks, "posteam", min_wp, max_wp, exclude_under_two_minutes)
  team_summary_defense <- get_team_summary(pbp_df, season_year, weeks, "defteam", min_wp, max_wp, exclude_under_two_minutes)
  
  # add column specifying side of ball (possession)
  team_summary_offense$side = "offense"
  team_summary_defense$side = "defense"
  
  # change team variable column name to "team"
  colnames(team_summary_offense)[1] <- "team"
  colnames(team_summary_defense)[1] <- "team"
  
  team_summary_combined <- rbind(team_summary_offense, team_summary_defense)
  
  team_summary_combined <- team_summary_combined %>% pivot_wider(id_cols = c(team, stat_name), names_from = c("side"), 
                                                                 values_from = c("value", "stat_rank"))
  
  team_summary_combined <- as.data.frame(team_summary_combined)
  
  return(team_summary_combined)
}

# return a gt object summarizing the specified team's statistics
create_team_summary_gt <- function(pbp_df, team_abbreviation, season_year, weeks = c(1:17),
                                   min_wp = 0, max_wp = 1, exclude_under_two_minutes = FALSE,
                                   summary_stats_list = c("EPA Per Play", "Rush EPA Per Play", "Pass EPA Per Play")) {
  
  # get summary table with stats and ranks for all teams
  team_summary_table <- combine_team_summary_offense_defense(pbp_df, season_year, weeks, min_wp, max_wp, exclude_under_two_minutes)
  
  # select stats for specified team
  team_summary_table <- team_summary_table %>% filter(team == team_abbreviation)
  
  team_summary_table <- team_summary_table %>% select(-c(team)) %>% filter(stat_name %in% summary_stats_list)
  
  # add subtitles to plot
  team_plot_subtitle <- ""
  if(all.equal(weeks, c(1:17)) != TRUE) {
    team_plot_subtitle <- paste0(team_plot_subtitle, paste("Weeks", paste(weeks, collapse = ", ")), " <br> ")
  }
  team_plot_subtitle = paste(team_plot_subtitle, paste0("Win probability between ", min_wp * 100, "% and ", max_wp * 100, "%"), sep = "")
  
  if (exclude_under_two_minutes == TRUE) {
    team_plot_subtitle <- paste(team_plot_subtitle, "Excludes final two minutes of each half.", sep = " <br> ")
  }
  
  # create gt object summarizing team statistics
  team_summary_gt <- team_summary_table %>%
    gt(rowname_col = c("stat_name")) %>% 
    data_color(
      columns = vars(stat_rank_offense, stat_rank_defense),
      colors = scales::col_numeric(
        #palette = c("#000081", "#1974D1", "#FFFFFF", "#AD1115", "#850102"),
        palette = c("#0145ED", "#4CB2F9", "#FFFFFF", "#FA7988", "#EB001C"),
        domain = c(1, 32)
      )
    ) %>%
    tab_spanner(label = "Offense",
                columns = vars(value_offense, stat_rank_offense)) %>%
    tab_spanner(label = "Defense",
                columns = vars(value_defense, stat_rank_defense)) %>%
    fmt_percent(columns = vars(value_offense, value_defense),
                rows = contains("%"),
                decimals = 1) %>%
    fmt_number(columns = vars(value_offense, value_defense),
               rows = contains("EPA"),
               decimals = 3) %>%
    fmt_number(columns = vars(value_offense, value_defense),
               rows = contains("Yards To Go"),
               decimals = 3) %>%
    fmt_percent(columns = vars(value_offense, value_defense),
                rows = contains("Success Rate"),
                decimals = 1) %>%
    fmt_number(columns = vars(stat_rank_offense, stat_rank_defense),
               decimals = 0) %>%
    cols_label(value_offense = "",
               stat_rank_offense = "Rank",
               value_defense = "",
               stat_rank_defense = "Rank") %>%
    tab_header(title = html(paste0("Team Summary - ", season_year, " Season "), web_image(url = nfl_logos$team_logo_espn[which(nfl_logos$team_abbr == team_abbreviation)], height = px(50))),
                subtitle = html(team_plot_subtitle)
    ) %>%
    # add outer border to table (gray)
    opt_table_outline(style = "solid", width = px(3)) %>%
    # add left and right borders to body
    tab_style(
      style = list(cell_text(weight = "bold")),
      locations = cells_column_labels(columns = TRUE)) %>%
    tab_source_note(source_note = "Data from @nflfastR.") %>%
    tab_source_note(source_note = "Table by @TripleRSports.") %>%
    tab_row_group(
      group = "Third Down",
      rows = grepl("^Third Down", stat_name)
      ) %>%
    tab_row_group(
      group = "Early Downs",
      rows = grepl("^Early Down", stat_name)
    ) %>%
    tab_row_group(
      group = "First Down",
      rows = grepl("^First Down", stat_name)
    ) %>%
    tab_row_group(
      group = "All Downs",
      rows = !grepl("^Early Down|^First Down|^Third Down", stat_name)
      )
  
  return(team_summary_gt)
}

########################################################################################################################
# generate gt tables
########################################################################################################################

# generate example gt table of team stats summary
gt1 <- create_team_summary_gt(pbp_data, team_abbreviation = "SEA", season_year = 2025, weeks = c(1:18),
                              min_wp = 0, max_wp = 1, exclude_under_two_minutes = FALSE,
                              summary_stats_list = c("Pass % Over Expected", "Pass %",
                                                     "EPA Per Play", "Rush EPA Per Play", "Pass EPA Per Play", 
                                                     #"First Down EPA Per Play", "First Down Pass %", "First Down Pass % Over Expected",
                                                     "Early Down EPA Per Play", "Early Down Rush EPA Per Play", "Early Down Pass EPA Per Play",  
                                                     "Early Down Pass %", "Early Down Pass % Over Expected",
                                                     "Third Down Success Rate", "Third Down EPA Per Play", "Third Down Pass EPA Per Play", 
                                                     "Third Down Average Yards To Go"))

# view gt table
gt1 %>% tab_source_note(source_note = "Inspired by visualizations from @Statsowar on Twitter.")

# generate summaries for playoff teams
playoff_teams <- c("NE", "BUF", "PIT", "IND", "JAX", "DEN", "LAC", "PHI", "DET", "CHI", "GB", "TB", "LA", "SEA")
playoff_season <- 2025

for(t in 1:length(playoff_teams)) {
  gt1 <- create_team_summary_gt(pbp, team_abbreviation = playoff_teams[t], 
                                season_year = playoff_season, weeks = c(1:18),
                                min_wp = 0, max_wp = 1, exclude_under_two_minutes = FALSE,
                                summary_stats_list = c("Pass % Over Expected", "Pass %",
                                                       "EPA Per Play", "Rush EPA Per Play", "Pass EPA Per Play", 
                                                       #"First Down EPA Per Play", "First Down Pass %", "First Down Pass % Over Expected",
                                                       "Early Down EPA Per Play", "Early Down Rush EPA Per Play", "Early Down Pass EPA Per Play",  
                                                       "Early Down Pass %", "Early Down Pass % Over Expected",
                                                       "Third Down Success Rate", "Third Down EPA Per Play", "Third Down Pass EPA Per Play", 
                                                       "Third Down Average Yards To Go"))
  
  # save gt table to a file
  gt1 %>% tab_source_note(source_note = "Inspired by visualizations from @Statsowar on Twitter.")
}