# 1. loading the packages
library(digest)
library(tidyverse)
library(ggplot2)
library(modelsummary)
library(fixest)
library(pandoc)
library(knitr)
library(gt)
library(dplyr)
library(broom)


#  reading the data
df <- read_tsv("pga_results_2001-2025.tsv")

# 3. cleaning the data and create "Tournament_type
df_clean <- df %>%
  # looking only 2018 and forward
  filter(season >= 2018) %>%
  
  # creating 3 different categorys:
  mutate(
    Tournament_Type = case_when(
      #skapar Majors
      str_detect(tournament,"Masters Tournament|U.S. Open|The Open Championship|PGA Championship") | tournament == "The Open" | tournament == "The Open Championship" ~ "Major",
      
      #creating Signature events
      #looking at specific years because signature events has changed over the years
      season == 2023 & str_detect(tournament, "Sentry|Phoenix|Genesis|Arnold Palmer|PLAYERS|Match Play|RBC Heritage|Wells Fargo|Memorial|Travelers|FedEx|BMW Championship|TOUR Championship") ~ "Signature",
      season == 2024 & str_detect(tournament, "Sentry|Pebble Beach|Genesis Invitational|Arnold Palmer|RBC Heritage|Wells Fargo|Memorial|Travelers") ~ "Signature",
      season == 2025 & str_detect(tournament, "Sentry|Pebble Beach|Genesis Invitational|Arnold Palmer|RBC Heritage|Truist|Memorial|Travelers") ~ "Signature",
      
      
      # Regular = Everything else 
      TRUE ~ "Regular"
    )
  ) %>%
  
  #forcing "Regular" to be reference group
  mutate(Tournament_Type = fct_relevel(Tournament_Type,
                                       "Regular", "Signature", "Major"))

# looking how many of each type
table(df_clean$Tournament_Type)

# Skapar Strokes Gained-variabel 
df_clean <- df_clean %>%
  # keeping only players that had a score in round 4 (made the cut)
  filter(!is.na(round4) & !is.na(total)) %>%
  
  # group each tournament and year 
  group_by(tournament, season) %>%
  
  # 3. calculating Strokes Gained
  mutate(
    Tournament_Average = mean(total, na.rm = TRUE),
    Strokes_Gained = Tournament_Average - total
  ) %>%
  # removing the grouping
  ungroup()

# looking at the results and see if its correct
head(df_clean %>% select(name, tournament, season, total, Tournament_Average, Strokes_Gained))

# 1. nicer version of the data for the table
df_table <- df_clean %>%
  rename(`Strokes Gained` = Strokes_Gained, 
         `Total Score` = total)

# creating table with gt
table1_gt <- datasummary(
  `Strokes Gained` + `Total Score` ~ Tournament_Type * (Mean + SD + N),
  data = df_table,
  title = "Table 1: Descriptive Statistics by Tournament Type",
  output = "gt" # Här säger vi till R att använda gt-motorn
)

# 3. academic style table
table1_final <- table1_gt %>%
  #title
  tab_header(
    title = md("**Table 0: Descriptive Statistics by Tournament Type**")
  ) %>%
  # 2 decimals format
  fmt_number(columns = everything(), decimals = 2) %>%

  tab_options(
    table.border.top.color = "black",
    table.border.top.width = px(2),
    table.border.bottom.color = "black",
    table.border.bottom.width = px(2),
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = px(1),
    table_body.border.bottom.color = "black",
    table_body.hlines.style = "none", 
    data_row.padding = px(6)
  )

# 4. word save
gtsave(table1_final, "Table_Descriptive_Professional.docx")

#Panel data statisic: how many times do we see each player?
panel_stats <- df_clean %>%
  group_by(name) %>%
  summarise(n_tournaments = n()) %>%
  summarise(
    `Average Observations per Player` = round(mean(n_tournaments), 1),
    `Total Unique Players` = n()
  )
datasummary_df(
  panel_stats,
  title = "Appendix Table A1: Panel Data Structure Summary",
  output = "Appendix_Table_A1.docx"
)

#Basic OLS
model_ols <- feols(Strokes_Gained ~ i(Tournament_Type), data = df_clean)

#Main model (average over all years 2018-2025)
#fixest clustering automatic std errors on "name" when fixed effects
model_absolute_main <- feols(total ~ i(Tournament_Type) | name + location,
                             data = df_clean, cluster = ~name)
model_sg_robustness <- feols(Strokes_Gained ~ i(Tournament_Type) | name,
                             data = df_clean, cluster = ~name)
model_year_fe <- feols(total ~ i(Tournament_Type) | name + location + season,
                       data = df_clean, cluster = ~name)

#modell 2: year for year (only 2023-2025 after signature events was introduced)
df_recent <- df_clean %>% filter(season >= 2023)
model_yearly_abs <- feols(total ~ i(Tournament_Type) | name,
                          data = df_recent, split = ~season, cluster = ~name)

# 1. Create a dictionary to automatically rename variables for the plots
setFixest_dict(c("Tournament_TypeSignature" = "Signature Event",
                 "Tournament_TypeMajor" = "Major Championship"))

# Increase the bottom margin slightly so our captions fit properly
par(mar = c(8, 4, 4, 2) + 0.1)

# GRAPH 1: Main Model
iplot(model_absolute_main, 
      main = "",
      ylab = "Estimated Effect on Absolute Score (Strokes)",
      xlab = "Tournament Environment", 
      col = "darkblue", # Professional color
      pch = 16,         # Filled circles
      lwd = 2)          # Thicker lines



#Exporting to word
cm <- c(
  "Tournament_Type::Signature" = "Signature Event",
  "Tournament_Type::Major" = "Major Championship",
  "(Intercept"             = "Constant (Regular Event)"
)

#Defining what statistic we want to keep in the bottom 
gm <- list(
  list("raw" = "nobs",          "clean" = "Observations",        "fmt" = 0),
  list("raw" = "r.squared",     "clean" = "R²",                  "fmt" = 3),
  list("raw" = "adj.r.squared", "clean" = "Adj. R²",             "fmt" = 3),
  list("raw" = "FE: name",      "clean" = "Player Fixed Effects", "fmt" = 0),
  list("raw" = "FE: location",  "clean" = "Course Fixed Effects", "fmt" = 0),
  list("raw" = "FE: season",    "clean" = "Year Fixed Effects",   "fmt" = 0)
)

#creating the table
modelsummary(
  list(
    "Pooled OLS" = feols(total ~ i(Tournament_Type), data = df_clean),
    "Main FE"    = model_absolute_main,
    "Main FE + Year" = model_year_fe
  ),
  coef_map = cm,
  gof_map = gm,
  stars = c('*' = .1, '**' = 0.05, '***' = .01),
  title = "Table 2: Impact of Tournament Incentives on Player Performance (Absolute Score)",
  output = "Table_Regressions.docx",
  notes = list(
    "Notes: The dependent variable is total strokes over 4 rounds.",
    "Higher values = worse performance.",
    "Standard errors clustered at player level.",
    "Course fixed effects control for variation in course difficulty."
  )
)

#Showing heatmaps and identifying the player level
player_skill <- df_clean %>%
  group_by(name) %>%
  summarise(HISTORICAL_SG = mean(Strokes_Gained, na.rm = TRUE),
            Tournaments_Played = n()) %>%
  filter(Tournaments_Played >= 10) %>% 
  
  mutate(Player_Tier = ntile(HISTORICAL_SG, 3),
         Player_Tier = case_when(
           Player_Tier == 3 ~ "1. Elite Players",
           Player_Tier == 2 ~ "2. Average Tour Pros",
           Player_Tier == 1 ~ "3. Lower Tier Pros",
         ))
#making in go together with the main data
df_heatmap <- df_clean %>%
  inner_join(player_skill %>% select(name, Player_Tier, HISTORICAL_SG), by = "name")

#Validation plot 
field_check <- df_heatmap %>%
  group_by(Tournament_Type) %>%
  summarise(Mean_Field_Skill = mean(HISTORICAL_SG, na.rm = TRUE))

ggplot(field_check, aes(x = Tournament_Type, y = Mean_Field_Skill, fill = Tournament_Type)) +
  geom_col(color = "black") + theme_minimal() + labs(
                             y = "Average Relative Performance",
                             x = ""
                             ) + 
  theme(legend.position = "none")

#looking specifically which courses are the hardest
course_stats <- df_clean %>%
  group_by(location) %>%
  summarise(
    Avg_Score = mean(total, na.rm=TRUE),
    Observations = n(),
    #calculating how many unique years the tournament has been played
    Tournaments = n_distinct(season)
  ) %>%
  #Filtering away tournaments that have not been played more than 3 times
  filter(Tournaments >= 3)

#10 hardest courses (highest average score)
hardest_courses <- course_stats %>%
  slice_max(order_by = Avg_Score, n = 10) %>%
  mutate(Category = "Hard")

#10 easiest courses (lowest average score)
easiest_courses <- course_stats %>%
  slice_min(order_by = Avg_Score, n = 10) %>%
  mutate(Category = "Easy")

#putting them together in a dataframe for plotting
plot_data <- bind_rows(hardest_courses, easiest_courses) %>%
  #Sorterar banorna så de hamnar i rätt ordning i grafen
  mutate(location = fct_reorder(location, Avg_Score))

#creating the graph with ggplot
ggplot(plot_data, aes(x = Avg_Score, y = location, fill = Category)) +
  geom_col() +
  
  #average score 
  geom_text(aes(label = round(Avg_Score, 1)),
            hjust = 1.2, color = "white", fontface = "bold") +
  #Red for hard, blue for easy using color code
  scale_fill_manual(
    values = c("Hard" = "darkred", "Easy" = "darkblue"),
    labels = c("Hard" = "Hard", 
               "Easy" = "Easy")
  ) +
  
  #fixing the axes
  coord_cartesian(xlim = c(265, 295)) +
  
  theme_minimal() +
  labs(
    
    x = "Average Total Score",
    y = NULL,
    fill = NULL
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    legend.position = "bottom"
  )

#making robustness test and creating a new dataset for only round 1 and 2 
df_robust <- df %>%
  filter(season >= 2018) %>%
  mutate(
    Tournament_Type = case_when(
      str_detect(tournament,"Masters Tournament|U.S. Open|The Open Championship|PGA Championship") | tournament == "The Open" | tournament == "The Open Championship" ~ "Major",
      season == 2023 & str_detect(tournament, "Sentry|Phoenix|Genesis|Arnold Palmer|PLAYERS|Match Play|RBC Heritage|Wells Fargo|Memorial|Travelers|FedEx|BMW Championship|TOUR Championship") ~ "Signature",
      season == 2024 & str_detect(tournament, "Sentry|Pebble Beach|Genesis Invitational|Arnold Palmer|RBC Heritage|Wells Fargo|Memorial|Travelers") ~ "Signature",
      season == 2025 & str_detect(tournament, "Sentry|Pebble Beach|Genesis Invitational|Arnold Palmer|RBC Heritage|Truist|Memorial|Travelers") ~ "Signature",
      TRUE ~ "Regular"
    )
  ) %>%
  mutate(Tournament_Type = fct_relevel(Tournament_Type, "Regular", "Signature", "Major")) %>%
  
  # keeping all that have played round 1 and 2 
  filter(!is.na(round1) & !is.na(round2)) %>%
  
  # creating score for 36 holes
  mutate(total_36 = round1 + round2) %>%
  
  # calculating Strokes Gained for the first 36 holes
  group_by(tournament, season) %>%
  mutate(
    Tournament_Average_36 = mean(total_36, na.rm = TRUE),
    SG_36 = Tournament_Average_36 - total_36
  ) %>%
  ungroup()


# Robustness model 1: SG on Round 1 & 2 (solving selection bias from the cut)
model_robust_cut <- feols(SG_36 ~ i(Tournament_Type) | name, data = df_robust)



# Robustness model 2: Absolute strokes
#Vi måste lägga till 'location' (Course Fixed Effects) eftersom banorna har olika par.
model_robust_absolute <- feols(total_36 ~ i(Tournament_Type) | name + location, data = df_robust)

#  cleaning the names
cm_robust <- c(
  "Tournament_Type::Signature" = "Signature Event",
  "Tournament_Type::Major"     = "Major Championship"
)

# holding the bottom of the table clean
gm_robust <- list(
  list("raw" = "nobs", "clean" = "Observations", "fmt" = 0),
  list("raw" = "r.squared", "clean" = "R-squared", "fmt" = 3),
  list("raw" = "FE: name", "clean" = "Player FE", "fmt" = 0),
  list("raw" = "FE: location", "clean" = "Course FE", "fmt" = 0),
  list("raw" = "FE: season",   "clean" = "Year FE",      "fmt" = 0)
)

# 3. creating the word file
modelsummary(
  list(
    "Main (Abs Score)" = model_absolute_main,
    "No Cut (Abs)"     = feols(total_36 ~ i(Tournament_Type) | name + location + season,
                               data = df_robust, cluster = ~name),
    "SG (Robustness)"  = feols(Strokes_Gained ~ i(Tournament_Type) | name + season,
                               data = df_clean, cluster = ~name),
    "Main FE + Year"   = model_year_fe
  ),
  coef_map = cm_robust,
  gof_map = gm_robust,
  stars = c('*' = .1, '**' = 0.05, '***' = .01),
  title = "Table 3: Robustness Checks",
  output = "Table2_Robustness.docx",
  notes = list(
    "Notes: Main and No Cut columns use total strokes as dependent variable.",
    "No Cut uses total score over first 2 rounds (all starters, before cut).",
    "SG column uses Strokes Gained as dependent variable for comparison.",
    "Standard errors clustered at player level.",
    "Course fixed effects control for variation in course difficulty."
  )
)

# Round-level analys: testar om major-effekten är koncentrerad till senare rundor
model_r1 <- feols(round1 ~ i(Tournament_Type) | name + location + season, 
                  data = df_clean, cluster = ~name)
model_r4 <- feols(round4 ~ i(Tournament_Type) | name + location + season, 
                  data = df_clean, cluster = ~name)

modelsummary(
  list("Round 1" = model_r1, "Round 4" = model_r4),
  coef_map = cm, gof_map = gm,
  stars = c('*' = .1, '**' = 0.05, '***' = .01),
  title = "Table 4: Round-Level Effects",
  output = "Table4_Round_Level.docx",
  notes = list(
    "Notes: Dependent variable is strokes per round.",
    "Round 1 uses all starters. Round 4 uses players who made the cut.",
    "Higher values = worse performance.",
    "Standard errors clustered at player level."
  )
)


# running FE-regression separately per tier
m_elite <- feols(total ~ i(Tournament_Type) | name + location + season, 
                 data = filter(df_heatmap, Player_Tier == "1. Elite Players"),
                 cluster = ~name)

m_average <- feols(total ~ i(Tournament_Type) | name + location + season, 
                   data = filter(df_heatmap, Player_Tier == "2. Average Tour Pros"),
                   cluster = ~name)

m_lower <- feols(total ~ i(Tournament_Type) | name + location + season, 
                 data = filter(df_heatmap, Player_Tier == "3. Lower Tier Pros"),
                 cluster = ~name)

# gather coefficients
heatmap_fe <- bind_rows(
  tidy(m_elite) %>% mutate(Player_Tier = "1. Elite Players"),
  tidy(m_average) %>% mutate(Player_Tier = "2. Average Tour Pros"),
  tidy(m_lower) %>% mutate(Player_Tier = "3. Lower Tier Pros")
) %>%
  mutate(Tournament_Type = case_when(
    grepl("Signature", term) ~ "Signature",
    grepl("Major", term) ~ "Major",
    TRUE ~ NA_character_
  )) %>%
  filter(!is.na(Tournament_Type))

# Regular = 0 -> baseline
baseline <- data.frame(
  Player_Tier = c("1. Elite Players", "2. Average Tour Pros", "3. Lower Tier Pros"),
  Tournament_Type = "Regular",
  estimate = 0
)

heatmap_final <- bind_rows(
  heatmap_fe %>% select(Player_Tier, Tournament_Type, estimate),
  baseline
) %>%
  mutate(Tournament_Type = fct_relevel(Tournament_Type, "Regular", "Signature", "Major"))

# Plotting
ggplot(heatmap_final, aes(x = Tournament_Type, y = Player_Tier, fill = estimate)) +
  geom_tile(color = "white", size = 1) +
  scale_fill_gradient2(low = "darkblue", mid = "white", high = "darkred", midpoint = 0) +
  geom_text(aes(label = round(estimate, 2)), color = "black", size = 5, fontface = "bold") +
  theme_minimal() +
  labs(
       x = "Tournament Environment",
       y = "Player Skill Tier",
       fill = "Extra Strokes") +
  theme(plot.title = element_text(face = "bold", size = 14),
        axis.text = element_text(size = 11))

# Identifiera banor som förekommer i mer än en turneringstyp
overlap_locations <- df_clean %>%
  group_by(location) %>%
  summarise(types = n_distinct(Tournament_Type)) %>%
  filter(types > 1) %>%
  pull(location)

# Subsample: exkludera major-only banor
df_no_major_only <- df_clean %>%
  filter(
    Tournament_Type != "Major" | location %in% overlap_locations
  )

# Kör samma specifikation på subsamlet
model_no_major_only <- feols(total ~ i(Tournament_Type) | name + location + season,
                             data = df_no_major_only, cluster = ~name)

# Jämför med huvudmodellen
modelsummary(
  list(
    "Main FE + Year" = model_year_fe,
    "No Major-Only Courses" = model_no_major_only
  ),
  coef_map = cm_robust,
  gof_map = gm_robust,
  stars = c('*' = .1, '**' = 0.05, '***' = .01),
  title = "Sensitivity: Excluding Major-Only Courses"
)

model_no_course_fe <- feols(total ~ i(Tournament_Type) | name + season,
                            data = df_clean, cluster = ~name)

modelsummary(
  list(
    "Main FE + Year" = model_year_fe,
    "No Course FE" = model_no_course_fe
  ),
  coef_map = cm_robust,
  gof_map = gm_robust,
  stars = c('*' = .1, '**' = 0.05, '***' = .01),
  title = "Sensitivity: Without Course Fixed Effects"
)

modelsummary(
  list(
    "OLS + Year" = feols(total_36 ~ i(Tournament_Type) | season, 
                         data = df_robust, cluster = ~name),
    "Main FE"    = feols(total_36 ~ i(Tournament_Type) | name + location,
                         data = df_robust, cluster = ~name),
    "Main FE + Year" = feols(total_36 ~ i(Tournament_Type) | name + location + season,
                             data = df_robust, cluster = ~name)
  ),
  coef_map = cm_robust,
  gof_map = gm_robust,
  stars = c('*' = .1, '**' = 0.05, '***' = .01),
  title = "Table 3: Robustness Checks (All Starters, Before Cut)",
  output = "Table2_Robustness.docx",
  notes = list(
    "Notes: Dependent variable is total strokes over first 2 rounds.",
    "Sample includes all starters before the cut (n=44,810).",
    "Higher values = worse performance.",
    "Standard errors clustered at player level.",
    "Course fixed effects control for variation in course difficulty."
  )
)


df_table <- df_clean %>%
  rename(`Total Score` = total,
         `Round 1 Score` = round1,
         `Round 4 Score` = round4,
         `Earnings (USD)` = earnings,
         `FedEx Points` = fedex_points)

table1_gt <- datasummary(
  `Total Score` + `Round 1 Score` + `Round 4 Score` + 
    `Earnings (USD)` + `FedEx Points` ~ 
    Tournament_Type * (Mean + SD + N),
  data = df_table,
  title = "Table 1: Descriptive Statistics by Tournament Type",
  output = "gt"
)

table1_final <- table1_gt %>%
  tab_header(
    title = md("**Table 1: Descriptive Statistics by Tournament Type**")
  ) %>%
  fmt_number(columns = everything(), decimals = 2) %>%
  tab_options(
    table.border.top.color = "black",
    table.border.top.width = px(2),
    table.border.bottom.color = "black",
    table.border.bottom.width = px(2),
    column_labels.border.bottom.color = "black",
    column_labels.border.bottom.width = px(1),
    table_body.border.bottom.color = "black",
    table_body.hlines.style = "none",
    data_row.padding = px(6)
  )

gtsave(table1_final, "Table1_Descriptive.docx")
