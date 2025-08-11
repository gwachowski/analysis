install.packages("nflfastR")
library(nflfastR)
install.packages('dplyr')
library(dplyr)
install.packages("ggplot2")
library(ggplot2)
install.packages('gt')
library(gt)
install.packages(c("tidyverse", "caret", "randomForest", "pROC"))
library(tidyverse)
library(caret)
library(randomForest)
library(pROC)
install.packages("lme4")
install.packages("performance")   # For model evaluation
install.packages("sjPlot")        # For visualization
library(lme4)
library(performance)
library(sjPlot)
install.packages('DHARMa')
library(DHARMa)
install.packages('brms')
library(brms)

#Connecting to Database
if (!require("DBI")) install.packages("DBI")
if (!require("RSQLite")) install.packages("RSQLite")
library(DBI)
library(RSQLite)
update_db()
connection <- DBI::dbConnect(RSQLite::SQLite(), "./pbp_db")
dbListTables(connection)
dbListFields(connection, "nflfastR_pbp") %>%
  head(10)
pbp_db <- tbl(connection, "nflfastR_pbp")

#Vibes change in post season so want to just focus on regular season to start
#In 2014, the height of the field goal post was increased by 5ft - use data from that till the present
#only one field goal has ever been made from 64 yards during regular play, and none from further out
fg_pbp<-pbp_db %>%
  filter(season_type == "REG" & 
        season >= 2014 & 
        play_type == 'field_goal' & 
        kick_distance <= 63 &
        field_goal_result != 'blocked')%>%
  collect()

#Explore
pct_made <- fg_pbp%>%
  mutate(fg_result = ifelse(field_goal_result == 'made', 1, 0))%>%
  group_by(kick_distance)%>%
  summarize(fga = n(), 
            fg = sum(fg_result))%>%
  mutate(fg_pct = (fg / fga) * 100)%>%
  ungroup()%>%
  collect()

plot(x = pct_made$kick_distance, y = pct_made$fg_pct, data = pct_made)

#Clean and Add Factors
fg_clean<-fg_pbp%>%
  mutate(fg_make = as.factor(ifelse(field_goal_result == 'made', 1, 0)),
        lead_or_tie = as.factor(ifelse(score_differential >= -3 & score_differential <= 0, "Yes", "No")),
         g_win = as.factor(if_else(score_differential >= -3 & score_differential <= 0 & 
                                   qtr == 4 & game_seconds_remaining <= 60, 'Yes', 'No')),
         altitude = as.factor(ifelse(home_team == "DEN", "Yes", "No")),
         grass = as.factor(ifelse(surface == 'grass', "Yes", "No")),
         inside = as.factor(ifelse(roof!='outdoors', "Yes", "No")),
         div_game = as.factor(ifelse(div_game == 1, "Yes", "No")),
         on_road = as.factor(if_else(posteam == away_team, "Yes", "No")),
         wind = ifelse(is.na(wind) & roof == 'outdoors', mean(wind, na.rm = TRUE), 
                       ifelse(is.na(wind) & roof != 'outdoors', 0, wind)),
         temp = ifelse(is.na(temp) & roof == 'outdoors', mean(temp, na.rm = TRUE), 
                       ifelse(is.na(temp) & roof != 'outdoors', 70, temp)),
         rain = as.factor(case_when(
           grepl("closed", roof, ignore.case = TRUE) ~ "No",
           grepl("dome", roof, ignore.case = TRUE) ~ "No",
           grepl("snow", weather, ignore.case = TRUE) ~ "Yes",
           grepl("showers", weather, ignore.case = TRUE) ~ "Yes",
           grepl("0% Chance of Rain", weather, ignore.case = TRUE) ~ "No",
           grepl("Cloudy, chance of rain increasing up to 75%", weather, ignore.case = TRUE) ~ "Yes",
           grepl("Cloudy, chance of rain", weather, ignore.case = TRUE) ~ "No",
           grepl("Zero Percent Chance of Rain", weather, ignore.case = TRUE) ~ "No",
           grepl("Rain Chance 40", weather, ignore.case = TRUE) ~ "No",
           grepl("30% Chance of Rain", weather, ignore.case = TRUE) ~ "No",
           grepl("No chance of rain", weather, ignore.case = TRUE) ~ "No",
           grepl("Cloudy, Humid, Chance of Rain", weather, ignore.case = TRUE) ~ "No",
           grepl("rain", weather, ignore.case = TRUE) ~ "Yes",
           TRUE ~ "No"))
         )

## Replacement kicker
team_kickers<- fg_clean %>%
  group_by(posteam, season) %>%
  arrange(posteam, season, game_date) %>%
  # Creates a list of all kicker IDs for a given team in given season
  summarize(
    all_kickers = list(unique(kicker_player_id))
  ) %>%
  rowwise() %>%
  # Now I create variables for who the first kicker was that year and who the
  # last one was
  mutate(
    first_kicker = all_kickers[1],
    last_kicker = all_kickers[length(all_kickers)]
  ) %>%
  group_by(posteam) %>%
  # Now I'm creating variables that look at who the prior year's kicker was
  # and who the next year's kicker is
  mutate(
    prev_kicker = lag(last_kicker),
    next_kicker = lead(first_kicker)
  ) %>%
  select(-all_kickers)

# Now adding back in 
fg_clean <- fg_clean %>%
  left_join(team_kickers, fg_clean, by = c("posteam", "season"),
            suffix = c(".x", ""))

# Create the replacement kicker variable
fg_clean<- fg_clean %>%
  mutate(
    replacementKicker = (kicker_player_id != first_kicker & kicker_player_id != next_kicker) |
      (kicker_player_id != prev_kicker & kicker_player_id != next_kicker),
    # have to deal with the first and last years differently since they are 
    # missing information --- requires more assumptions
    replacementKicker = case_when(
      season == 2014 ~ (kicker_player_id != first_kicker & kicker_player_id != next_kicker) |
        (kicker_player_id != last_kicker & kicker_player_id != next_kicker),
      season == 2024 ~ (kicker_player_id != first_kicker | 
                          (kicker_player_id != prev_kicker & kicker_player_id != last_kicker)),
      TRUE ~ replacementKicker 
    ),
    replacementKicker = as.factor(ifelse(replacementKicker == 1, "Yes", "No"))
  ) 

#Examine relationships - what factors effect kicks besides just distance?
fg_clean%>%
  select(kick_distance, field_goal_result, div_game, lead_or_tie, g_win, replacementKicker,
         altitude, grass, inside, div_game, on_road, rain) %>%
  gather(metric, value, div_game:rain) %>%
  group_by(kick_distance, metric, value) %>%
  summarize(
    fg_pct = sum(field_goal_result == "made") / n(),
    fga = n()
  ) %>%
  arrange(kick_distance) %>%
  ggplot(aes(x = kick_distance, y = fg_pct, group = value, color = value)) +
  geom_line() +
  scale_y_continuous(labels = scales::percent, name = "Field Goal Percentage") +
  scale_x_continuous(breaks = seq(15, 60, by = 5), limits = c(15, 65), name = "Kick Distance") +
  theme(legend.position = "top") +
  facet_wrap(~metric)

#Examine wind and temperature effects (not yes or no so have to look differently)
#Wind
fg_clean %>%
  ggplot(aes(x = kick_distance, y = wind, group = field_goal_result, color = field_goal_result)) +
  geom_point() +
  scale_x_continuous(breaks = seq(15, 60, by = 5), limits = c(15, 65), name = "Kick Distance") +
  theme(legend.position = "top") +
  coord_flip()
#Temp
fg_clean %>%
  ggplot(aes(x = kick_distance, y = temp, group = field_goal_result, color = field_goal_result)) +
  geom_point() +
  scale_x_continuous(breaks = seq(15, 60, by = 5), limits = c(15, 65), name = "Distance") +
  theme(legend.position = "top") +
  coord_flip()

# Create Train - 80 and Test - 20 Splits
set.seed(123)
train <- fg_clean %>% sample_frac(.8)
test <- setdiff(fg_clean, train)

# Create Log Reg Model using all
xFG_model_all <- glm(fg_make ~
                     kick_distance + div_game + grass + temp + wind + replacementKicker +
                     lead_or_tie + g_win + on_road + inside + rain,
                     family = binomial(logit),
                     data = train)
summary(xFG_model_all)

# Final expected FG Model. Includes significant variables only
xFG_model <- glm(fg_make ~
                 kick_distance + rain + wind + replacementKicker,
                 family = binomial(logit),
                 data = train)
summary(xFG_model)

#Predict using test make confusion matrix
predictions <- predict(xFG_model, test)
confusionMatrix(as.factor(if_else(predictions >= .5, 1, 0)), as.factor(test$fg_make))

# Predict xFG using model
xFG <- predict(xFG_model, fg_clean, type = "response")
fg_clean <- data.frame(fg_clean, xFG)

# Field Goals over Expected Chart
fg_clean %>%
  mutate(season = substr(game_id, 1, 4)) %>%
  filter(season == 2024) %>%
  group_by(kicker_player_name, posteam) %>%
  summarize(
    xFG = sum(xFG), ActualFGMade = sum(field_goal_result == "made"),
    fg_over_exp = ActualFGMade - xFG
  ) %>%
  arrange(-fg_over_exp) %>%
  ungroup() %>%
  slice(1:10) %>%
  mutate(Rank = paste0(row_number())) %>%
  gt() %>%
  tab_header(title = "Field Goals Over Expected - 2024 NFL Season") %>%
  cols_move_to_start(columns = vars(Rank)) %>%
  cols_label(
    kicker_player_name = "Kicker",
    posteam = "Team",
    ActualFGMade = "FG Made"
  ) %>%
  fmt_number(columns = vars(xFG, fg_over_exp), decimals = 1) %>%
  cols_align(align = "center", columns = vars(Rank, kicker_player_name, posteam, xFG, ActualFGMade, fg_over_exp)) %>%
  tab_style(style = cell_text(size = "large"), locations = cells_title(groups = "title")) %>%
  tab_style(style = cell_text(align = "center", size = "medium"), locations = cells_body()) %>%
  tab_source_note(source_note = "") %>%
  text_transform(
    locations = cells_body(vars(posteam)),
    fn = function(x) web_image(url = paste0("https://a.espncdn.com/i/teamlogos/nfl/500/", x, ".png"))
  ) %>%
  data_color(columns = vars(fg_over_exp), colors = "grey90", autocolor_text = FALSE) %>%
  cols_width(vars(posteam) ~ px(45))


#multilevel logistic regression fit via monte carlo sim-----------------------------------------------------
# Model with kicker as random effect
model <- glmer(fg_make ~poly(kick_distance, 3) + scale(wind) + inside + replacementKicker + g_win+
               (1 | kicker_player_id), 
               data = fg_clean, 
               family = binomial(link = "logit"))

summary(model)

# Model performance
check_model(model)  # From performance package

# Plot coefficients
plot_model(model, type = "est")

#Predict
fg_clean$pred_prob1 <- predict(model, type = "response")


#steps further----------------------------------------------------------------
ml_model <- brm(
  fg_make ~
    poly(kick_distance, 2) +  scale(wind) + scale(temp) + g_win +
    inside + rain + poly(season, 2) + lead_or_tie + div_game + grass + on_road +
    replacementKicker + (kick_distance | kicker_player_id), 
  data = fg_clean, family = bernoulli, iter = 2000, chains = 4, refresh = 50,
  cores = 4,
  control = list(adapt_delta = 0.80, max_treedepth = 10)
)

summary(ml_model)
roc <- roc(fg_clean$fg_make, fitted(ml_model)[, "Estimate"])
auc(roc)

check_model(ml_model)

# Add predicted probabilities to the dataframe
fg_clean$pred_prob2 <- predict(ml_model)
fg_clean$xFG_ml <- fg_clean$pred_prob2[,"Estimate"]
# View sample predictions
head(fg_clean[, c("fg_make", "xFG_ml")])

# Predict class probabilities
pred_probs <- posterior_epred(ml_model)
# Convert probabilities to class predictions (for binary outcome)
pred_class <- ifelse(colMeans(pred_probs) > 0.5, 1, 0)
# Compare to actual outcomes
actual <- fg_clean$fg_make
# Calculate accuracy
accuracy <- mean(pred_class == actual)
print(accuracy)


# Field Goals over Expected Chart---------------------------------------------------------
fg_clean %>%
  mutate(season = substr(game_id, 1, 4)) %>%
  filter(season == 2024) %>%
  group_by(kicker_player_name, posteam) %>%
  summarize(
    xFG_ml = sum(xFG_ml), ActualFGMade = sum(field_goal_result == "made"),
    fg_over_exp_ml = ActualFGMade - xFG_ml,
    FGA = n()
  ) %>%
  arrange(-fg_over_exp_ml) %>%
  ungroup() %>%
  filter(FGA >= 10)%>%
  slice(1:10) %>%
  mutate(Rank = paste0(row_number())) %>%
  select(-FGA)%>%
  gt() %>%
  tab_header(title = "Field Goals Over Expected - 2024 NFL Season") %>%
  cols_move_to_start(columns = vars(Rank)) %>%
  cols_label(
    kicker_player_name = "Kicker",
    posteam = "Team",
    ActualFGMade = "Made",
    xFG_ml = 'Expected',
    fg_over_exp_ml = 'FG Over Expected'
  ) %>%
  fmt_number(columns = c(xFG_ml, fg_over_exp_ml), decimals = 1) %>%
  cols_align(align = "center", columns = vars(Rank, kicker_player_name, posteam, xFG_ml, ActualFGMade, fg_over_exp_ml)) %>%
  tab_style(style = cell_text(size = "large"), locations = cells_title(groups = "title")) %>%
  tab_style(style = cell_text(align = "center", size = "medium"), locations = cells_body()) %>%
  tab_source_note(source_note = "") %>%
  text_transform(
    locations = cells_body(vars(posteam)),
    fn = function(x) web_image(url = paste0("https://a.espncdn.com/i/teamlogos/nfl/500/", x, ".png"))
  ) %>%
  data_color(columns = vars(fg_over_exp_ml), colors = "grey90", autocolor_text = FALSE) %>%
  cols_width(vars(posteam) ~ px(45))


#Game Scenarios----------------------------------------------------------------
new_data <- data.frame(
  kick_distance = 55,
  wind = 20,
  temp = 26, #average temp min in KC
  g_win = 'No',
  inside = 'No',
  rain = 'No',
  season = 2024,
  lead_or_tie = 'No', 
  div_game = 'Yes',
  grass = 'Yes', 
  on_road = 'Yes',
  replacementKicker = 'No',
  kicker_player_id = 999
)
# posterior_epred returns expected values (probabilities for bernoulli)
predicted_probs <- posterior_epred(ml_model, newdata = new_data, allow_new_levels = TRUE)
mean_probs <- colMeans(predicted_probs)
print(mean_probs)


calculate_EP <- function(p_fg, p_conv, pts_fg = 3, pts_conv = 3, cost_fail_fg = -2, cost_fail_conv = -2) {
  # Expected points for field goal attempt
  EP_fg <- (p_fg * pts_fg) + ((1 - p_fg) * cost_fail_fg)
  
  # Expected points for 4th down conversion attempt
  EP_conv <- (p_conv * pts_conv) + ((1 - p_conv) * cost_fail_conv)
  
  # Return results
  list(
    EP_field_goal = EP_fg,
    EP_4th_and_conversion = EP_conv,
    recommended_action = ifelse(EP_fg > EP_conv, "Attempt Field Goal", "Go for 4th and 2")
  )
}

# Example inputs
p_fg <- 0.649        # Probability of FG success (adjust for wind & distance)
p_conv <- 0.5        # Probability of 4th and 2 conversion given
pts_fg <- 3          # Points for FG
pts_conv <- 3        # Expected points if converted
cost_fail_fg <- -2   # Cost if FG missed (turnover field position)
cost_fail_conv <- -2 # Cost if 4th down fails (turnover on downs)

result <- calculate_EP(p_fg, p_conv, pts_fg, pts_conv, cost_fail_fg, cost_fail_conv)

print(result)

new_data <- data.frame(
  kick_distance = 37,
  wind = 0,
  temp = 70, #temp for dome
  g_win = 'No',
  inside = 'Yes',
  rain = 'No',
  season = 2024,
  lead_or_tie = 'No', 
  div_game = 'Yes',
  grass = 'No', 
  on_road = 'No',
  replacementKicker = 'Yes',
  kicker_player_id = 999
)
# posterior_epred returns expected values (probabilities for bernoulli)
predicted_probs <- posterior_epred(ml_model, newdata = new_data, allow_new_levels = TRUE)
mean_probs <- colMeans(predicted_probs)
print(mean_probs)



