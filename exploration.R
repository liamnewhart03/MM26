library(tidyverse)
library(ranger)
library(ggplot2)
library(xgboost)

home <- read_csv('MarchMadness2026/Barttorvik Home Updated.csv')
awayn <- read_csv('MarchMadness2026/Barttorvik Away-Neutral Updated.csv')
results <- read_csv('MarchMadness2026/Tournament Matchups Updated.csv')

#fix results being in two rows
results_u <- results %>% 
  mutate(gameID = ceiling(row_number()/2))

results_wide <- results_u %>% 
  group_by(YEAR, gameID) %>% 
  mutate(teamNumber = row_number()) %>% 
  pivot_wider(
    names_from = teamNumber,
    values_from = c(TEAM, SCORE, SEED),
    names_sep = '_'
  )
na.omit(results_wide$TEAM_1)[1]

results_clean <- results_wide %>% 
  group_by(YEAR, gameID) %>% 
  summarize(
    TEAM_1 = na.omit(TEAM_1)[1],
    TEAM_2 = na.omit(TEAM_2)[1],
    SCORE_1 = na.omit(SCORE_1)[1],
    SCORE_2 = na.omit(SCORE_2)[1],
    SEED_1 = na.omit(SEED_1)[1],
    SEED_2 = na.omit(SEED_2)[1],
    .groups = 'drop'
  ) %>% 
  mutate(h_team = case_when(SEED_1 > SEED_2 ~ TEAM_1, TRUE ~ TEAM_2), 
    l_team = case_when(SEED_1 < SEED_2 ~ TEAM_1, TRUE ~ TEAM_2), 
    h_score = case_when(SEED_1 > SEED_2 ~ SCORE_1, TRUE ~ SCORE_2), 
    l_score = case_when(SEED_1 < SEED_2 ~ SCORE_1, TRUE ~ SCORE_2),
    h_seed = case_when(SEED_1 > SEED_2 ~ SEED_1, TRUE ~ SEED_2), 
    l_seed = case_when(SEED_1 < SEED_2 ~ SEED_1, TRUE ~ SEED_2), 
    l_win = as.factor(l_score > h_score),
    l_margin = l_score - h_score) %>% 
  select(-(TEAM_1:SEED_2))

#get team stats compiled

id_cols <- select(home, YEAR, TEAM)

home_stats <- home %>% 
  select(`BADJ EM`, `BADJ O`, `BADJ D`, BARTHAG, `EFG%`, `EFG%D`, FTR, FTRD, 
         `TOV%`, `TOV%D`, `OREB%`, `DREB%`, `OP OREB%`, `OP DREB%`, `2PT%`,
         `2PT%D`, `3PT%`, `3PT%D`, `AST%`, `OP AST%`, `2PTR`, `3PTR`, `2PTRD`,
         `3PTRD`, `BADJ T`, `AVG HGT`, `EXP`, PPPO, PPPD)
awayn_stats <- awayn %>% 
  select(`BADJ EM`, `BADJ O`, `BADJ D`, BARTHAG, `EFG%`, `EFG%D`, FTR, FTRD, 
         `TOV%`, `TOV%D`, `OREB%`, `DREB%`, `OP OREB%`, `OP DREB%`, `2PT%`,
         `2PT%D`, `3PT%`, `3PT%D`, `AST%`, `OP AST%`, `2PTR`, `3PTR`, `2PTRD`,
         `3PTRD`, `BADJ T`, `AVG HGT`, `EXP`, PPPO, PPPD)

total_games <- home$GAMES + awayn$GAMES

weighted_stats <- (home_stats * home$GAMES + awayn_stats * awayn$GAMES)/total_games

weighted_df <- bind_cols(id_cols, total_games, weighted_stats) %>% 
  rename(games = ...3)


#add to result df
full_results <- results_clean %>% 
  left_join(weighted_df, by=c('YEAR', 'h_team' = 'TEAM'),
            suffix = c('', '_higher')) %>% 
  left_join(weighted_df, by=c('YEAR', 'l_team' = 'TEAM'),
            suffix = c('_higher', '_lower'))

#organize columns by making statistics net -- ALL NET FOR LOWER - HIGHER
#assumed all lower seeds would have better stats (and testing for lower win)
net_results <- full_results %>% 
  mutate(NET_BADJO = `BADJ O_lower` - `BADJ O_higher`,
    NET_BADJD = `BADJ D_higher` - `BADJ D_lower`,
    NET_BADJEM = NET_BADJO + NET_BADJD,
    NET_BARTHAG = BARTHAG_lower - BARTHAG_higher,
    EFG = (`EFG%_lower` + `EFG%D_higher`)/2,
    EFGD = (`EFG%D_lower` + `EFG%_higher`)/2,
    FTR = (FTR_lower + FTRD_higher)/2,
    FTRD = (FTRD_lower + FTR_higher)/2,
    TOV = (`TOV%_lower` + `TOV%D_higher`)/2,
    TOVD = (`TOV%D_lower` + `TOV%_higher`)/2,
    OREB = (`OREB%_lower` + `OP OREB%_higher`)/2,
    OREB_OP = (`OP OREB%_lower` + `OREB%_higher`)/2,
    DREB = (`DREB%_lower` + `OP DREB%_higher`)/2,
    DREB_OP = (`OP DREB%_lower` + `DREB%_higher`)/2,
    twoPT = (`2PT%_lower` + `2PT%D_higher`)/2,
    twoPTD = (`2PT%D_lower` + `2PT%_higher`)/2,
    threePT = (`3PT%_lower` + `3PT%D_higher`)/2,
    threePTD = (`3PT%D_lower` + `3PT%_higher`)/2,
    threePTR = (`3PTR_lower` + `3PTRD_higher`)/2,
    threePTRD = (`3PTRD_lower` + `3PTR_higher`)/2,
    TEMPO = (`BADJ T_lower` + `BADJ T_higher`)/2,
    NET_HGT = `AVG HGT_lower` - `AVG HGT_higher`,
    NET_EXP = EXP_lower - EXP_higher,
    PPPO = (PPPO_lower + PPPD_higher)/2,
    PPPD = (PPPD_lower + PPPO_higher)/2
  ) %>% 
  select(-(games_higher:PPPD_lower))


#trying importance test
model_features <- net_results %>%
  filter(YEAR != 2026) %>% 
  select(-(YEAR:l_score), -l_margin)

rf_model <- ranger(
  l_win ~ .,
  data = model_features,
  num.trees = 2000,
  mtry = NULL,
  min.node.size = 2,
  probability  = T,
  importance = 'permutation'
)

importance <- data.frame(
  feature = names(rf_model$variable.importance),
  importance = rf_model$variable.importance) %>% 
  arrange(desc(importance))


ggplot(importance, aes(x = reorder(feature, importance), y = importance)) +
  geom_col() +
  coord_flip()


#removing vars to retest
model_features2 <- model_features %>% 
  select(-importance$feature[23:27])

rf_model2 <- ranger(
  l_win ~ .,
  data = model_features2,
  num.trees = 2000,
  mtry = NULL,
  min.node.size = 2,
  probability  = T,
  importance = 'permutation'
)

importance2 <- data.frame(
  feature = names(rf_model2$variable.importance),
  importance = rf_model2$variable.importance) %>% 
  arrange(desc(importance))


ggplot(importance2, aes(x = reorder(feature, importance), y = importance)) +
  geom_col() +
  coord_flip()

#final model test is simplifying with full net stats
model_features3 <- model_features %>% 
  mutate(NET_EFG = EFG - EFGD,
         NET_FTR = FTR - FTRD,
         NET_TOV = TOV - TOVD,
         NET_OREB = OREB - OREB_OP,
         NET_DREB = DREB - DREB_OP,
         NET_twoPT = twoPT - twoPTD,
         NET_threePT = threePT - threePTD,
         NET_threePTR = threePTR - threePTRD,
         NET_PPP = PPPO - PPPD
  ) %>% 
  select(-(EFG:threePTRD), -PPPO, -PPPD)

rf_model3 <- ranger(
  l_win ~ .,
  data = model_features3,
  num.trees = 2000,
  mtry = NULL,
  min.node.size = 2,
  probability  = T,
  importance = 'permutation'
)

importance3 <- data.frame(
  feature = names(rf_model3$variable.importance),
  importance = rf_model3$variable.importance) %>% 
  arrange(desc(importance))


ggplot(importance3, aes(x = reorder(feature, importance), y = importance)) +
  geom_col() +
  coord_flip()

#GOING WITH MODEL 2 (removing unhelpful variables, no net variables)
#add historic pre-tourney data
complete_data <- data.frame()

for (year in 2008:2026){
  if (year == 2020){
    next
  }
  year_data <- net_results %>% 
    filter(YEAR == year)
  #had all lengths initially, but chose to only use three weeks
  for(length in c('threeWeeks')){
    temp <- read_csv(paste0('MarchMadness2026/oldBarttorvik/', year, 'bart', length, '.csv')) %>% 
      mutate(WAB = gsub('^\\+', '', WAB)) %>% 
      select(-c(Rk, Conf, Rec, G)) %>% 
      rename_with(~ paste0(., '_', length), -Team) %>% 
      filter(Team != 'Team')
    
    colnames(temp) = gsub('[%\\. ]', '', colnames(temp))
      
    temp[[2]] <- sapply(strsplit(temp[[2]], ' '), function(x) x[[1]])
    year_data <- year_data %>% 
      left_join(
        temp %>% 
          rename_with(~ paste0('h_', .), -Team),
          by=c('h_team' = 'Team')) %>% 
      left_join(
        temp %>% 
          rename_with(~ paste0('l_', .), -Team),
          by=c('l_team' = 'Team'))
  }
  complete_data <- rbind(complete_data, year_data)
}

complete_data <- complete_data %>%
  mutate(across(-c(h_team, l_team, l_win), as.numeric)) %>% 
  mutate(
    AdjOE_3W = (l_AdjOE_threeWeeks + h_AdjDE_threeWeeks)/2,
    AdjDE_3W = (l_AdjDE_threeWeeks + h_AdjOE_threeWeeks)/2,
    Barthag_3W = l_Barthag_threeWeeks - h_Barthag_threeWeeks,
    EFG_3W = (l_EFG_threeWeeks + h_EFGD_threeWeeks)/2,
    EFGD_3W = (l_EFGD_threeWeeks + h_EFG_threeWeeks)/2,
    TOR_3W = (l_TOR_threeWeeks + h_TORD_threeWeeks)/2,
    TORD_3W = (l_TORD_threeWeeks + h_TOR_threeWeeks)/2,
    ORB_3W = (l_ORB_threeWeeks + h_DRB_threeWeeks)/2,
    DRB_3W = (l_DRB_threeWeeks + h_ORB_threeWeeks)/2,
    FTR_3W = (l_FTR_threeWeeks + h_FTRD_threeWeeks)/2,
    FTRD_3W = (l_FTRD_threeWeeks + h_FTR_threeWeeks)/2,
    twoP_3W = (l_2P_threeWeeks + h_2PD_threeWeeks)/2,
    twoPD_3W = (l_2PD_threeWeeks + h_2P_threeWeeks)/2,
    threeP_3W = (l_3P_threeWeeks + h_3PD_threeWeeks)/2,
    threePD_3W = (l_3PD_threeWeeks + h_3P_threeWeeks)/2,
    WAB_3W = l_WAB_threeWeeks - h_WAB_threeWeeks
  ) %>% 
  select(-(h_AdjOE_threeWeeks:l_WAB_threeWeeks))

#testing new data
model_features4 <- complete_data %>% 
  filter(YEAR != 2026) %>% 
  select(-c(YEAR:l_score, l_margin))

rf_model4 <- ranger(
  l_win ~ .,
  data = model_features4,
  num.trees = 2000,
  mtry = 20,
  min.node.size = 4,
  probability  = T,
  importance = 'permutation'
)

##getting 2026 preds

teams_2026 <- complete_data %>%
  filter(YEAR == 2026) %>%
  reframe(teams = unique(c(h_team, l_team))) %>%
  pull(teams)

matchups <- expand.grid(
  TEAM_1 = teams_2026,
  TEAM_2 = teams_2026
) %>% 
  filter(TEAM_1 != TEAM_2)

seeds_2026 <- results_clean %>%
  filter(YEAR == 2026) %>% 
  select(l_team, l_seed) %>%
  rename(TEAM = l_team, SEED = l_seed) %>%
  bind_rows(
    results_clean %>%
      filter(YEAR == 2026) %>% 
      select(h_team, h_seed) %>%
      rename(TEAM = h_team, SEED = h_seed)
  ) %>%
  distinct()

matchups <- matchups %>% 
  left_join(seeds_2026, by = c('TEAM_1' = 'TEAM')) %>%
  rename(SEED_1 = SEED) %>%
  left_join(seeds_2026, by = c('TEAM_2' = 'TEAM')) %>%
  rename(SEED_2 = SEED)

matchups <- matchups %>%
  mutate(
    h_team = ifelse(SEED_1 > SEED_2, TEAM_1, TEAM_2),
    l_team = ifelse(SEED_1 < SEED_2, TEAM_1, TEAM_2),
    l_seed = pmin(SEED_1, SEED_2),
    h_seed = pmax(SEED_1, SEED_2),
    YEAR = 2026
  ) %>% 
  select(-(TEAM_1:SEED_2))
  

weighted_2026 <- weighted_df %>% 
  filter(YEAR == 2026)

pred_data <- matchups %>%
  left_join(weighted_2026, by = c('l_team' = 'TEAM')) %>%
  left_join(weighted_2026, by = c('h_team' = 'TEAM'),
            suffix = c('_lower', '_higher'))

pred_data <- pred_data %>% 
  mutate(
    NET_BADJO = `BADJ O_lower` - `BADJ O_higher`,
    NET_BADJD = `BADJ D_higher` - `BADJ D_lower`,
    NET_BADJEM = NET_BADJO + NET_BADJD,
    NET_BARTHAG = BARTHAG_lower - BARTHAG_higher,
    
    EFG = (`EFG%_lower` + `EFG%D_higher`) / 2,
    EFGD = (`EFG%D_lower` + `EFG%_higher`) / 2,
    
    FTR = (FTR_lower + FTRD_higher) / 2,
    FTRD = (FTRD_lower + FTR_higher) / 2,
    
    TOV = (`TOV%_lower` + `TOV%D_higher`) / 2,
    TOVD = (`TOV%D_lower` + `TOV%_higher`) / 2,
    
    OREB = (`OREB%_lower` + `OP OREB%_higher`) / 2,
    OREB_OP = (`OP OREB%_lower` + `OREB%_higher`) / 2,
    
    DREB = (`DREB%_lower` + `OP DREB%_higher`) / 2,
    DREB_OP = (`OP DREB%_lower` + `DREB%_higher`) / 2,
    
    twoPT = (`2PT%_lower` + `2PT%D_higher`) / 2,
    twoPTD = (`2PT%D_lower` + `2PT%_higher`) / 2,
    
    threePT = (`3PT%_lower` + `3PT%D_higher`) / 2,
    threePTD = (`3PT%D_lower` + `3PT%_higher`) / 2,
    
    threePTR = (`3PTR_lower` + `3PTRD_higher`) / 2,
    threePTRD = (`3PTRD_lower` + `3PTR_higher`) / 2,
    
    TEMPO = (`BADJ T_lower` + `BADJ T_higher`) / 2,
    
    NET_HGT = `AVG HGT_lower` - `AVG HGT_higher`,
    NET_EXP = EXP_lower - EXP_higher,
    
    PPPO = (PPPO_lower + PPPD_higher) / 2,
    PPPD = (PPPD_lower + PPPO_higher) / 2
  ) %>%
  select(-(games_higher:PPPD_lower))

pred_data <- pred_data %>%
  left_join(
    threeW_2026 %>% rename_with(~ paste0('h_', .), -Team),
    by = c('h_team' = 'Team')
  ) %>%
  left_join(
    threeW_2026 %>% rename_with(~ paste0('l_', .), -Team),
    by = c('l_team' = 'Team')
  ) %>% 
  mutate(across(-c(h_team, l_team), as.numeric)) %>% 
  mutate(
    AdjOE_3W = (l_AdjOE_3W + h_AdjDE_3W)/2,
    AdjDE_3W = (l_AdjDE_3W + h_AdjOE_3W)/2,
    Barthag_3W = l_Barthag_3W - h_Barthag_3W,
    EFG_3W = (l_EFG_3W + h_EFGD_3W)/2,
    EFGD_3W = (l_EFGD_3W + h_EFG_3W)/2,
    TOR_3W = (l_TOR_3W + h_TORD_3W)/2,
    TORD_3W = (l_TORD_3W + h_TOR_3W)/2,
    ORB_3W = (l_ORB_3W + h_DRB_3W)/2,
    DRB_3W = (l_DRB_3W + h_ORB_3W)/2,
    FTR_3W = (l_FTR_3W + h_FTRD_3W)/2,
    FTRD_3W = (l_FTRD_3W + h_FTR_3W)/2,
    twoP_3W = (l_2P_3W + h_2PD_3W)/2,
    twoPD_3W = (l_2PD_3W + h_2P_3W)/2,
    threeP_3W = (l_3P_3W + h_3PD_3W)/2,
    threePD_3W = (l_3PD_3W + h_3P_3W)/2,
    WAB_3W = l_WAB_3W - h_WAB_3W
  )

pred_data <- pred_data %>% 
  select(-c(h_AdjOE_3W:l_WAB_3W), -YEAR.x, -YEAR.y)

train_cols <- names(model_features4)
train_cols <- train_cols[train_cols != 'l_win']

pred_features <- pred_data %>%
  select(all_of(train_cols)) %>%
  mutate(across(everything(), as.numeric))

pred_features <- pred_features[, train_cols]

preds <- predict(rf_model4, data = pred_features)$predictions[,2]

predictions <- pred_data %>%
  select(l_team, h_team) %>%
  mutate(l_win_prob = preds, h_win_prob = 1-preds)

predictions <- predictions[!duplicated(predictions), ]

write_csv(predictions, 'MarchMadness2026/predictions_2026.csv')
