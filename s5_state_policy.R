# Project: Election Franchise
# Author: NaLette Brodnax
# Sequence: 5

library(tidyverse)
library(readxl)

# felon eligibility restrictions
felon <- read_xlsx('policies/election_policies_by_year.xlsx', 
                   sheet = 'felon_restrictions') %>% 
  select(-state_name, -notes)

# registration
online <- read_xlsx('policies/election_policies_by_year.xlsx', 
                    sheet = 'online_reg') %>% 
  select(-state_name) %>% filter(year != 2008)

same_day <- read_xlsx('policies/election_policies_by_year.xlsx', 
                      sheet = 'same_day_reg') %>% 
  select(-state_name) %>% filter(year != 2008)

# convenience voting
eac <- read_csv('eac/2020/2020_Policy_Survey_for_Public_Release_nolabel[1].csv') %>% 
  select(state = STATE, Q17, Q18, Q19, Q24_1) %>% 
  mutate(year = 2020,
         no_excuse_abs = ifelse(Q17 == 2 | Q19 == 2, 1, 0),
         all_mail = ifelse(Q18 == 1, 1, 0),
         early_voting = ifelse(Q24_1 == 1, 1, 0)) %>% 
  select(year, state, no_excuse_abs, early_voting, all_mail) %>% 
  filter(!state %in% c('AS', 'GU', 'MP', 'PR', 'VI'))

convenience <- read_xlsx('policies/election_policies_by_year.xlsx', sheet = 'convenience') %>% 
  select(-state_name) %>% filter(year != 2008) %>% bind_rows(eac)
  
# voter id
voter_id <- read_xlsx('policies/election_policies_by_year.xlsx', sheet = 'voter_id') %>% 
  select(-state_name, -voter_id) %>% filter(year != 2008)

# provisional balloting
provisional <- read_xlsx('policies/election_policies_by_year.xlsx', sheet = 'prov_ballot_count') %>% 
  select(-state_name) %>% filter(year != 2008)

#all policies
policy <- felon %>% 
  left_join(online, by = c('year', 'state')) %>% 
  left_join(same_day, by = c('year', 'state')) %>% 
  left_join(convenience, by = c('year', 'state')) %>% 
  left_join(voter_id, by = c('year', 'state')) %>% 
  left_join(provisional, by = c('year', 'state'))

write_csv(policy, 'out/state_policies.csv')
rm(list = ls())
