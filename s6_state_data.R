# Project: Election Franchise
# Author: NaLette Brodnax
# Sequence: 6

library(tidyverse)
library(readxl)
source('help_functions.R')

# state fips codes
cnty_fips <- read.csv('out/fips.csv', colClasses = 'character') %>% 
  select(fips, state, name = countyname) %>% 
  unique()
stfips <- read_delim('census/fips_national_state.txt', delim = '|', skip = 1,
                     col_names = c('stfips', 'state', 'name', 'ns')) %>% 
  mutate(stfips = str_pad(stfips, side = 'right', width = 5, pad = '0')) %>% 
  select(stfips, state) %>% 
  filter(!state %in% c('AS', 'GU', 'MP', 'PR', 'UM', 'VI'))
state_codes <- pull(stfips, stfips)

# state regions
regions <- read.csv('census/census_regions.csv')

# state policies
policy <- read_csv('out/state_policies.csv')

# state political controls - competitiveness
polls20 <- read_csv('polls/presidential_poll_averages_2020.csv') %>% 
  select(cycle, state, candidate_name, election_date = modeldate, 
         pct_trend_adjusted)
polls <- read_csv('polls/pres_pollaverages_1968-2016.csv') %>% 
  select(cycle, state, candidate_name, election_date, pct_trend_adjusted) %>% 
  bind_rows(polls20) %>% 
  filter(cycle %in% c(2012, 2016, 2020),
         election_date %in% c('11/6/2012', '11/8/2016', '11/3/2020'),
         candidate_name %in% c('Barack Obama', 'Mitt Romney', 
                               'Donald Trump', 'Hillary Rodham Clinton',
                               'Joseph R. Biden Jr.')) %>% 
  mutate(party = ifelse(candidate_name %in% c('Mitt Romney', 'Donald Trump'),
                        'Republican', 'Democrat'))
rm(polls20)

stfips <- read_delim('census/fips_national_state.txt', delim = '|', skip = 1,
                     col_names = c('stfips', 'state', 'name', 'ns')) %>% 
  mutate(stfips = str_pad(stfips, side = 'right', width = 5, pad = '0')) %>% 
  filter(!state %in% c('AS', 'GU', 'MP', 'PR', 'UM', 'VI')) %>% 
  select(-ns) %>% 
  bind_rows(tibble(stfips='00000', state='US', name='National'))

candidate_avg <- polls %>% 
  group_by(cycle, state, party) %>% 
  summarise(poll_avg = mean(pct_trend_adjusted, na.rm = TRUE)) %>% 
  pivot_wider(id_cols = c(cycle, state), names_from = party,
              values_from = poll_avg) %>% 
  rename(name = state) %>% 
  filter(!name %in% c('ME-1', 'ME-2', 'NE-1', 'NE-2', 'NE-3'))

st_polls <- bind_rows(tibble(name=pull(stfips, name), state=pull(stfips, state), 
                             fips=pull(stfips, stfips), year=rep(2016, 52)),
                      tibble(name=pull(stfips, name), state=pull(stfips, state),
                             fips=pull(stfips, stfips), year=rep(2020, 52))) %>% 
  left_join(candidate_avg, by = c('year' = 'cycle', 'name' = 'name')) %>% 
  mutate(Democrat = ifelse(is.na(Democrat), 47.19562, Democrat),
         Republican = ifelse(is.na(Republican), 46.187298, Republican),
         poll_diff = abs(Democrat - Republican),
         poll_diff_burden = 100 - poll_diff) %>% 
  select(-name)

# election administration
cea_raw <- read_excel('cea/cea_with_components_2016_2018_2020.xls', 
                  col_types = c('numeric', 'text', 'text', rep('numeric', 20))) 
cea_raw$fip_code[cea_raw$fip_code=='2'] <- '2000'

cea <- cea_raw %>% 
  filter(year %in% c(2016, 2020)) %>% 
  select(year, fip_code, eric_score, audit_score, look_up_score) %>% 
  mutate(fip_code = str_pad(fip_code, width = 5, side = 'left', pad = '0'),
         fips = str_pad(str_sub(fip_code, 1, 2), 5, 'right', '0'),
         eric_score = replace_na(eric_score, 0)) %>% 
  select(-fip_code) %>% 
  unique()
  
state_data <- st_polls %>% 
  left_join(policy, by = c('state' = 'state', 'year' = 'year')) %>% 
  left_join(regions, by = 'state') %>% 
  left_join(cea, by = c('year' = 'year', 'fips' = 'fips'))

write_csv(state_data, 'out/election_franchise_state.csv')
rm(list = ls())
