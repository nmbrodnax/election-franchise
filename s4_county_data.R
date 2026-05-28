# Project: Election Franchise
# Author: NaLette Brodnax
# Sequence: 4

library(tidyverse)
library(readxl)
source('help_functions.R')

# county and state fips codes
cnty_fips <- read.csv('out/fips.csv', colClasses = 'character') %>% 
  select(fips, state, name = countyname) %>% 
  unique()
stfips <- read_delim('census/fips_national_state.txt', delim = '|', skip = 1,
                     col_names = c('stfips', 'state', 'name', 'ns')) %>% 
  mutate(fips = str_pad(stfips, side = 'right', width = 5, pad = '0')) %>% 
  select(fips, state, name)

special_cases <- tibble(
  fips = c('18033', '27073', '46102'),
  state = c('IN', 'MN', 'SD'),
  name = c('Dekalb County', 'Lac Qui Parle County', 'Oglala Lakota County'),
  short_name = c('Dekalb', 'Lac Qui Parle', 'Oglala Lakota'),
  state_leip = c('IN', 'MN', 'SD')
)

fips <- cnty_fips %>% 
  bind_rows(stfips) %>% 
  unique() %>% 
  filter(name != 'All Counties') %>% 
  mutate(short_name = str_remove(name, ' County| city| Parish'),
         state_leip = ifelse(str_ends(fips, '000'), 'T', state),
         short_name = ifelse(fips == '24510', 'Baltimore City', short_name),
         name = ifelse(fips == '24510', 'Baltimore City', name),
         short_name = ifelse(fips == '29510', 'St. Louis City', short_name),
         name = ifelse(fips == '29510', 'St. Louis City', name),
         short_name = ifelse(fips == '51515', 'Bedford City', short_name),
         name = ifelse(fips == '51515', 'Bedford City', name),
         short_name = ifelse(fips == '51600', 'Fairfax City', short_name),
         name = ifelse(fips == '51600', 'Fairfax City', name),
         short_name = ifelse(fips == '51620', 'Franklin City', short_name),
         name = ifelse(fips == '51620', 'Franklin City', name),
         short_name = ifelse(fips == '51760', 'Richmond City', short_name),
         name = ifelse(fips == '51760', 'Richmond City', name),
         short_name = ifelse(fips == '51770', 'Roanoke City', short_name),
         name = ifelse(fips == '51770', 'Roanoke City', name)) %>% 
  bind_rows(special_cases) %>% 
  filter(!str_detect(name, ' city'))

# leip data
leip_cols <- c('short_name', 'state_leip', 'population', 'vap', 'vep', 'total_reg',
               'active_reg', 'ballots_cast', 'total_vote', 'turnout_vap',
               'turnout_reg')
leip16 <- read_xlsx('leip/TurnoutData2016.xlsx', 
                    range = 'County VTO!A3:K3258',
                    col_names = leip_cols) %>% 
  mutate(year = 2016) %>% 
  filter(state_leip != 'AK') %>% 
  left_join(fips, by = c('short_name' = 'short_name', 
                         'state_leip' = 'state_leip')) %>% 
  filter(!short_name %in% c('Overseas', 'Federal')) %>% 
  select(fips, year, reg_leip = total_reg, turnout_leip = total_vote) %>% 
  mutate(fips = ifelse((year == 2016 & fips == '46102'), '46113', fips))

leip20 <- read_xlsx('leip/TurnoutData2020_v3.xlsx', 
                    range = 'County VTO!A3:K3258', na = c('Unoff'),
                    col_names = leip_cols) %>% 
  mutate(year = 2020) %>% 
  filter(state_leip != 'AK') %>% 
  left_join(fips, by = c('short_name' = 'short_name', 
                         'state_leip' = 'state_leip')) %>% 
  filter(!short_name %in% c('Overseas', 'Federal')) %>% 
  select(fips, year, reg_leip = total_reg, turnout_leip = total_vote)

leip <- bind_rows(leip16, leip20)

# county survey and demographic data
cnty_eac <- read_csv('out/eac_county.csv') %>% 
  mutate_at(vars(abs_rej, dca_rej, prov_rej, prov_submit), ~replace_na(., 0)) %>% 
  rename(reg_eac = total_voters, turnout_eac = turnout) #%>% 

acs <- read_csv('out/county_state_stats.csv') %>% 
  mutate(fips = ifelse((year == 2016 & fips == '46102'), '46113', fips))

# raw county data
county_raw <- cnty_eac %>% 
  left_join(acs, by = c('fips', 'year')) %>% 
  left_join(fips, by = 'fips') %>% 
  filter(!state %in% c('AS', 'GU', 'MP', 'PR', 'VI', 'UM')) %>% 
  mutate(total_rej = abs_rej + dca_rej + prov_rej,
         ballot_eac = ifelse(turnout_eac > prov_submit, 
                             turnout_eac - prov_submit, turnout_eac),
         count_eac = ifelse(turnout_eac > total_rej, 
                            turnout_eac - total_rej, turnout_eac)) %>% 
  select(fips, year, reg_eac, turnout_eac, ballot_eac, count_eac)

missing16 <- filter(county_raw, year == 2016) %>% tally_missing()
missing20 <- filter(county_raw, year == 2020) %>% tally_missing()
missing_year_raw <- missing16 %>% 
  left_join(missing20, by = 'variable')
colnames(missing_year_raw) = c('variable', 'missing2016', 'missing2020')

# county data imputed
county <- cnty_eac %>% 
  left_join(acs, by = c('fips', 'year')) %>% 
  left_join(leip, by = c('fips', 'year')) %>% 
  left_join(fips, by = 'fips') %>% 
  filter(!state %in% c('AS', 'GU', 'MP', 'PR', 'VI', 'UM')) %>% 
  mutate(reg_eac_leip = ifelse((is.na(reg_eac) | reg_eac == 0), 
                               reg_leip, reg_eac),
         turnout_eac_leip = ifelse((is.na(turnout_eac) | turnout_eac == 0), 
                                   turnout_leip, turnout_eac),
         total_rej = abs_rej + dca_rej + prov_rej,
         ballot_eac_leip = ifelse(turnout_eac_leip > prov_submit,
                                  turnout_eac_leip - prov_submit, 
                                  turnout_eac_leip),
         count_eac_leip = ifelse(turnout_eac_leip > total_rej,
                                 turnout_eac_leip - total_rej,
                                 turnout_eac_leip)) %>% 
  select(-c(active_voters, inact_voters, abs_rej, dca_rej, prov_submit, 
            prov_rej, reg_eac, turnout_eac, reg_leip, turnout_leip, 
            short_name, pop, total_rej)) %>% 
  filter(!is.na(state))

missing <- tally_missing(county)
missing16 <- filter(county, year == 2016) %>% tally_missing()
missing20 <- filter(county, year == 2020) %>% tally_missing()
missing_year <- missing16 %>% 
  left_join(missing20, by = 'variable')
colnames(missing_year) = c('variable', 'missing2016', 'missing2020')

county %>% 
  group_by(year) %>% 
  summarise(total = sum(reg_eac_leip, na.rm = TRUE))

write_csv(county, 'out/election_franchise_county.csv')
rm(list = ls())
