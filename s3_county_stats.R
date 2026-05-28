# Project: Election Franchise
# Author: NaLette Brodnax
# Sequence: 3

library(tidyverse)
library(tidycensus)
library(readr)
source('help_functions.R')

# api key
read_file('census/census_auth.txt') %>% 
  census_api_key()

# variable name search
v20 <- load_variables(2020, "acs5", cache = TRUE)
v16 <- load_variables(2016, "acs5", cache = TRUE)

# variable list
variables <- read.csv('census/acs_variables.csv', colClasses = 'character')
column_names <- c('fips', 'year', pull(variables, label))
var20 <- pull(variables, name2020)
var16 <- pull(variables, name2016)

# api queries - county
dec10 <- get_decennial(geography = 'county', output = 'wide', year = 2010,
                       survey = 'sf1', 
                       variables = c('P002001', 'P002002', 'P002005',
                                     'P002006')) %>% 
  select(fips = GEOID, dec_total = P002001, urban = P002002, rural = P002005) %>% 
  mutate(pct_rural = rural/dec_total) %>% 
  select(fips, pct_rural)

acs20 <- get_acs(geography = 'county', output = 'wide', 
                 year = 2020, survey = 'acs5',
                 variables = var20, keep_geo_vars = TRUE) %>% 
  mutate(year = '2020') %>% 
  select(fips = GEOID, year, ends_with('E'), -NAME)
colnames(acs20) <- column_names

acs16 <- get_acs(geography = 'county', output = 'wide', 
                 year = 2016, survey = 'acs5',
                 variables = var16, keep_geo_vars = TRUE) %>% 
  mutate(year = '2016') %>% 
  select(fips = GEOID, year, ends_with('E'), -NAME)
colnames(acs16) <- column_names

# combine county datasets
acs <- bind_rows(acs16, acs20) %>% 
  mutate_at(vars(marital_male_married, marital_female_married, same_house_4u,
                 same_house_17u, same_house_total, age_18_19, age_20_24,
                 age_65_69, age_70_74, age_75_plus, 
                 native_vap, foreign_vap_cit, foreign_vap_noncit), 
            ~replace_na(., 0)) %>% 
  mutate(pct_highschool = ed_high_school/ed_total,
         pct_college = ed_bachelor_plus/ed_total,
         pct_black = race_black/race_total,
         pct_hispanic = hispan_yes/hispan_total,
         pct_nat_citizen = citizen_nat/citizen_total,
         total_married = marital_male_married + marital_female_married,
         pct_married = total_married/marital_total,
         same_house_children = same_house_4u + same_house_17u,
         same_house_adult = same_house_total - same_house_children,
         pct_same_house = same_house_adult/age_total,
         pct_female = (sex_total - sex_male)/sex_total,
         age_young = age_18_19 + age_20_24,
         pct_under25 = age_young/age_total,
         age_old = age_65_69 + age_70_74 + age_75_plus,
         pct_65over = age_old/age_total,
         vap = native_vap + foreign_vap_cit + foreign_vap_noncit,
         cvap = native_vap + foreign_vap_cit) %>% 
  select(fips, year, pct_highschool, pct_college, pct_black, pct_hispanic,
         pct_nat_citizen, pct_married, pct_same_house, median_income,
         pct_female, median_age, pct_under25, pct_65over, pop = sex_total, 
         vap, cvap)

# api queries - state
st_acs16 <- get_acs(geography = 'state', output = 'wide', year = 2016, 
                    survey = 'acs5', variables = var16, keep_geo_vars = TRUE) %>% 
  mutate(year = '2016') %>% 
  select(fips = GEOID, year, ends_with('E'), -NAME)
colnames(st_acs16) <- column_names

st_acs20 <- get_acs(geography = 'state', output = 'wide', year = 2020, 
                    survey = 'acs5', variables = var20, keep_geo_vars = TRUE) %>% 
  mutate(year = '2020') %>% 
  select(fips = GEOID, year, ends_with('E'), -NAME)
colnames(st_acs20) <- column_names

# combine state datasets
st_acs <- bind_rows(st_acs16, st_acs20) %>% 
  mutate_at(vars(marital_male_married, marital_female_married, same_house_4u,
                 same_house_17u, same_house_total, age_18_19, age_20_24,
                 age_65_69, age_70_74, age_75_plus, 
                 native_vap, foreign_vap_cit, foreign_vap_noncit), 
            ~replace_na(., 0)) %>% 
  mutate(pct_highschool = ed_high_school/ed_total,
         pct_college = ed_bachelor_plus/ed_total,
         pct_black = race_black/race_total,
         pct_hispanic = hispan_yes/hispan_total,
         pct_nat_citizen = citizen_nat/citizen_total,
         total_married = marital_male_married + marital_female_married,
         pct_married = total_married/marital_total,
         same_house_children = same_house_4u + same_house_17u,
         same_house_adult = same_house_total - same_house_children,
         pct_same_house = same_house_adult/age_total,
         pct_female = (sex_total - sex_male)/sex_total,
         age_young = age_18_19 + age_20_24,
         pct_under25 = age_young/age_total,
         age_old = age_65_69 + age_70_74 + age_75_plus,
         pct_65over = age_old/age_total,
         vap = native_vap + foreign_vap_cit + foreign_vap_noncit,
         cvap = native_vap + foreign_vap_cit, 
         stfips = fips,
         fips = str_pad(stfips, width = 5, side = 'right', pad = '0')) %>% 
  select(fips, year, pct_highschool, pct_college, pct_black, pct_hispanic,
         pct_nat_citizen, pct_married, pct_same_house, median_income,
         pct_female, median_age, pct_under25, pct_65over, pop = sex_total, 
         vap, cvap)

# cities (census places)
city_list <- c('1703012', '1706613', '1714000', '1722255', '1728326', '1759000',
               '1765000', '2938000')

city20 <- get_acs(geography = 'place', output = 'wide', year = 2020, 
                  survey = 'acs5', state = c('IL', 'MO'),
                  variables = var20, keep_geo_vars = TRUE) %>% 
  filter(GEOID %in% city_list) %>% 
  mutate(year = '2020', fips = str_sub(GEOID, 1, 5)) %>% 
  select(fips, year, ends_with('E'), -NAME)
colnames(city20) <- column_names

city16 <- get_acs(geography = 'place', output = 'wide', year = 2016, 
                  survey = 'acs5', state = c('IL', 'MO'),
                  variables = var16, keep_geo_vars = TRUE) %>% 
  filter(GEOID %in% city_list) %>% 
  mutate(year = '2016', fips = str_sub(GEOID, 1, 5)) %>% 
  select(fips, year, ends_with('E'), -NAME)
colnames(city16) <- column_names

city_acs <- bind_rows(city16, city20) %>% 
  mutate_at(vars(marital_male_married, marital_female_married, same_house_4u,
                 same_house_17u, same_house_total, age_18_19, age_20_24,
                 age_65_69, age_70_74, age_75_plus, 
                 native_vap, foreign_vap_cit, foreign_vap_noncit), 
            ~replace_na(., 0)) %>% 
  mutate(pct_highschool = ed_high_school/ed_total,
         pct_college = ed_bachelor_plus/ed_total,
         pct_black = race_black/race_total,
         pct_hispanic = hispan_yes/hispan_total,
         pct_nat_citizen = citizen_nat/citizen_total,
         total_married = marital_male_married + marital_female_married,
         pct_married = total_married/marital_total,
         same_house_children = same_house_4u + same_house_17u,
         same_house_adult = same_house_total - same_house_children,
         pct_same_house = same_house_adult/age_total,
         pct_female = (sex_total - sex_male)/sex_total,
         age_young = age_18_19 + age_20_24,
         pct_under25 = age_young/age_total,
         age_old = age_65_69 + age_70_74 + age_75_plus,
         pct_65over = age_old/age_total,
         vap = native_vap + foreign_vap_cit + foreign_vap_noncit,
         cvap = native_vap + foreign_vap_cit) %>% 
  select(fips, year, pct_highschool, pct_college, pct_black, pct_hispanic,
         pct_nat_citizen, pct_married, pct_same_house, median_income,
         pct_female, median_age, pct_under25, pct_65over, pop = sex_total, 
         vap, cvap)

acs_combined <- bind_rows(acs, st_acs, city_acs) 

missing <- tally_missing(acs_combined)

write_csv(acs_combined, file = 'out/county_state_stats.csv', na = '')
rm(list = ls())
