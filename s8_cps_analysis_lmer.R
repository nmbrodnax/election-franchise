# Project: Election Franchise
# Author: NaLette Brodnax
# Sequence: 8

library(tidyverse)
library(stargazer)
library(readxl)
library(lme4)
library(broom.mixed)
library(ipumsr)

# state data
state_data <- read_csv('out/election_franchise_state.csv')  %>% 
  select(YEAR = year, fips, state, region, lost_parole, 
         online_reg, ed_reg, no_excuse_abs, early_voting, all_mail, 
         strict_id, photo_id, pb_count, poll_diff, eric_score, audit_score, 
         look_up_score)

# individual Data
ddi <- read_ipums_ddi("cps/cps_00005.xml")
cps_ipums <- read_ipums_micro(ddi)
write_csv(cps_ipums, 'cps/cps_nov2016_nov2020.csv')
cps_raw <- read_csv('cps/cps_nov2016_nov2020.csv')

# non-response codes: -3 or 96 Refused, -2 or 97 Don't know, 
# -9 or 98 No response, -1 or 99 Not in universe

# data cleaning
cps <- cps_raw %>%
  mutate(voted = case_when(VOTED >= 96 ~ NA, VOTED == 2 ~ 1, VOTED == 1 ~ 0),
         registered = case_when(VOREG >= 96 ~ NA, VOREG == 2 ~ 1,
                                VOREG == 1 ~ 0),
         resp_female = ifelse(SEX == 2, 1, 0),
         resp_black = ifelse(RACE %in% c(200, 801, 805, 806, 807, 810, 811,
                                         814, 816, 818), 1, 0),
         resp_hispanic = ifelse(between(HISPAN, 1, 900), 1, 0),
         resp_college_grad = ifelse(between(EDUC, 111, 125), 1, 0),
         resp_naturalized = ifelse(CITIZEN == 4, 1, 0),
         resp_married = ifelse(MARST <= 3, 1, 0),
         resp_residence = case_when(between(VOTERES, 996, 999) ~ NA,
                               between(VOTERES, 10, 13) ~ 0,
                               between(VOTERES, 20, 36) ~ 1),
         resp_above_median = case_when(between(FAMINC, 700, 843) ~ 1,
                                       between(FAMINC, 100, 600) ~ 0,
                                       between(FAMINC, 995, 999) ~ NA),
         resp_age18to24 = ifelse(between(AGE, 18, 24), 1, 0),
         resp_age65plus = ifelse(AGE > 64, 1, 0),
         year20 = ifelse(YEAR == 2020, 1, 0),
         fips = str_pad(as.character(STATEFIP), side = 'left', width = 2, pad = '0'),
         fips = str_pad(fips, side = 'right', width = 5, pad = '0')
         ) %>% 
  left_join(state_data, by = c('YEAR' = 'YEAR', 'fips' = 'fips')) %>% 
  mutate(south = ifelse(region == 'South', 1, 0), 
         state = as.factor(state),
         AGE = as.numeric(as.integer(AGE)),
         voted = as.numeric(as.integer(voted)), 
         registered = as.numeric(as.integer(registered))) %>% 
  select(year = YEAR, state, 
         voted, registered, lost_parole, online_reg, ed_reg, 
         eric_score, look_up_score, early_voting, no_excuse_abs, all_mail, 
         strict_id, photo_id, audit_score, age = AGE, resp_female, resp_black, 
         resp_hispanic, resp_college_grad, resp_naturalized, resp_married,
         resp_residence, resp_above_median, resp_age18to24, resp_age65plus,
         poll_diff, south, year20)

# model specification
rhs <- cps %>% 
  select(lost_parole, online_reg, ed_reg, eric_score, look_up_score, 
         early_voting, no_excuse_abs, all_mail, strict_id, photo_id, 
         audit_score, resp_female, resp_black, resp_hispanic, resp_college_grad, 
         resp_naturalized, resp_married, resp_residence, resp_above_median, 
         age, resp_age18to24, resp_age65plus, poll_diff, south, year20) %>% 
  names()

rhs <- c(rhs, '(1|state)')

depvars <- c('Registration', 'Turnout')
indvars <- c("Constant", "Felon Restrictions", "Online Registration",
             "Election Day Registration", "ERIC Membership", 
             "Voter Lookup Tool", 
             "Early Voting", "No-Excuse Absentee", 
             "Vote by Mail", "Strict ID Required", "Photo ID Required",
             "Post-election Audit", 
             "Female", "Black", "Hispanic", 
             "College Grad", "Naturalized", "Married", 
             "Residence $>$ 1yr", "Income Above Median", "Age",
             "Age $<$ 25", "Age 65$+$",
             "Competitiveness", "South", "Year 2020")

models <- c("registered", "voted") %>% 
  lapply(function(y) formula(paste(y, "~", paste(rhs, collapse = " + ")))) %>% 
  lapply(function(model) lmer(model, data = cps))

fits <- models %>% 
  lapply(function(fit) tidy(fit, conf.int = TRUE)) %>% 
  bind_rows() %>% 
  filter(effect == 'fixed') %>% 
  select(-effect, -group) %>% 
  mutate(outcome = c(rep('Registration', 26), rep('Turnout', 26)),
         year = rep('All', 52))

# create table
estimates <- stargazer(models, align = TRUE, type = "text", out.header = FALSE,
                       out = 'tables/multistage_lmer_cps.tex', 
                       title = 'Individual-Level Hierarchical Linear Model Estimates',
                       dep.var.labels = depvars,
                       covariate.labels = indvars,
                       float = TRUE, float.env = "table", header = FALSE,
                       intercept.top = TRUE, intercept.bottom = FALSE,
                       model.numbers = FALSE, no.space = TRUE, 
                       keep.stat = c('n'),
                       digits = 3)

varnames <- read_csv('policies/variable_names.csv')
fits_cps <- fits %>% 
  select(term, estimate, std.error, statistic, conf.low, conf.high, 
         outcome, year) %>% 
  mutate(model = rep('Random Intercept', 52)) %>% 
  left_join(varnames, by = 'term')

write_csv(fits_cps, 'out/fits_cps.csv')

rm(list = ls())
