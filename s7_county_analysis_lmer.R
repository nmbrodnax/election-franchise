# Project: Election Franchise
# Author: NaLette Brodnax
# Sequence: 7

library(tidyverse)
library(stargazer)
library(lme4)
library(broom.mixed)

# state data
state_data <- read_csv('out/election_franchise_state.csv')  %>% 
  select(year, state, region, lost_parole, online_reg, ed_reg, no_excuse_abs, 
         early_voting, all_mail, strict_id, photo_id, pb_count, poll_diff,
         eric_score, audit_score, look_up_score)

# county data
county_data <- read_csv('out/election_franchise_county.csv') %>% 
  mutate(pct_reg = reg_eac_leip/cvap,
         pct_turnout = turnout_eac_leip/cvap,
         pct_ballot = ballot_eac_leip/cvap,
         pct_count = count_eac_leip/cvap) %>% 
  filter(state_leip != 'T', state != 'ND', year != 2012) %>% 
  left_join(state_data, by = c('year' = 'year', 'state' = 'state')) %>% 
  mutate(south = ifelse(region == 'South', 1, 0),
         year20 = ifelse(year == 2020, 1, 0)) %>% 
  mutate_at(vars(pct_college, pct_black, pct_hispanic, pct_nat_citizen,
                 pct_married, pct_same_house, median_income, pct_female,
                 median_age, pct_under25, pct_65over, poll_diff), scale) %>%
  select(year, state, fips, pct_reg, pct_turnout, pct_ballot, pct_count,
         lost_parole, online_reg, ed_reg, early_voting, 
         no_excuse_abs, all_mail, strict_id, photo_id, pb_count,
         eric_score, audit_score, look_up_score,
         pct_female, pct_black, pct_hispanic, pct_college, pct_nat_citizen,
         pct_married, pct_same_house, median_income, median_age, 
         pct_under25, pct_65over, poll_diff, south, year20) %>% 
  drop_na() 

# model specification
rhs <- county_data %>% 
  select(lost_parole, online_reg, ed_reg, eric_score, look_up_score, 
         early_voting, no_excuse_abs, all_mail, strict_id, photo_id, audit_score, 
         pct_female, pct_black, pct_hispanic, pct_college, pct_nat_citizen,
         pct_married, pct_same_house, median_income, median_age, 
         pct_under25, pct_65over, poll_diff, south, year20) %>% 
  names()
rhs <- c(rhs, '(1|state/fips)')

depvars <- c('Registration', 'Turnout', 'Ballot', 'Count')
indvars <- c("Constant", "Felon Restrictions", "Online Registration",
             "Election Day Registration", "ERIC Membership", 
             "Voter Lookup Tool", 
             "Early Voting", "No-Excuse Absentee", 
             "Vote by Mail", "Strict ID Required", "Photo ID Required",
             "Post-election Audit", 
             "\\% Women", "\\% Black", "\\% Hispanic", 
             "\\% College Grad", "\\% Naturalized", "\\% Married", 
             "\\% Residence $>$ 1yr", "Median Income", "Median Age", 
             "\\% Age $<$ 25", "\\% Age 65$+$",
             "Competitiveness", "South", "Year 2020")

models <- c("pct_reg", "pct_turnout", "pct_ballot", "pct_count") %>% 
  lapply(function(y) formula(paste(y, "~", paste(rhs, collapse = " + ")))) %>% 
  lapply(function(model) lmer(model, data = county_data))

fits <- models %>% 
  lapply(function(fit) tidy(fit, conf.int = TRUE)) %>% 
  bind_rows() %>% 
  filter(effect == 'fixed') %>% 
  select(-effect, -group) %>% 
  mutate(outcome = c(rep('Registration', 26), rep('Turnout', 26),
                     rep('Ballot', 26), rep('Count', 26)),
         year = rep('All', 104))

# create table
estimates <- stargazer(models, align = TRUE, type = "text", out.header = FALSE,
                       out = 'tables/multistage_lmer_eac.tex', 
                       title = 'County-Level Hierarchical Linear Model Estimates',
                       dep.var.labels = depvars,
                       covariate.labels = indvars,
                       float = TRUE, float.env = "table", header = FALSE,
                       intercept.top = TRUE, intercept.bottom = FALSE,
                       model.numbers = FALSE, no.space = TRUE, 
                       keep.stat = c('n'),
                       digits = 3)

# export estimates
varnames <- read_csv('policies/variable_names.csv')
fits_lmer <- fits %>% 
  select(term, estimate, std.error, statistic, conf.low, conf.high, 
         outcome, year) %>% 
  mutate(model = rep('Random Intercept', 104)) %>% 
  left_join(varnames, by = 'term')

write_csv(fits_lmer, 'out/fits_lmer.csv')
rm(list = ls())
