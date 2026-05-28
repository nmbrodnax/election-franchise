# Project: Election Franchise
# Author: NaLette Brodnax
# Sequence: 2

library(tidyverse)
library(readxl)

fips <- read.csv("out/fips.csv", header = TRUE, colClasses = "character",
                 col.names = c("state", "statefp", "countyfp", "countyname",
                               "classfp", "fips", "mcdfp", "mcd"), 
                 na.strings = "")

# variables of interest
survey <- read.csv("eac/eac_eavs_variables.csv", stringsAsFactors = FALSE,
                   colClasses = "character", na.strings = "")

# states with leading zeroes
stateids <- fips %>% 
  filter(str_sub(statefp, 1, 1) == "0") %>% 
  select(state) %>% 
  unique() %>% 
  unlist()

eac16 <- read.csv("eac/2016/EAVS 2016 Final Data for Public Release v.3.csv",
                  na.strings = c("", "N/A", "-888888: Not Applicable",
                                 "-999999: Data Not Available"),
                  stringsAsFactors = FALSE, colClasses = "character",
                  strip.white = TRUE) %>% 
  select(one_of(c("State", survey$item2016))) %>% 
  filter(FIPSCode != '23') %>% 
  mutate(FIPSCode = ifelse(State %in% stateids, 
                           paste("0", FIPSCode, sep = ""), FIPSCode)) 

# 2020 data from eac.gov - survey section files a, b, c, e, f
eac20 <- read.csv("eac/2020/2020_EAVS_for_Public_Release_nolabel_V2.csv",
                  na.strings = c('-77', '-88', '-99'), 
                  stringsAsFactors = FALSE, colClasses = 'character') %>% 
  select(one_of(c("State_Abbr", survey$item2020))) %>% 
  filter(FIPSCode != '23') %>% 
  rename(State = State_Abbr)


# map Wisconsin wards to counties (not 1:1)
wisc16 <- fips %>% 
  filter(state == "WI") %>% 
  select(mcdfp, mcd)

eac16 <- eac16 %>% 
  left_join(wisc16, by = c("FIPSCode" = "mcdfp")) %>% 
  mutate(FIPSCode = ifelse(State == 'WI', mcd, FIPSCode)) %>% 
  mutate(FIPS = str_sub(FIPSCode, 1, 5), year = "2016") %>% 
  select(-State, -FIPSCode, -mcd)
colnames(eac16) <- c(survey$name[1:8], "fips", "year")

new_mcd <- tibble(mcdfp = c('66350', '71163', '89550'),
                  mcd = c('5510166350', '5505971163', '5510189550'))
wisc20 <- wisc16 %>% 
  mutate(mcdfp = str_pad(mcdfp, width=5, side='left', pad='0')) %>% 
  bind_rows(new_mcd)

eac20 <- eac20 %>% 
  left_join(wisc20, by = c("FIPSCode" = "mcdfp")) %>% 
  mutate(FIPSCode = ifelse(State == 'WI', mcd, FIPSCode)) %>% 
  mutate(FIPS = str_sub(FIPSCode, 1, 5), year = "2020") %>% 
  select(-State, -FIPSCode, -mcd)
colnames(eac20) <- c(survey$name[1:8], "fips", "year")

# combine rows and convert columns to numeric/factor
rm(list = ls()[!ls() %in% c("fips", "states", "eac16", "eac20")])
num_vars <- colnames(eac20)[1:8]
eac <- bind_rows( eac16, eac20)
eac[num_vars] <- lapply(eac[num_vars], as.numeric)

# aggregate to county level 
eac_cnty <- eac %>% 
  group_by(fips, year) %>% 
  summarise_all(sum)

write_csv(eac_cnty, file = "out/eac_county.csv", na = "")
rm(list = ls())
