# Project: Election Franchise
# Author: NaLette Brodnax
# Sequence: 9

library(tidyverse)
library(extrafont)
loadfonts(device = "pdf")
plot_path <- 'figures/'

# import estimates
fits_lmer <- read.csv('out/fits_lmer.csv') %>% mutate(sample = 'EAC')
fits_cps <- read.csv('out/fits_cps.csv') %>% mutate(sample = 'CPS')
fits_all <- bind_rows(fits_lmer, fits_cps)

stages <- c('Count', 'Ballot', 'Turnout', 'Registration')
policies <- c('lost_parole', 'online_reg', 'ed_reg', 'eric_score', 
              'look_up_score', 'early_voting', 'no_excuse_abs', 'all_mail', 
              'strict_id', 'photo_id', 'audit_score')
policy_names <- c('Felon Restriction', 'Online Registration', 
                  'Election Day Registration', 'ERIC Membership', 
                  'Voter Lookup Tool', 'Early Voting', 'No Excuse Absentee', 
                  'Vote by Mail', 'Strict ID', 'Photo ID', 'Post-election Audit')
figure2 <- fits_lmer %>% 
  filter(term %in% policies, model == 'Random Intercept', outcome %in% stages) %>% 
  ggplot(aes(factor(outcome, levels = stages), estimate)) + geom_point() + 
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  geom_hline(yintercept = 0, color = gray(1/2)) + ylim(-0.175, 0.175) +
  coord_flip() + ylab('Estimate') + xlab('Stage') + theme_bw() +
  facet_grid(factor(name, levels = policy_names) ~ .) + 
  theme(strip.text.y = element_text(size = 7), 
        text = element_text(family = "CM Roman"))
figure2
ggsave('figure2.pdf', plot = figure2, device = pdf, path = plot_path, 
       width = 7, height = 10)

figure3 <- fits_all %>% 
  filter(term %in% policies, outcome %in% c('Registration', 'Turnout')) %>% 
  ggplot(aes(factor(outcome, levels = stages), estimate, 
             shape = sample, linetype = sample)) + 
  geom_point(size=2) + 
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2) +
  scale_shape_manual(name = 'Sample', values = c(1, 16)) +
  scale_linetype_manual(name = 'Sample', values = c("dashed", "solid")) + 
  geom_hline(yintercept = 0, color = gray(1/2)) + ylim(-0.175, 0.175) +
  coord_flip() + ylab('Estimate') + xlab('Stage') + theme_bw() +
  # facet_grid(factor(name, levels = policy_names) ~ .) + 
  facet_grid(factor(str_wrap(name, width = 15), 
                    levels = str_wrap(policy_names, width = 15)) ~ .) +
  theme(strip.text.y = element_text(size = 7), 
        text = element_text(family = "CM Roman"))
figure3
ggsave('figure3.pdf', plot = figure3, device = pdf, path = plot_path)

rm(list = ls())
