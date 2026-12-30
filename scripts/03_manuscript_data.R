
source(here::here("scripts", "00_libraries.R"))
source(here::here("scripts", "02_load_data.R"))

length(unique(p_data$participant))

# gender demographics 
gender_pct = survey_data %>% 
  group_by(gender) %>% 
  summarise(n = n())

pct_female = round(gender_pct$n[1]/sum(gender_pct$n)*100)
pct_male = round(gender_pct$n[2]/sum(gender_pct$n)*100)

# age range
lowage = round(range(survey_data$age), digits = 1)[1]
oldage = round(range(survey_data$age), digits = 1)[2]

# English age of onset + acquisition
eng_aoo = round(mean(survey_data$english_aoo), digits = 1)
eng_aoo_sd = round(sd(survey_data$english_aoo), digits = 1)

eng_aoa = round(mean(survey_data$english_aoa), digits = 1)
eng_aoa_sd = round(sd(survey_data$english_aoa), digits = 1)

# Spanish age of onset + acquisition
sp_aoo = round(mean(as.numeric(survey_data$spanish_aoo)), digits = 1)
sp_aoo_sd = round(sd(as.numeric(survey_data$spanish_aoo)), digits = 1)

sp_aoa = round(mean(c(15,18,20,22,24,26,30)), digits = 1)
sp_aoa_sd = round(sd(c(15,18,20,22,24,26,30)), digits = 1)

# Self-rated proficiency in German (L1)
de_prof_c = round(mean(as.numeric(survey_data$german_perception_level)), digits = 2)
de_prof_c_sd = round(sd(as.numeric(survey_data$german_perception_level)), digits = 2)

de_prof_s = round(mean(as.numeric(survey_data$german_speaking_level)), digits = 2)
de_prof_s_sd = round(sd(as.numeric(survey_data$german_speaking_level)), digits = 2)

# Self-rated proficiency in English (L2)
en_prof_c = round(mean(as.numeric(survey_data$english_comprehension)), digits = 2)
en_prof_c_sd = round(sd(as.numeric(survey_data$english_comprehension)), digits = 2)

en_prof_s = round(mean(as.numeric(survey_data$english_speaking_level)), digits = 2)
en_prof_s_sd = round(sd(as.numeric(survey_data$english_speaking_level)), digits = 2)

# Self-rated proficiency in Spanish (L3)
sp_prof_c = round(mean(as.numeric(survey_data$spanish_comprehension_level)), digits = 2)
sp_prof_c_sd = round(sd(as.numeric(survey_data$spanish_comprehension_level)), digits = 2)

sp_prof_s = round(mean(as.numeric(survey_data$spanish_speaking_level)), digits = 2)
sp_prof_s_sd = round(sd(as.numeric(survey_data$spanish_speaking_level)), digits = 2)


# Range of the adapted Lextale scores 
prof_mean = round(mean(rt_trials$ps_lextale_score), digits = 1)
prof_sd = round(sd(rt_trials$ps_lextale_score), digits = 1)
prof_lo = round(range(rt_trials$ps_lextale_score), digits = 1)[1]
prof_hi = round(range(rt_trials$ps_lextale_score), digits = 1)[2]


# Figure 1: Histogram of lextale scores
rt_trials %>% 
  group_by(participant) %>% 
  summarise(mean_lextale = mean(lextale_score)) %>% 
  ggplot(aes(x = mean_lextale)) + 
  geom_histogram(binwidth = 3.5, color = "black", fill = "orange3") + custom_theme() +
  xlab("Mean LexTALE")

ggsave(here("docs", "plots", "lextale_hist.png"), dpi = 600)

# Figure 2: Overall accuracy by word type

totals_n = p_data %>% # create df for overall accuracy
  group_by(type, is_correct) %>% 
  summarise(n = n()) %>% 
  pivot_wider(names_from = is_correct, values_from = n) %>% 
  rename("correct" = "1") %>% 
  rename("incorrect" = "0") %>% 
  mutate(total = correct + incorrect) %>% 
  mutate(pct_correct = correct/total) %>% 
  select(type, pct_correct)

totals_n %>% 
  filter(type != "pseudoword") %>%
  mutate(pct_correct = 100*pct_correct) %>% 
  mutate(type = factor(
    type,
    levels = c("non_cognate", "two_way_cognate", "three_way_cognate"),
    labels = c("Non-cognate", "Double cognate", "Triple cognate")
  )) %>% 
  ggplot(aes(x = type, y = pct_correct)) + geom_col(color = "black", fill = "seagreen4") + ylim(0,100) + custom_theme() + xlab("") +
  ylab("Overall percentage of correct trials")


ggsave(here("docs", "plots", "overall_acc.png"), dpi = 600)

# Figure 3: Individual accuracy by word type

ind_data = p_data %>% # create df for individual accuracy
  group_by(participant, type, is_correct) %>% 
  summarize(n = n()) %>% 
  pivot_wider(names_from = is_correct, values_from = n) %>% 
  rename("correct" = "1") %>% 
  rename("incorrect" = "0")

ind_data[is.na(ind_data)] <- 0 # replace NAs with 0s 

neat_ind_data = ind_data %>% # plotting df 
  mutate(total = correct + incorrect) %>% 
  mutate(pct_correct = (correct/total)*100) %>% 
  select(participant, type, pct_correct) %>% 
  pivot_wider(names_from = type, values_from = pct_correct)

neat_ind_data %>% 
  pivot_longer(cols = `non_cognate`:`two_way_cognate`, names_to = "type", values_to = "accuracy") %>% 
  ggplot(aes(x = accuracy)) + theme_minimal() + geom_histogram(binwidth = 10, color = "black", fill = "skyblue2") + 
  xlab("Accuracy") + facet_wrap(~type) + custom_theme()

ggsave(here("docs", "plots", "ind_acc.png"), dpi = 600)


# Figure 4: increase in pct accuracy by cognate type

## Positive is an increase in accuracy, negative is decrease in accuracy for cognates
## negative slope shows lower effect of accuracy on correct answers as prof. increases

acc_prof_df = p_data %>% # create df for individual accuracy
  group_by(participant, type, is_correct, proficiency_z) %>% 
  summarize(n = n()) %>% 
  pivot_wider(names_from = is_correct, values_from = n) %>% 
  rename("correct" = "1") %>% 
  rename("incorrect" = "0")

acc_prof_df[is.na(acc_prof_df)] <- 0 # replace NAs with 0s 

acc_prof_df %>%   
  filter(type != "pseudoword") %>%
  mutate(total = correct + incorrect) %>% 
  mutate(pct_correct = (correct / total) * 100) %>% 
  ggplot(aes(x = proficiency_z, 
             y = pct_correct, 
             color = type, 
             label = participant)) + 
  geom_point(size = 2) + 
  geom_smooth(method = "lm") + 
  custom_theme() + 
  ylab("Accuracy (%)") + 
  xlab("Proficiency (z)") +
  labs(color = "Cognate type") +
  scale_color_discrete(
    breaks = c("non_cognate", "two_way_cognate", "three_way_cognate"),
    labels = c("Non-cognate", "Double cognate", "Triple cognate")
  )

ggsave(here("docs", "plots", "ind_acc_prof.png"), dpi = 600)


# Fit accuracy model 
p_data$type = as.factor(p_data$type)
p_data$type = relevel(p_data$type, ref = "two_way_cognate") # change reference level to two-way cognates

accuracy_mod_b = brms::brm(is_correct ~ type*proficiency_z + frequency_z + (type | participant) + (1 | word), family =
                             bernoulli(),
                           iter = 4000, data = p_data, file = here("data", "models", "accuracy_mod_z.rds"))


# Figure 5: Posterior distribution of the accuracy model
posterior <- as.matrix(accuracy_mod_b)

mcmc_areas(
  accuracy_mod_b,
  pars = c(
    "b_typethree_way_cognate:proficiency_z",
    "b_typenon_cognate:proficiency_z",
    "b_frequency_z",
    "b_proficiency_z",
    "b_typenon_cognate",
    "b_typethree_way_cognate",
    "Intercept"
  ),
  prob = 0.8
) +
  custom_theme() +
  scale_y_discrete(labels = c(
    "Intercept" = "Intercept",
    "b_typethree_way_cognate" = "Triple Cognates",
    "b_typenon_cognate" = "Non-cognates",
    "b_frequency_z" = "Lexical Frequency (z)",
    "b_proficiency_z" = "Proficiency (z)",
    "b_typenon_cognate:proficiency_z" = "Non-cognates × Proficiency",
    "b_typethree_way_cognate:proficiency_z" = "Triple Cognates × Proficiency"
  )) +
  annotate(
    "rect",
    xmin = -0.18,
    xmax = 0.18,
    ymin = -Inf,
    ymax = Inf,
    alpha = 0.15,
    fill = "grey70"
  )

describe_posterior(accuracy_mod_b)

ggsave(here("docs", "plots", "acc_mod.png"), dpi = 600)

# Fit reaction time model
l3_model_rt = brms::brm(log_rt ~ type*proficiency_z + frequency_z + (type | participant) + (1 | word),
                           iter = 4000, data = rt_trials, file = here("data", "models", "rt_mod_z3.rds"))


# Figure 6: Overall reaction times

rt_trials %>% 
  group_by(type) %>% 
  summarise(mean_rt = mean(key_resp_lextale_trial.rt), 
            sd_log_rt = sd(key_resp_lextale_trial.rt),
            n = n()) %>% 
  mutate(me = 1.96*sd_log_rt/sqrt(n)) %>% 
  mutate(type = factor(
    type,
    levels = c("non_cognate", "two_way_cognate", "three_way_cognate"),
    labels = c("Non-cognate", "Double cognate", "Triple cognate")
  )) %>% 
  ggplot(aes(x = type, y = mean_rt, ymax = mean_rt + me, ymin = mean_rt - me)) +
  geom_col(color = "black", fill = "steelblue2") +
  ylab("Mean Reaction time (ms)") +
  geom_pointrange() + custom_theme() + ylim(0,1)

ggsave(here("docs", "plots", "over_rt.png"), dpi = 600)

report_rt = rt_trials %>% 
  group_by(type) %>% 
  summarise(mean_rt = mean(key_resp_lextale_trial.rt), 
            sd_log_rt = sd(key_resp_lextale_trial.rt),
            n = n())

conditional_effects(l3_model_rt)

describe_posterior(l3_model_rt)
# Calculate individual desc effects 
library(effsize)

ppts = unique(rt_trials$participant)
df_c = list()

for (i in 1:length(ppts)) {
this_df = rt_trials %>% 
  filter(participant == ppts[i]) %>% 
  select(participant, type, key_resp_lextale_trial.rt)
  
this_prof = rt_trials %>% 
  filter(participant == ppts[i])

  ncdf = this_df %>% filter(type == "non_cognate")
  dobuledf = this_df %>% filter(type == "two_way_cognate")
  tripledf =  this_df %>% filter(type == "three_way_cognate")
  
  nc_to_dub = as.numeric(cohen.d(dobuledf$key_resp_lextale_trial.rt, ncdf$key_resp_lextale_trial.rt)[["estimate"]]) # going from nc to double  
  nc_to_trip = as.numeric(cohen.d(tripledf$key_resp_lextale_trial.rt, ncdf$key_resp_lextale_trial.rt)[["estimate"]]) # going from nc to triple
  cumulative_d = as.numeric(cohen.d(tripledf$key_resp_lextale_trial.rt, dobuledf$key_resp_lextale_trial.rt)[["estimate"]]) # going from double to triple
  
  df_c[[i]] = data.frame(nc_to_dub = nc_to_dub, nc_to_trip = nc_to_trip, cumulative_d = cumulative_d, ppt = ppts[i], prof = this_prof$proficiency_z[1])
  
}

df_comb = do.call(rbind, df_c) %>% 
  pivot_longer(cols = c(1:3), names_to = "comparison", values_to = "d") %>% 
  mutate(is_pos = ifelse(d > 0, "ps","ng"))

# Figure 7: Individual effects in RT
df_comb %>% 
  ggplot(aes(x = d, fill = is_pos, group = is_pos)) + geom_histogram(binwidth = 0.1, breaks = seq(from = -1, to = 1, by = 0.1),
                                                                     color = "black", center = 0) +
  facet_wrap(
    ~comparison,
    ncol = 1,
    labeller = labeller(
      comparison = c(
        "cumulative_d" = "Double cognates to triple cognates",
        "nc_to_dub" = "Non-cognate to double cognates",
        "nc_to_trip" = "Non-cognate to triple cognates"
      )
    )
  ) +
  scale_fill_discrete(palette  = c("seagreen3", "purple4")) +
  scale_x_continuous(breaks = seq(from = -1, to = 1, by = 0.1)) +
  custom_theme()+ theme(legend.position = "none") + theme(axis.text.x = element_text(colour = "black", size = 8))

ggsave(here("docs", "plots", "ind_rt.png"), dpi = 600)

pos_neg_cumu = df_comb %>% 
  filter(comparison == "cumulative_d") %>% 
  group_by(is_pos) %>% 
  summarise(n = n())

pos_neg_dub = df_comb %>% 
  filter(comparison == "nc_to_dub") %>% 
  group_by(is_pos) %>% 
  summarise(n = n())


pos_neg_trip = df_comb %>% 
  filter(comparison == "nc_to_trip") %>% 
  group_by(is_pos) %>% 
  summarise(n = n())


# Figure 8: CFE in RTs by proficiency 

rt_trials %>%
  filter(type %in% c(
    "non_cognate",
    "two_way_cognate",
    "three_way_cognate"
  )) %>%
  filter(is_correct == 1) %>%
  group_by(participant, proficiency_z, type) %>%
  summarise(mean_log_rt = mean(log_rt, na.rm = TRUE),
            .groups = "drop") %>%
  ggplot(aes(x = proficiency_z, 
             y = mean_log_rt, 
             color = type,
             label = participant)) +
  geom_point(size = 2) +
  geom_smooth(method = "lm") +
  custom_theme() +
  ylab("Mean log RT") +
  xlab("Proficiency (z)") +
  labs(color = "Cognate type") +
  guides(color = guide_legend(nrow = 3, byrow = TRUE))

ggsave(here("docs", "plots", "rt_prof.png"), dpi = 600)


# Figure 9: Posterior distribution of the RT model
# Figure 9: Posterior distribution of the RT model
mcmc_areas(
  l3_model_rt,
  pars = c(
    "b_typethree_way_cognate:proficiency_z",
    "b_typenon_cognate:proficiency_z",
    "b_frequency_z",
    "b_proficiency_z",
    "b_typenon_cognate",
    "b_typethree_way_cognate",
    "Intercept"
  ),
  prob = 0.8
) +
  custom_theme() +
  scale_y_discrete(labels = c(
    "Intercept" = "Intercept",
    "b_typethree_way_cognate" = "Triple Cognates",
    "b_typenon_cognate" = "Non-cognates",
    "b_frequency_z" = "Lexical Frequency (z)",
    "b_proficiency_z" = "Proficiency (z)",
    "b_typenon_cognate:proficiency_z" = "Non-cognates × Proficiency",
    "b_typethree_way_cognate:proficiency_z" = "Triple Cognates × Proficiency"
  )) +
  annotate(
    "rect",
    xmin = -0.0065,
    xmax = 0.0065,
    ymin = -Inf,
    ymax = Inf,
    alpha = 0.15,
    fill = "grey70"
  )

describe_posterior(l3_model_rt, rope_range = c(-0.0065, 0.0065)) # ~ +/- 5ms

ggsave(here("docs", "plots", "rt_mod.png"), dpi = 600)



