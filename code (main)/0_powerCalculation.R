
# power calculation with simr: see https://besjournals.onlinelibrary.wiley.com/doi/full/10.1111/2041-210X.12504

library(lme4)
library(simr)


# data preparation --------------------------------------------------------
# run the data preparation code from the '3_bloodMarkerModels.qmd' document



# model estimation --------------------------------------------------------
# split the intervention variable in separate binary variables to
# define separate effects in the power calculation
dat_model <- dat_model %>% 
  mutate(intervention_isFresh = case_when(intervention == "Fresh" ~ "yes",
                                          TRUE                    ~ "no"),
         intervention_isPast  = case_when(intervention == "Pasteurized" ~ "yes",
                                          TRUE                          ~ "no"),
         intervention_isFresh = factor(intervention_isFresh, levels = c("no", "yes")),
         intervention_isPast  = factor(intervention_isPast,  levels = c("no", "yes")))

# check that this dummy coding works
# gam(il6 ~ intervention, data = dat_model) %>%
# # gam(il6 ~ intervention_isFresh + intervention_isPast, data = dat_model) %>% 
#   summary()
# -> yes!


# model estimation
model <- glmer(il6 ~ intervention_isFresh + intervention_isPast +
                phase + gender + age_centered50 + bmi_centered25 + (1|participant_id),
              data = dat_model, family = Gamma(link = "log"))



# power calculation -------------------------------------------------------
# central test:   fresh intervention effect
# assumed effect: -0.22 (since exp(-0.22) = 0.80 encodes a 20% reduction,
#   and Wastyk etl al, 2021, cited in our paper, found an IL-6 decrease of
#   0.3 standard deviations, which roughly relates to a 20% reduction in our case)
fixef(model)["intervention_isFreshyes"] <- -0.22

# run the power calculation
powerSim(model, seed = 2025, nsim = 1000)
# -> 92%
