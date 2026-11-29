library(data.table)
library(tidyverse)
library(dplyr)
library(ggplot2)
library(rlang)
library(lme4)
library(broom)

setwd("/hpc/users/bartul01/bsr")

demo <- fread("~/Desktop/BSR.1715/clean.patient.demograhics.tsv")
history_ft <- fread("~/Desktop/BSR.1715/clean.patient.history.features.tsv")
patient_outcomes <- fread("~/Desktop/BSR.1715/clean.patient.outcomes.tsv")

# Was only focusing on total_codes just to play around but will see what the unique look like
total_codes_history <- history_ft %>% filter(history_metric == "total_codes") %>%
    rename(total_n_codes = n_codes)

# Just merging all vars together
total_merged <- patient_outcomes %>%
                  mutate(n_codes = ifelse(is.na(n_codes), 0, n_codes), 
                         n_unique_codes = ifelse(is.na(n_unique_codes), 0, n_unique_codes), 
                         case = as.integer(case_control_status == "case")) %>%
                  left_join(demo, by = "FID", relationship = "many-to-many") %>%
                  left_join(total_codes_history, 
                            by = "FID", relationship = "many-to-many")

# Here adjusting patient out come so it's easier to compare like prior infor of 
# if someone in SUD or Alc_UD group etc
adjust_patient_out <- patient_outcomes %>%
                        select(FID, outcome.type, n_codes, n_unique_codes) %>%
                        mutate(n_codes = ifelse(is.na(n_codes), 0, n_codes), 
                           n_unique_codes = ifelse(is.na(n_unique_codes), 0, n_unique_codes)) %>%
                        pivot_wider(
                          names_from  = outcome.type,
                          values_from = c(n_codes, n_unique_codes),
                          names_sep   = "_",
                          values_fill = 0
                        )

# Simple LM
linear_model <- function(df, outcome, ..., family = gaussian()) {
    outcome    <- as_name(enquo(outcome))
    predictors <- vapply(enquos(...), as_label, character(1))
    
    if (length(predictors) == 0) stop("Supply at least one predictor.")
    
    f <- reformulate(predictors, response = outcome)
    #print(f)
    glm(f, data = df)
}

# Mixed effects model
mixed_effects <- function(df, outcome, ..., REML = TRUE) {
  outcome    <- as_name(enquo(outcome))
  predictors <- vapply(enquos(...),
                       function(q) deparse1(quo_get_expr(q)),
                       character(1))
  
  if (length(predictors) == 0) stop("Supply at least one predictor.")
  
  f <- reformulate(predictors, response = outcome)
  # print(f)
  lmer(f, data = df, REML = REML)
}

# This I feel like 
plot_coefs <- function(model, exponentiate = FALSE, drop_intercept = TRUE) {
  d <- tidy(model, conf.int = TRUE, exponentiate = exponentiate)
  if (drop_intercept) d <- d[d$term != "(Intercept)", ]
  ref <- if (exponentiate) 1 else 0
  
  ggplot(d, aes(estimate, reorder(term, estimate))) +
    geom_vline(xintercept = ref, linetype = "dashed") +
    geom_pointrange(aes(xmin = conf.low, xmax = conf.high)) +
    labs(x = if (exponentiate) "Odds ratio (95% CI)" else "Estimate (95% CI)",
         y = NULL) +
    theme_minimal()
}

plot_binned <- function(model, bins = 50) {
  d <- data.frame(fit = fitted(model),
                  y   = model$y)
  d$bin <- cut(d$fit, breaks = quantile(d$fit, seq(0, 1, length.out = bins + 1)),
               include.lowest = TRUE)
  b <- aggregate(cbind(fit, y) ~ bin, d, mean)
  
  ggplot(b, aes(fit, y)) +
    geom_point() +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
    labs(x = "Mean predicted probability", y = "Observed proportion") +
    theme_minimal()
}

plot_resid <- function(model) {
  d <- data.frame(fitted = fitted(model),
                  resid  = residuals(model))
  
  p1 <- ggplot(d, aes(fitted, resid)) +
    geom_point(alpha = 0.2) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    labs(title = "Residuals vs fitted") + theme_minimal()
  
  p2 <- ggplot(d, aes(sample = resid)) +
    stat_qq(alpha = 0.2) + stat_qq_line() +
    labs(title = "Normal Q-Q") + theme_minimal()
  
  print(p1); print(p2)
}


#---------Linear + Mixed Models
# Literally was just switching stuff around here
# Feel like  obvious ones demo --> SI + gender vs SA + gender
# all formatted for + , but also SA ~ Alc_UD * gender 
         
simp <- linear_model(total_merged, case, gender)
summary(simp)

linear_model(total_merged, n_codes, gender)

mixed_effects(total_merged, case, gender, (1 | FID))

#--------------------
# Same big df as above but with the pivot wider, think
# I'm also going to add just the case statust 1/0 for each here
         
demo_adj_patient_out <- adjust_patient_out %>%
  left_join(demo, by = "FID", relationship = "many-to-many") %>%
  left_join(total_codes_history, by = "FID", relationship = "many-to-many")



simp <- linear_model(demo_adj_patient_out, n_codes_SI, n_codes_Alcohol_UD, gender)
summary(simp)

#---------------------- Bayesian Things
# This just using flat priors and 
# to do like if alc --> sa? 
         
d <- adjust_patient_out |>
  mutate(AUD = n_codes_Alcohol_UD > 0,
         SI  = n_codes_SI > 0)

tab <- d |> count(AUD, SI)

bayes_cond <- function(k, n, a = 1, b = 1, draws = 1e5) {
  rbeta(draws, a + k, b + n - k)   # posterior draws of P(SI | group)
}

get <- function(aud, si) tab$n[tab$AUD == aud & tab$SI == si]

p_si_aud   <- bayes_cond(get(TRUE, TRUE),  get(TRUE, TRUE)  + get(TRUE, FALSE))
p_si_noaud <- bayes_cond(get(FALSE, TRUE), get(FALSE, TRUE) + get(FALSE, FALSE))

odds <- function(p) p / (1 - p)
or   <- odds(p_si_aud) / odds(p_si_noaud)

quantile(p_si_aud, c(.025, .5, .975))
quantile(or,       c(.025, .5, .975))



post <- tibble(
  `AUD`    = p_si_aud,
  `No AUD` = p_si_noaud
) |>
  pivot_longer(everything(), names_to = "group", values_to = "p")

ggplot(post, aes(p, fill = group)) +
  geom_density(alpha = 0.5, color = NA) +
  scale_x_continuous(labels = scales::percent) +
  labs(x = "P(SI | group)", y = "Posterior density", fill = NULL,
       title = "Posterior probability of SI by AUD status") +
  theme_minimal()


ci <- quantile(or, c(.025, .5, .975))

ggplot(tibble(or = or), aes(or)) +
  geom_density(fill = "steelblue", alpha = 0.5, color = NA) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_vline(xintercept = ci, color = "firebrick",
             linetype = c("dotted", "solid", "dotted")) +
  labs(x = "Odds ratio (AUD vs no AUD)", y = "Posterior density",
       title = sprintf("OR = %.2f (95%% CrI %.2f to %.2f)", ci[2], ci[1], ci[3])) +
  theme_minimal()


























