###############################
# Dependencies
###############################
suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(ggplot2)
  library(rlang)
  library(lme4)
  library(broom)
  library(tidyverse)
  library(ggformula)
})


###############################
# Modeling Functions
###############################
# Linear model function: Use var * var for interaction 
# or just list the variables, can shift family i.e. binomial() in input
linear_model <- function(df, outcome, ..., family = gaussian()) {
  outcome    <- as_name(enquo(outcome))
  predictors <- vapply(enquos(...), as_label, character(1))
  
  if (length(predictors) == 0) stop("Supply at least one predictor.")
  
  # reformulates into the glm style equation
  f <- reformulate(predictors, response = outcome)
  glm(f, data = df, family = family)
}

# Mixed effects function
# Only grouping is FID with multiple outcome types
# Similar to linear just list vars, include (1 | FID)
# for those random effects
mixed_effects <- function(df, outcome, ..., REML = TRUE) {
  outcome    <- as_name(enquo(outcome))
  predictors <- vapply(enquos(...),
                       function(q) deparse1(quo_get_expr(q)),
                       character(1))
  
  if (length(predictors) == 0) stop("Supply at least one predictor.")
  
  f <- reformulate(predictors, response = outcome)
  lmer(f, data = df, REML = REML)
}



bayes_priors <- function(df, outcome, prior_info, a = 1, b = 1, draws = 1e5){
  
  x_sym <- rlang::as_string(rlang::ensym(prior_info))
  y_sym <- rlang::as_string(rlang::ensym(outcome))
  
  d <- df %>%
    mutate(X = {{prior_info}}> 0, 
           Y = {{outcome}} > 0) %>%
    filter(!is.na({{prior_info}})) %>%
    filter(!is.na({{outcome}}))
  
  # Get Truth table of interest
  tab <- d %>% count(X, Y)
                
  bayes_cond <- function(k, n, a = 1, b = 1, draws = 1e5) {
    rbeta(draws, a + k, b + n - k)
  }
  
  get <- function(x, y) tab$n[tab$X == x & tab$Y == y]
  
  p_y_x   <- bayes_cond(get(TRUE, TRUE),  get(TRUE, TRUE)  + get(TRUE, FALSE))
  p_y_notx <- bayes_cond(get(FALSE, TRUE), get(FALSE, TRUE) + get(FALSE, FALSE))
  
  odds <- function(p) p / (1 - p)
  or   <- odds(p_y_x) / odds(p_y_notx)
  
  quantile(p_y_x, c(.025, .5, .975), na.rm=TRUE)
  quantile(or,       c(.025, .5, .975), na.rm=TRUE)
  
  
  post <- tibble(
    `Exposed`    = p_y_x,
    `Not exposed` = p_y_notx
  ) |>
    pivot_longer(everything(), names_to = "group", values_to = "p")
  
  
  list(
    table   = tab,
    p_exposed_ci = quantile(p_y_x, c(.025, .5, .975), na.rm=TRUE),
    p_unexposed_ci = quantile(p_y_notx, c(.025, .5, .975), na.rm=TRUE),
    or = or,
    or_ci   = quantile(or, c(.025, .5, .975), na.rm=TRUE),
    post    = post,
    variables = list(x_sym, y_sym)
  )
}

###############################
# Plotting functions
###############################
easy_jitter <- function(df, x1, y1, status, plt_title){
  
  x_sym      <- rlang::ensym(x1)
  y_sym      <- rlang::ensym(y1)
  status_sym <- rlang::ensym(status)
  
  status_label <- rlang::as_name(status_sym) %>% str_replace("^case_", "")
  
  main_fml  <- rlang::new_formula(y_sym, x_sym)   # y ~ x
  color_fml <- rlang::new_formula(NULL, rlang::expr(as.factor(!!status_sym)))  
  
  gf_jitter(main_fml, data = df, color = color_fml) %>%
    gf_labs(title = plt_title,
            color = status_label) %>%
    gf_refine(scale_color_manual(values = c("grey60","#E4002B")))
}

history_ft_trends <- function(pivot_wide_df, x1, y1, status, facet = NULL){
  
  status_label <- rlang::as_label(rlang::enquo(status))
  
  # make it so cases are on top + not washed out by the controls
  plot_df <- pivot_wide_df %>%
    select({{ status }}, {{ x1 }}, {{ y1 }},  {{ facet }}) %>%
    mutate(.status = factor({{ status }}, levels = c(0, 1),
                            labels = c("control", "case"))) %>%
    filter(!is.na(.status)) %>%
    arrange(.status) 
  
  p <- ggplot(plot_df, aes(x = {{ x1 }}, y = {{ y1 }},
                           color = .status, alpha = .status, size = .status)) +
    geom_jitter() +
    scale_color_manual(values = c(control= "grey60", case = "#E4002B")) +
    scale_alpha_manual(values = c(control = 0.05, case = 0.8)) +
    scale_size_manual(values = c(control = 1, case = 1.8)) +
    theme_minimal() +
    labs(color = status_label) +
    guides(alpha = "none", size = "none")

  if (!missing(facet)) p <- p + facet_wrap(vars({{ facet }}))

  p
}


# Plotting models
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


plot_OR_bayes <- function(df){
  
  x_var <- str_replace(df$variables[[1]][1], "_", " ")
  y_var <- str_replace(df$variables[[2]][1], "case_", "")

  OR <- df$or
  ci <- df$or_ci
  
  x_labs <- paste0("Odd Ratio (", x_var, ": True vs False)")
  #plot_title <- paste0(y_var, " OR = %.2f (95% CrI %.2f to %.2f)", round(ci[2], n = 2), round(ci[1], n=2), 
                      # round(ci[3], n=2))
  
  p <- ggplot(tibble(OR = OR), aes(OR)) +
    geom_density(fill = "steelblue", alpha = 0.5, color = NA) +
    geom_vline(xintercept = 1, linetype = "dashed") +
    geom_vline(xintercept = ci, color = "firebrick",
               linetype = c("dotted", "solid", "dotted")) +
    labs(x = x_labs, y = "Posterior density",
         title = sprintf("%s: OR = %.2f (95%% CrI %.2f to %.2f)",
                         y_var, ci[2], ci[1], ci[3])) +
    theme_minimal()
  
  p 
}

plot_posterior_probability <- function(df){
  
  x_var <- str_replace(df$variables[[1]][1], "_", " ")
  y_var <- str_replace(df$variables[[2]][1], "case_", "")
  
  x_labs <- paste0("P(", y_var, "|", x_var, ")")
  main_title <- paste0("Posterior probability of ", y_var, " by ", x_var, " status")
  p <- ggplot(df$post, aes(p, fill = group)) +
    geom_density(alpha = 0.5, color = NA) +
    scale_x_continuous(labels = scales::percent) +
    labs(x = x_labs, y = "Posterior density", fill = NULL,
         title = main_title) +
    theme_minimal()
  
  p
}
