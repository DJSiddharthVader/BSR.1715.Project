############################################################
# Dependencies
############################################################
suppressPackageStartupMessages({
    library(rlang)
    library(data.table)
    library(tidyverse)
    library(dplyr)
    library(lme4)
    library(broom)
    library(tidymodels)
})

############################################################
# Bootstrapping
############################################################
compute_all_feature_correlations <- function(all_patient_data_df, ...){

    all_patient_data_df %>%
    unnest(dataset) %>% 
    select(-FID) %>%
    rename_with(
        .fn=~ str_replace(.x, '^', ''),
        .cols=-c(history_metric, outcome.type)
    ) %>% 
    pivot_wider(
        names_from=outcome.type,
        names_prefix='outcome.',
        values_from=case_control_status
    ) %>% 
    select(
        -c(
            outcome.Alcohol_UD,
            outcome.Substance_UD
        )
    ) %>% # Alcohol UD is listed as outcome and feature, remove one
    nest(data=-c(history_metric)) %>% 
    mutate(
        vps =
            pmap(
                .progress=TRUE,
                .l=.,
                .f=
                    function(data, ...){
                        # compute variance for all columns
                        data %>% 
                        # exclude any columns with 0 variance
                        summarize(across(everything(), ~ n_distinct(.x) > 1)) %>% 
                        pivot_longer(everything(), names_to='feature', values_to='has_var') %>% 
                        filter(has_var) %>% 
                        # put all columns into formula
                        pull(feature) %>% 
                        paste0(collapse=' + ') %>% 
                        sprintf('~ %s', .) %>%
                        formula() %>% 
                        # compute CCAs
                        variancePartition::canCorPairs(
                            formula=.,
                            data=data
                            # data=data %>% head(1000)
                        ) %>%
                        as.data.frame() %>% 
                        rownames_to_column('Feature.X') %>% 
                        pivot_longer(
                            -c(Feature.X),
                            names_to='Feature.Y',
                            values_to='correlation'
                        )
                    }
            )
    ) %>%
    select(-c(data)) %>% 
    unnest(vps) %>%
    mutate(
        across(
            .cols = starts_with('Feature.'),
            .names = '{.col}.category',
            .fn = ~ case_when(
                    .x %in% PATIENT_HISTORY_SHAPE_FEATURES ~ 'history',
                    .x %in% PATIENT_DEMOGRAPHICS           ~ 'demographics',
                    str_detect(.x, '^outcome.')            ~ 'outcome',
                    .default='Other'
                )
        ),
        across(
            .cols = starts_with('Feature.'),
            .fn = ~ str_remove(.x, '^outcome.')
        )
    )
}

load_feature_correlations <- function(force_redo=FALSE, ...) {
    check_cached_results(
        results_file=FEATURE_CORRELATIONS_DATA_FILE,
        force_redo=force_redo,
        results_fnc=compute_all_feature_correlations,
        ...
    )
}

compute_and_summarize_bootstraps <- function(
    dataset,
    outcome_variable,
    predictors,
    boot_n,
    ...){
    # outcome_variable = 'case_control_status'; predictors = list("current_age", "gender", "ethnicity", "is_religious", "is_married", "n_codes.feature", "history_length", "normalized_mean_time", "KS_vs_uniform", "shannon_entropy", "burstiness", "Alcohol_UD", "Substance_UD")
    # build all bootstrap models + get coefs
    tibble(case_proportion=runif(boot_n, 0.2, 0.8)) %>% 
    mutate(bs_index=row_number()) %>% 
    mutate(
        results = 
            future_pmap(
                .l=.,
                .progress = TRUE,
                .options = furrr_options(seed = TRUE),
                controls = dataset %>% filter(case_control_status == 'control'),
                cases = dataset %>% filter(case_control_status == 'case'),
                model_formula =
                    # intersect(predictors, valid_predictors) %>%
                    predictors %>% 
                    paste0(collapse=' + ') %>%
                    sprintf('%s ~ %s', outcome_variable, .) %>%
                    formula(),
                .f = 
                    function(controls, cases, case_proportion, model_formula, ...) {
                        controls %>% 
                        slice_sample(
                            n = as.integer(round(nrow(cases) * (1 - case_proportion) / case_proportion)),
                            replace = FALSE
                        ) %>% 
                        bind_rows(cases) %>%
                        mutate(across(where(is.factor), fct_drop)) %>% 
                        glm(
                            data = .,
                            formula = model_formula,
                            family = binomial() # logistic regression
                        ) %>%
                        broom::tidy(exponentiate = TRUE)
                    }
        )
    ) %>% 
    unnest(results) %>%
    select(-c(statistic))
}

compute_and_summarize_all_bootstraps <- function(
    all_patient_data_df,
    outcome_variable,
    predictors,
    boot_n=100,
    boot_seed=20220716,
    ...){
    # boot_n=5; boot_seed=20220716; outcome_variable = 'case_control_status'; predictors = list("current_age", "gender", "ethnicity", "is_religious", "is_married", "n_codes.feature", "history_length", "normalized_mean_time", "KS_vs_uniform", "shannon_entropy", "burstiness", "Alcohol_UD", "Substance_UD")
    all_patient_data_df %>% 
    mutate(
        results=
            future_pmap(
                .l = .,
                .f = compute_and_summarize_bootstraps,
                boot_n = boot_n,
                outcome_variable = outcome_variable,
                predictors = predictors,
                .options = furrr_options(seed = boot_seed),
                .progress = TRUE
            )
    ) %>%
    select(-c(dataset)) %>% 
    unnest(results)
}

load_all_bootstrap_results <- function(force_redo=FALSE, ...) {
    check_cached_results(
        results_file=ALL_BOOTSTRAP_RESULTS_DATA_FILE,
        force_redo=force_redo,
        results_fnc=compute_and_summarize_all_bootstraps,
        ...
    )
}

