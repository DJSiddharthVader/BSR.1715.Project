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
                        select(where(is.numeric), where(is.factor), where(is.integer)) %>% 
                        mutate(across(where(is.factor), as.integer)) %>% 
                        pivot_longer(
                            everything(),
                            names_to='feature',
                            values_to='value'
                        ) %>%
                        group_by(feature) %>%
                        summarize(var = var(value)) %>%
                        # exclude any columns with 0 variance
                        filter(var > 0) %>% 
                        # put all columns into formula
                        pull(feature) %>% 
                        paste0(collapse=' + ') %>% 
                        sprintf('~ %s', .) %>%
                        formula() %>% 
                        # compute CCAs
                        variancePartition::canCorPairs(
                            formula=.,
                            data=data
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
    unnest(vps)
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
