############################################################
# Dependencies
############################################################
suppressPackageStartupMessages({
    library(GGally)
    library(scales)
    library(cowplot)
    library(patchwork)
    library(ggbeeswarm)
})

############################################################
# Utilities
############################################################
make_ggtheme <- function(...){
    theme(
        panel.grid.major=element_blank(), 
        panel.grid.minor=element_blank(), 
        panel.background=element_blank(),
        axis.line=
            element_line(
                color="black",
                linewidth=1/2.13
            ),
        axis.ticks=
            element_line(
                color="black",
                linewidth=1/2.13
            ),
        axis.ticks.length=unit(3, "pt"),
        axis.title=
            element_text(
                family="sans",
                face="bold",
                color="black",
                size=10
            ),
        axis.text=
            element_text(
                family="sans",
                face="bold",
                color="black",
                size=8
            ),
        ...
    )
}

############################################################
# Other Plots
############################################################
make_single_ggbar <- function(col_name, plot_df=demographics_df){
    plot_df %>% 
    select(!!sym(col_name)) %>%
    count(!!sym(col_name)) %>% 
    add_column(feature=col_name) %>%  # dummy x-axis
    mutate(pct=prop.table(n)) %>%  # counts to percentages
    arrange(!!sym(col_name)) %>% 
    mutate(ypos=1 - (cumsum(pct) - pct/2)) %>%  # percentage label position on figure
    {
        ggplot(
            data=.,
            aes(
                x=feature,
                y=pct,
                fill=.data[[col_name]],
            )
        ) + 
        geom_col(position='stack') +  # stacked bar plot
        geom_text(
            aes(
                label=scales::percent(pct, accuracy=0.1),
                y=ypos
            ),
            vjust=0.5,    # nudge above top of bar
            size = 3
        ) + 
        scale_y_continuous(labels=scales::percent) +
        guides(fill=guide_legend(ncol=1)) +
        make_ggtheme() +
        theme(
            legend.position='right',
            axis.title=element_blank()
        )
    }
}

plot_outcome_frequencies <- function(plot_df) {
    ggplot(
        data=plot_df,
        mapping=
            aes(
                x=outcome.type,
                y=pct
            )
    ) + 
    geom_col(aes(fill=case_control_status), position='stack') +  # stacked bar plot
    geom_hline(yintercept=0.25, linetype='dashed', linewidth=0.3, color='black') +
    # geom_hline(yintercept=0.50, linetype='dashed', linewidth=0.6, color='red'  ) +
    geom_hline(yintercept=0.75, linetype='dashed', linewidth=0.3, color='black') +
    geom_text(
        aes(
            y=ypos,
            label=
                scales::number(
                    n,
                    accuracy=0.1,
                    scale_cut=scales::cut_short_scale()
                ),
        ),
        vjust=0.5,    # nudge above top of bar
        size = 3
    ) + 
    facet_grid(
        cols=vars(outcome.definition),
        # rows=vars(metric),
        scales='free'
    ) +
    scale_y_continuous(labels=scales::percent) +
    make_ggtheme() +
    theme(
        axis.text.x=element_text(angle=45, hjust=1, vjust=1),
        axis.title=element_blank(),
        legend.title=element_blank()
    )
}

plot_case_features <- function(plot_df){
    ggplot(
        data=plot_df,
        mapping=
            aes(
                x=earliest_diagnosis,
                y=value,
                color=outcome.type
            )
    ) + 
    geom_point(size=0.75, alpha=0.6) +
    geom_vline(xintercept=0.25, linetype='dashed', linewidth=0.3, color='black') +
    geom_vline(xintercept=0.50, linetype='dashed', linewidth=0.6, color='black') +
    geom_vline(xintercept=0.75, linetype='dashed', linewidth=0.3, color='black') +
    facet_grid(
        rows=vars(metric),
        scales='free_y'
    ) +
    make_ggtheme() +
    theme(
        # axis.text.x=element_text(angle=45, hjust=0.5, vjust=0.5),
        axis.title.y=element_blank(),
        legend.title=element_blank()
    )
}

plot_history_feature_distribution <- function(plot_df){
    ggplot(
        data=plot_df,
        mapping=
            aes(
                x=history_shape_feature,
                y=value
            )
    ) +
    # geom_boxplot() +
    geom_violin(trim=FALSE, alpha=0.6) + 
    # geom_beeswarm(width=0.15, alpha=0.5, size=1.5) +
    geom_quasirandom(width=0.25, alpha=0.5, size=1.5) +
    ggh4x::facet_nested(
        rows = vars(history_metric), 
        cols = vars(complexity, history_shape_feature),
        scales = 'free',
        independent = 'y',
        strip = 
            ggh4x::strip_nested(
                by_layer_x = TRUE,
                text_x = 
                    list(
                        ggplot2::element_text(),  # outer
                        ggplot2::element_blank()  # inner
                    )
            )
    ) +
    make_ggtheme() +
    theme(
        legend.position='top',
        axis.title=element_blank(),
        axis.text.x=element_text(angle=45, hjust=1, vjust=1)
    )
}

############################################################
# Plot Modelling Results
############################################################
plot_coefs <- function(model, exponentiate = FALSE, drop_intercept = TRUE) {
    d <- tidy(model, conf.int = TRUE, exponentiate = exponentiate)
    if (drop_intercept) d <- d[d$term != "(Intercept)", ]
    ref <- if (exponentiate) 1 else 0
    
    ggplot(d, aes(estimate, reorder(term, estimate))) +
        geom_vline(xintercept = ref, linetype = "dashed") +
        geom_pointrange(aes(xmin = conf.low, xmax = conf.high)) +
        labs(x = if (exponentiate) "Odds ratio (95% CI)" else "Estimate (95% CI)",
             y = NULL) +
        make_ggtheme()
}

plot_binned <- function(model, bins = 50) {
    d <- 
        data.frame(
            fit = fitted(model),
            y   = model$y
        )
    d$bin <- cut(d$fit, breaks = quantile(d$fit, seq(0, 1, length.out = bins + 1)),
                 include.lowest = TRUE)
    b <- aggregate(cbind(fit, y) ~ bin, d, mean)
    
    ggplot(b, aes(fit, y)) +
      geom_point() +
      geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
      labs(x = "Mean predicted probability", y = "Observed proportion") +
        make_ggtheme()
}

plot_resid <- function(model) {
    d <- 
        data.frame(
            fitted = fitted(model),
            resid  = residuals(model)
        )
    
    p1 <- ggplot(d, aes(fitted, resid)) +
      geom_point(alpha = 0.2) +
      geom_hline(yintercept = 0, linetype = "dashed") +
      labs(title = "Residuals vs fitted") + theme_minimal()
        make_ggtheme()
    
    p2 <- ggplot(d, aes(sample = resid)) +
      stat_qq(alpha = 0.2) + stat_qq_line() +
      labs(title = "Normal Q-Q") + theme_minimal()
        make_ggtheme()

    (p2 + p2) # patchwork arrangement
}

############################################################
# Plot Bootstrapping Results
############################################################
