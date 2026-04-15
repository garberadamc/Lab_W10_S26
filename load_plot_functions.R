### LOAD PLOT FUNCTIONS SCRIPT

library(tidyverse)
library(ggrepel)
library(here)

#######################################################################

### Plot Two-Sample T-test Result & Density Curves of Groups

#######################################################################

plot_t_test <- function(
    data,
    group_var,
    outcome_var,
    title = NULL,
    x_label = "Wake-up time",
    y_label = "Density",
    colors = c("#0288b7", "#a90010"),
    alpha_density = 0.35,
    line_size = 1,
    digits = 2
) {
  
  # capture variable names
  group_var_quo   <- rlang::enquo(group_var)
  outcome_var_quo <- rlang::enquo(outcome_var)
  
  group_name   <- rlang::as_name(group_var_quo)
  outcome_name <- rlang::as_name(outcome_var_quo)
  
  # prep data
  df_plot <- data %>%
    dplyr::select(!!group_var_quo, !!outcome_var_quo) %>%
    dplyr::rename(group = !!group_var_quo,
                  outcome = !!outcome_var_quo) %>%
    dplyr::filter(is.finite(outcome), !is.na(group)) %>%
    dplyr::mutate(group = factor(group))
  
  # require exactly 2 groups
  if (nlevels(df_plot$group) != 2) {
    stop("This function requires exactly 2 groups in `group_var`.")
  }
  
  # group summaries
  group_stats <- df_plot %>%
    group_by(group) %>%
    summarize(
      mean_value = mean(outcome, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    )
  
  # t-test
  t_out <- stats::t.test(outcome ~ fct_rev(group), data = df_plot)
  
  t_stat <- unname(t_out$statistic)
  p_val  <- unname(t_out$p.value)
  
  mean_1 <- group_stats$mean_value[1]
  mean_2 <- group_stats$mean_value[2]
  g1     <- as.character(group_stats$group[1])
  g2     <- as.character(group_stats$group[2])
  mean_diff <- mean_2 - mean_1  
  
  # labels
  diff_lab <- paste0(
    "Mean difference (", g2, " \u2212 ", g1, ") = ",
    sprintf(paste0("%.", digits, "f"), mean_diff)
  )
  
  test_lab <- paste0(
    "t = ", sprintf(paste0("%.", digits, "f"), t_stat),
    "\n p = ", format.pval(p_val, digits = digits, eps = .001)
  )
  
  mean_labs <- group_stats %>%
    mutate(
      label = paste0(
        as.character(group), "\nMean = ",
        sprintf(paste0("%.", digits, "f"), mean_value)
      )
    )
  
  # find good annotation positions
  x_rng <- range(df_plot$outcome, na.rm = TRUE)
  dens_max <- max(
    ggplot_build(
      ggplot(df_plot, aes(x = outcome, fill = group)) +
        geom_density(alpha = alpha_density)
    )$data[[1]]$y,
    na.rm = TRUE
  )
  
  lab_x <- x_rng[1] + 0.98 * diff(x_rng)
  lab_y_top <- dens_max * 0.95
  lab_y_mid <- dens_max * 0.78
  
  # plot
  p <- ggplot(df_plot, aes(x = outcome, fill = group, color = group)) +
    geom_density(alpha = alpha_density, linewidth = line_size) +
    geom_vline(
      data = group_stats,
      aes(xintercept = mean_value, color = group),
      linewidth = 1,
      linetype = "dashed",
      show.legend = FALSE
    ) +
    scale_fill_manual(values = rep_len(colors, 2)) +
    scale_color_manual(values = rep_len(colors, 2)) +
    labs(
      title = title,
      subtitle = diff_lab,
      x = x_label,
      y = y_label,
      fill = NULL,
      color = NULL
    ) +
    annotate(
      "label",
      x = lab_x,
      y = lab_y_top,
      label = test_lab,
      color = "darkblue",
      fill = "white",
      size = 5,
      label.size = 0.25,
      hjust = 1
    ) +
    geom_label(
      data = mean_labs %>%
        mutate(
          x = mean_value,
          y = seq(dens_max * 0.70, dens_max * 0.50, length.out = nrow(mean_labs))
        ),
      aes(x = x, y = y, label = label),
      inherit.aes = FALSE,
      color = "darkblue",
      fill = "white",
      size = 4.5,
      label.size = 0.25
    ) +
    theme_classic() +
    theme(
      panel.grid.major.y = element_line(colour = "grey92"),
      panel.grid.major.x = element_line(colour = "grey95"),
      panel.grid.minor = element_blank()
    )
  
  # print teaching output in console too
  cat("\nTwo-sample t-test\n")
  cat("-----------------\n")
  cat("Outcome:", outcome_name, "\n")
  cat("Group:", group_name, "\n")
  cat("Groups:", g1, "vs", g2, "\n")
  cat("Mean difference (", g1, " - ", g2, "): ",
      round(mean_diff, digits), "\n", sep = "")
  cat("t-statistic: ", round(t_stat, digits), "\n", sep = "")
  cat("p-value: ", format.pval(p_val, digits = digits, eps = .001), "\n\n", sep = "")
  
  return(p)
}
