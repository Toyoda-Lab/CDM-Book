# ============================================================
# CD-CAT helper functions
# ============================================================

# Add linetype to PCV trajectory plot
add_pcv_linetype <- function(p) {
  colour_mapping <- p$mapping$colour %||% p$mapping$color
  if (!is.null(colour_mapping) && is.null(p$mapping$linetype)) {
    p$mapping$linetype <- colour_mapping
  }

  for (i in seq_along(p$layers)) {
    layer_mapping <- p$layers[[i]]$mapping
    layer_colour <- layer_mapping$colour %||% layer_mapping$color
    if (!is.null(layer_colour) && is.null(layer_mapping$linetype)) {
      p$layers[[i]]$mapping$linetype <- layer_colour
    }
  }
  p
}

# Extract estimated attribute mastery patterns
extract_alpha <- function(res_list, use_alpha_field = FALSE) {
  do.call(rbind, lapply(res_list$est, function(x) {
    field <- if (use_alpha_field || !("MAP" %in% names(x$est.cat))) "alpha" else "MAP"
    a <- as.character(x$est.cat[[field]][nrow(x$est.cat)])
    as.integer(strsplit(gsub("[^01]", "", a), "")[[1]])
  }))
}

# Calculate item exposure rate
extract_exposure_rate <- function(res_list, J) {
  usage <- lapply(res_list$est, function(x) as.integer(x$item.usage))
  tabulate(unlist(usage), nbins = J) / length(usage)
}

# Compute CD-CAT evaluation metrics
compute_metrics <- function(alpha_est, exposure_rate, timing, ref_time, att_true) {
  data.frame(
    PCV = mean(apply(alpha_est == att_true, 1, all)),
    max_exposure = max(exposure_rate),
    unused_item_rate = mean(exposure_rate == 0),
    relative_time = as.numeric(timing["elapsed"]) / ref_time
  )
}

# Run CD-CAT with multiple item selection rules in parallel
run_cdcat_parallel <- function(methods, fits = NULL, dat_v, Q, MAXJ, seed = 12345) {
  results <- list()
  timings <- list()
  
  for (method in methods) {
    args <- list(
      dat = dat_v,
      itemSelect = method,
      MAXJ = MAXJ,
      n.cores = 1,
      print.progress = FALSE,
      seed = seed
    )
    
    if (!is.null(fits[[method]])) {
      args$fit <- fits[[method]]
    }
    if (method %in% c("NPS", "GNPS")) {
      args$NP.args <- list(Q = Q, gate = "AND")
    }
    
    timings[[method]] <- system.time(
      results[[method]] <- do.call(cdcat, args)
    )
  }
  
  list(results = results, timings = timings)
}

# Plot PCV trajectories
plot_pcv_trajectories <- function(cdcat_results, alpha_true, method_labels, linetype_map) {
  sim_summary <- cdcat.summary(
    cdcat.obj = cdcat_results,
    alpha = alpha_true,
    label = method_labels
  )
  
  add_pcv_linetype(sim_summary$recovery$PCVcomp) +
    scale_linetype_manual(values = linetype_map, breaks = names(linetype_map)) +
    guides(
      colour = guide_legend(override.aes = list(
        linetype = unname(linetype_map), 
        linewidth = 1.2, 
        shape = NA
      )),
      linetype = "none"
    ) +
    labs(title = NULL, subtitle = NULL, caption = NULL, x = NULL, y = NULL) +
    theme_minimal() +
    theme(
      text = element_text(size = 16),
      axis.text = element_text(size = 14),
      legend.title = element_blank(),
      legend.text = element_text(size = 14),
      legend.position = "bottom",
      legend.key.width = grid::unit(1.5, "cm"),
      legend.spacing.x = grid::unit(0.4, "cm")
    )
}

# Plot item exposure rates
plot_item_exposure <- function(exposure_rates, J, method_levels) {
  n_methods <- length(exposure_rates)
  
  plot_data <- data.frame(
    item = rep(1:J, n_methods),
    exposure_rate = unlist(exposure_rates),
    method = factor(rep(names(exposure_rates), each = J), levels = method_levels)
  )
  
  ggplot(plot_data, aes(x = item, y = exposure_rate)) +
    geom_col() +
    facet_grid(method ~ .) +
    labs(x = NULL, y = NULL) +
    theme_bw() +
    theme(
      text = element_text(size = 16),
      axis.text = element_text(size = 14),
      strip.text = element_text(size = 15),
      legend.position = "none"
    )
}
