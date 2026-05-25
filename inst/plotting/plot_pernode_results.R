library(ggplot2)
library(tidyr)
library(dplyr)


# Function for ord label
convert_ord_label <- function(x) {
  tools::toTitleCase(tail(strsplit(x, "ord")[[1]], 1))
}
convert_ord_label <- Vectorize(convert_ord_label)


#' Read all _pernode.RDS files for a given skeleton and combine into one data frame
#'
extract_pernode_sim_results <- function(sim_dir,
                                        skeleton,
                                        include_ordascont = TRUE) {

  # Specify ord classes
  ord_cls <- c("ord3", "ord5", "ord7", "ordinf")

  # Check if dierctories exist
  skeleton_dir <- paste(sim_dir, "models", skeleton, sep = "/")
  stopifnot(file.exists(skeleton_dir))

  # Initialize main df
  main_df <- NULL
  miss_df <- NULL

  # Additional loop if we include ordascont
  if (include_ordascont) {
    ordascont_loopvars <- c("_pernode_results.RDS", "_pernode_results_ordascont.RDS")
  } else {
    ordascont_loopvars <- c("_pernode_results.RDS")
  }

  # Loop through models in skeleton_dir
  mod_files <- list.files(skeleton_dir)
  for (mod_i in mod_files) {

    # Create string to read file from results
    for (cls in ord_cls) {

      # Extra loop for ordascont
      for (oac in ordascont_loopvars) {

        # Specify file paths
        res_i_cls_filename <- paste("TS_list_", mod_i, "_", cls, oac,
                                    sep = "")
        res_i_cls_filepath <- paste(skeleton_dir,
                                    mod_i,
                                    "results",
                                    res_i_cls_filename,
                                    sep = "/")

        # Read the results file
        if (file.exists(res_i_cls_filepath)) {
          res_i_cls_RDS_raw <- readRDS(res_i_cls_filepath)
        } else {
          cat(paste0("[WARNING] ", res_i_cls_filepath, " is missing\n"))
          next
        }

        # Filter out missing fits
        res_i_cls_RDS <- Filter(function(x) !is.null(x), res_i_cls_RDS_raw)
        res_i_cls_miss <- data.frame(mod_i = mod_i,
                                     ord_cls = cls,
                                     num_miss = length(res_i_cls_RDS_raw) - length(res_i_cls_RDS),
                                     num_total = length(res_i_cls_RDS_raw))

        # Append each MC rep to main dataframe (mod_i, ord_cls)
        for (k in seq_along(res_i_cls_RDS)) {
          tmp        <- res_i_cls_RDS[[k]]
          tmp$mc_rep <- k

          # Add ordascont indicator to data frame
          if (oac == "_pernode_results.RDS") {
            tmp$ordascont <- FALSE
          } else if (oac == "_pernode_results_ordascont.RDS") {
            tmp$ordascont <- TRUE
          } else {
            stop("[ERROR] Invalid `oac` value.")
          }

          tmp$mod_i   <- mod_i
          tmp$ord_cls <- cls
          main_df <- rbind(main_df, tmp)
        }
        miss_df <- rbind(miss_df, res_i_cls_miss)

      }

    }

  }

  # Return
  return(list(main = main_df,
              miss = miss_df,
              skeleton = skeleton))

}


#' Compute per-node Spearman correlations across models, with MC-based 95% CIs
#'
#' Returns two data frames:
#'   $true_corr: Spearman(true_gramian, true_centrality) per node across models
#'               (does not vary with MC rep — computed from first rep only)
#'   $est_corr:  Spearman(est_gramian, true_centrality) per node across models,
#'               summarized as mean + 95% CI across MC reps
#'
compute_pernode_correlations <- function(pernode_data,
                                         centrality_type = c("betweenness", "closeness")) {

    centrality_type <- match.arg(centrality_type)
    df <- pernode_data$main %>% filter(centrality_type == !!centrality_type)

    # True correlation: true params are fixed per model, so no MC variability.
    # Use first MC rep to get unique (mod_i, node, true_gramian, true_centrality).
    true_corr_df <- df %>%
        filter(mc_rep == min(mc_rep)) %>%
        group_by(num_timepts, ord_cls, ordascont, node) %>%
        summarize(true_corr = cor(true_gramian, true_centrality, method = "spearman"),
                  .groups = "drop")

    # Estimated correlation: varies across MC reps — use all reps for CIs
    est_corr_df <- df %>%
        group_by(mc_rep, num_timepts, ord_cls, ordascont, node) %>%
        summarize(est_corr = cor(est_gramian, true_centrality, method = "spearman"),
                  .groups = "drop") %>%
        group_by(num_timepts, ord_cls, ordascont, node) %>%
        summarize(est_corr_mean = mean(est_corr, na.rm = TRUE),
                  est_corr_se   = sd(est_corr, na.rm = TRUE) / sqrt(sum(!is.na(est_corr))),
                  est_corr_lo   = est_corr_mean - 1.96 * est_corr_se,
                  est_corr_hi   = est_corr_mean + 1.96 * est_corr_se,
                  .groups = "drop")

    list(true_corr = true_corr_df,
         est_corr  = est_corr_df)
}


#' Compute proportion of models where each node has the maximal gramian, ordered by degree
#'
#' Uses degree centrality (fixed per skeleton) to order nodes on the x-axis.
#' For true gramian: proportion across models (no MC variability).
#' For estimated gramian: proportion across models per MC rep, summarized as mean +/- 1.96 SE.
#'
compute_pernode_max_freq <- function(pernode_data) {

    df <- pernode_data$main %>% filter(centrality_type == "degree")

    # Get unique degree values per node (fixed across all models/reps for a given skeleton)
    first_mod    <- df$mod_i[1]
    uniq_degrees <- df %>%
        filter(mc_rep == min(mc_rep), mod_i == first_mod) %>%
        arrange(node) %>%
        pull(true_centrality)
    node_order        <- order(uniq_degrees)
    centrality_sorted <- sort(uniq_degrees)
    node_breaks       <- tail(centrality_sorted, -1) - head(centrality_sorted, -1) > 0
    nodes_info        <- list(node_order  = node_order,
                              node_values = centrality_sorted,
                              node_breaks = node_breaks)
    node_levels <- paste("V", nodes_info$node_order, sep = "")

    # True max node: fixed per model, use first MC rep only
    true_max_df <- df %>%
        filter(mc_rep == min(mc_rep)) %>%
        group_by(num_timepts, ord_cls, ordascont, mod_i) %>%
        summarize(max_node = node[which.max(true_gramian)], .groups = "drop") %>%
        mutate(node_names = factor(paste("V", max_node, sep = ""), levels = node_levels)) %>%
        group_by(num_timepts, ord_cls, ordascont, node_names) %>%
        dplyr::count(.drop = FALSE)

    # Estimated max node: varies across MC reps — use all reps for CIs
    est_max_df <- df %>%
        group_by(mc_rep, num_timepts, ord_cls, ordascont, mod_i) %>%
        summarize(max_node = node[which.max(est_gramian)], .groups = "drop") %>%
        mutate(node_names = factor(paste("V", max_node, sep = ""), levels = node_levels)) %>%
        group_by(mc_rep, num_timepts, ord_cls, ordascont, node_names) %>%
        dplyr::count(.drop = FALSE) %>%
        group_by(num_timepts, ord_cls, ordascont, node_names) %>%
        summarize(n_mean = mean(n, na.rm = TRUE),
                  n_se   = sd(n, na.rm = TRUE) / sqrt(sum(!is.na(n))),
                  n_lo   = n_mean - 1.96 * n_se,
                  n_hi   = n_mean + 1.96 * n_se,
                  .groups = "drop")

    list(true_max   = true_max_df,
         est_max    = est_max_df,
         nodes_info = nodes_info)
}


#' Plot per-node correlations
#'
#' True correlation shown as a red star nudged left; estimated as point + errorbar.
#'
#' @param corr_data Output of compute_pernode_correlations
#' @param pernode_data Output of extract_pernode_sim_results (used for skeleton label)
#' @param num_timepts_val Number of timepoints to filter to
#' @param ordascont_val Logical; which ordascont condition to show
#'
plot_pernode_correlations <- function(corr_data,
                                      pernode_data,
                                      num_timepts_val,
                                      ordascont_val = FALSE) {

    if (pernode_data$skeleton == "bringmann_2017_dataset1") {
        plt_title <- "Bringmann's (2016) 6-Node System"
    } else if (pernode_data$skeleton == "bringmann_2017_dataset2") {
        plt_title <- "Bringmann's (2016) 10-Node System"
    } else if (pernode_data$skeleton == "scale_free_seeded") {
        plt_title <- "Scale Free Network"
    } else {
        stop("Invalid skeleton")
    }

    # Combine true and estimated for the selected condition
    plot_data <- corr_data$est_corr %>%
        filter(ordascont == ordascont_val, num_timepts == num_timepts_val) %>%
        left_join(corr_data$true_corr %>%
                      filter(ordascont == ordascont_val, num_timepts == num_timepts_val),
                  by = c("num_timepts", "ord_cls", "ordascont", "node"))

    plot_data <- plot_data %>%
        mutate(ord_cls_lab = convert_ord_label(ord_cls))

    ggplot(plot_data, aes(x = factor(node))) +
        geom_point(aes(y = est_corr_mean)) +
        geom_errorbar(aes(ymin = est_corr_lo, ymax = est_corr_hi),
                      linewidth = 0.3, width = 0.3) +
        geom_point(aes(y = true_corr), shape = 8, color = "red",
                   position = position_nudge(x = -0.2)) +
        geom_hline(yintercept = 0, lty = 2, alpha = 0.3) +
        ylim(c(-1, 1)) +
        xlab("Node Index") +
        ylab(latex2exp::TeX("Spearman's $\\rho$")) +
        ggtitle(plt_title) +
        facet_grid(~ ord_cls_lab) +
        theme_bw()
}


#' Plot per-node max gramian frequency (degree ordering)
#'
#' True count shown as a red star nudged left; estimated as bar + errorbar.
#'
#' @param freq_data Output of compute_pernode_max_freq
#' @param pernode_data Output of extract_pernode_sim_results (used for skeleton label)
#' @param num_timepts_val Number of timepoints to filter to
#' @param ordascont_val Logical; which ordascont condition to show
#'
plot_pernode_max_freq <- function(freq_data,
                                  pernode_data,
                                  num_timepts_val,
                                  ordascont_val = FALSE) {

    if (pernode_data$skeleton == "bringmann_2017_dataset1") {
        plt_title <- "Bringmann's (2016) 6-Node System"
    } else if (pernode_data$skeleton == "bringmann_2017_dataset2") {
        plt_title <- "Bringmann's (2016) 10-Node System"
    } else if (pernode_data$skeleton == "scale_free_seeded") {
        plt_title <- "Scale Free Network"
    } else {
        stop("Invalid skeleton")
    }

    nodes_info <- freq_data$nodes_info

    # Combine true and estimated for the selected condition
    plot_data <- freq_data$est_max %>%
        filter(ordascont == ordascont_val, num_timepts == num_timepts_val) %>%
        left_join(freq_data$true_max %>%
                      filter(ordascont == ordascont_val, num_timepts == num_timepts_val),
                  by = c("num_timepts", "ord_cls", "ordascont", "node_names"))

    plot_data <- plot_data %>%
        mutate(ord_cls_lab = convert_ord_label(ord_cls))

    ggplot(plot_data, aes(x = node_names)) +
        geom_bar(aes(y = n_mean, fill = "Estimated"), stat = "identity",
                 position = position_nudge(x = 0.15), width = 0.25) +
        geom_errorbar(aes(ymin = n_lo, ymax = n_hi),
                      position = position_nudge(x = 0.15),
                      linewidth = 0.3, width = 0.15) +
        geom_bar(aes(y = n, fill = "True"), stat = "identity",
                 position = position_nudge(x = -0.15), width = 0.25) +
        scale_fill_manual(values = c("Estimated" = "grey40", "True" = "red")) +
        geom_vline(xintercept = which(nodes_info$node_breaks) + 0.5,
                   lty = 2, alpha = 0.3) +
        xlab("Nodes partitioned in increasing value of Degree") +
        ylab("Counts") +
        ggtitle(plt_title) +
        facet_grid(~ ord_cls_lab) +
        theme_bw()
}


# --- Example calls (mirrors plot_results.R bottom section) ---
# NEEDS MANUAL CHECK: update sim_date and sim_folder to match your environment

# sim_date   <- "20250115_111042"
# sim_folder <- "/home/bing/Desktop/UNC-CH/projects/controlOrdTS_all/resources/simulations/"
#
# bringmann_1_pernode <- extract_pernode_sim_results(paste0(sim_folder, sim_date),
#                                                    skeleton = "bringmann_2017_dataset1")
# bringmann_2_pernode <- extract_pernode_sim_results(paste0(sim_folder, sim_date),
#                                                    skeleton = "bringmann_2017_dataset2")
# scale_free_pernode  <- extract_pernode_sim_results(paste0(sim_folder, sim_date),
#                                                    skeleton = "scale_free_seeded")
#
# b1_corr <- compute_pernode_correlations(bringmann_1_pernode, centrality_type = "betweenness")
# plot_pernode_correlations(b1_corr, bringmann_1_pernode, num_timepts_val = 100)
#
# b2_corr <- compute_pernode_correlations(bringmann_2_pernode, centrality_type = "betweenness")
# plot_pernode_correlations(b2_corr, bringmann_2_pernode, num_timepts_val = 100)
#
# sf_corr <- compute_pernode_correlations(scale_free_pernode, centrality_type = "betweenness")
# plot_pernode_correlations(sf_corr, scale_free_pernode, num_timepts_val = 100)
#
# b1_freq <- compute_pernode_max_freq(bringmann_1_pernode)
# plot_pernode_max_freq(b1_freq, bringmann_1_pernode, num_timepts_val = 100)
#
# b2_freq <- compute_pernode_max_freq(bringmann_2_pernode)
# plot_pernode_max_freq(b2_freq, bringmann_2_pernode, num_timepts_val = 100)
#
# sf_freq <- compute_pernode_max_freq(scale_free_pernode)
# plot_pernode_max_freq(sf_freq, scale_free_pernode, num_timepts_val = 100)
