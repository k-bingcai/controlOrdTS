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
                                        include_ordascont  = TRUE,
                                        ord_cls_filter     = c("ord3", "ord5", "ord7", "ordinf"),
                                        num_timepts_filter = NULL,
                                        centrality_filter  = NULL) {

  # Specify ord classes
  ord_cls <- ord_cls_filter

  # Check if dierctories exist
  skeleton_dir <- paste(sim_dir, "models", skeleton, sep = "/")
  stopifnot(file.exists(skeleton_dir))

  # Initialize main df
  main_list <- list()
  miss_df   <- NULL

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

        # Filter out missing fits; compute miss count before timepts filter
        res_i_cls_RDS  <- Filter(function(x) !is.null(x), res_i_cls_RDS_raw)
        res_i_cls_miss <- data.frame(mod_i     = mod_i,
                                     ord_cls   = cls,
                                     num_miss  = length(res_i_cls_RDS_raw) - length(res_i_cls_RDS),
                                     num_total = length(res_i_cls_RDS_raw))

        # Filter rows to requested num_timepts early to reduce memory
        if (!is.null(num_timepts_filter)) {
          res_i_cls_RDS <- lapply(res_i_cls_RDS, function(x) {
            x[as.integer(x$num_timepts) == num_timepts_filter, , drop = FALSE]
          })
        }

        # Filter rows to requested centrality type(s) early to reduce memory
        if (!is.null(centrality_filter)) {
          res_i_cls_RDS <- lapply(res_i_cls_RDS, function(x) {
            x[x$centrality_type %in% centrality_filter, , drop = FALSE]
          })
        }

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
          main_list[[length(main_list) + 1]] <- tmp
        }
        miss_df <- rbind(miss_df, res_i_cls_miss)

      }

    }

  }

  # Return
  return(list(main = do.call(rbind, main_list),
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
                                         centrality_type = c("betweenness", "closeness"),
                                         ord_cls_val     = "ord5") {

    centrality_type <- match.arg(centrality_type)
    df <- pernode_data$main %>%
        filter(centrality_type == !!centrality_type, ord_cls == !!ord_cls_val)

    if (length(unique(df$num_timepts)) > 1)
        stop("Multiple num_timepts values found; filter to a single timepoint before calling.")

    # True correlation: true params are fixed per model, so no MC variability.
    # Use first MC rep to get unique (mod_i, node, true_gramian, true_centrality).
    true_corr_df <- df %>%
        filter(mc_rep == min(mc_rep)) %>%
        group_by(ordascont, node) %>%
        summarize(true_corr = cor(true_gramian, true_centrality, method = "spearman"),
                  .groups = "drop")

    # Estimated correlation: varies across MC reps — use all reps for CIs
    est_corr_df <- df %>%
        group_by(mc_rep, ordascont, node) %>%
        summarize(est_corr = cor(est_gramian, true_centrality, method = "spearman"),
                  .groups = "drop") %>%
        group_by(ordascont, node) %>%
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
        filter(mc_rep == min(mc_rep), mod_i == first_mod, ordascont == first(ordascont)) %>%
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


ordascont_labeller <- function(x) ifelse(x, "ML", "DWLS")

#' Plot per-node correlations
#'
#' @param corr_data Output of compute_pernode_correlations
#' @param pernode_data Output of extract_pernode_sim_results (used for skeleton label)
#' @param centrality_type String used in the plot title (e.g. "betweenness")
#'
plot_pernode_correlations <- function(corr_data,
                                      pernode_data,
                                      centrality_type) {

    skeleton_label <- switch(pernode_data$skeleton,
        bringmann_2017_dataset1 = "Bringmann's (2016) 6-Node System",
        bringmann_2017_dataset2 = "Bringmann's (2016) 10-Node System",
        scale_free_seeded       = "Scale Free Network",
        stop("Invalid skeleton")
    )
    plt_title <- paste0(skeleton_label, " — cor(", tools::toTitleCase(centrality_type), ", Gramian)")

    plot_data <- corr_data$est_corr %>%
        left_join(corr_data$true_corr, by = c("ordascont", "node"))

    ggplot(plot_data, aes(x = factor(node))) +
        geom_point(aes(y = est_corr_mean), alpha = 0.4) +
        geom_errorbar(aes(ymin = est_corr_lo, ymax = est_corr_hi),
                      linewidth = 0.3, width = 0.3, alpha = 0.4) +
        geom_point(aes(y = true_corr), shape = 8, color = "red") +
        geom_hline(yintercept = 0, lty = 2, alpha = 0.3) +
        ylim(c(-1, 1)) +
        xlab("Node Index") +
        ylab(latex2exp::TeX("Spearman's $\\rho$")) +
        ggtitle(plt_title) +
        facet_grid(~ ordascont, labeller = labeller(ordascont = ordascont_labeller)) +
        theme_bw()
}


#' Plot per-node max gramian frequency (degree ordering)
#'
#' @param freq_data Output of compute_pernode_max_freq
#' @param pernode_data Output of extract_pernode_sim_results (used for skeleton label)
#'
plot_pernode_max_freq <- function(freq_data, pernode_data) {

    skeleton_label <- switch(pernode_data$skeleton,
        bringmann_2017_dataset1 = "Bringmann's (2016) 6-Node System",
        bringmann_2017_dataset2 = "Bringmann's (2016) 10-Node System",
        scale_free_seeded       = "Scale Free Network",
        stop("Invalid skeleton")
    )
    plt_title <- paste0(skeleton_label, " — Degree vs Max Node")

    nodes_info <- freq_data$nodes_info

    plot_data <- freq_data$est_max %>%
        left_join(freq_data$true_max, by = c("ord_cls", "ordascont", "node_names"))

    ggplot(plot_data, aes(x = node_names)) +
        geom_bar(aes(y = n_mean, fill = "Estimated"), stat = "identity",
                 position = position_nudge(x = 0.15), width = 0.25, alpha = 0.4) +
        geom_errorbar(aes(ymin = n_lo, ymax = n_hi),
                      position = position_nudge(x = 0.15),
                      linewidth = 0.3, width = 0.15, alpha = 0.4) +
        geom_bar(aes(y = n, fill = "True"), stat = "identity",
                 position = position_nudge(x = -0.15), width = 0.25) +
        scale_fill_manual(name = NULL, values = c("Estimated" = "grey40", "True" = "red")) +
        geom_vline(xintercept = which(nodes_info$node_breaks) + 0.5,
                   lty = 2, alpha = 0.8) +
        xlab("Nodes partitioned in increasing value of Degree") +
        ylab("Counts") +
        ggtitle(plt_title) +
        facet_grid(~ ordascont, labeller = labeller(ordascont = ordascont_labeller)) +
        theme_bw()
}


# --- Example calls ---
# NEEDS MANUAL CHECK: update sim_date, sim_folder, ord_cls_filter, num_timepts_filter

sim_date   <- "20250115_111042"
sim_folder <- "/Users/bingcai/Desktop/UNC-CH/Projects/controlOrdTS-main/resources/simulations/May252026_RnR/"
sim_dir    <- paste0(sim_folder, sim_date)

extract_b1 <- function(centrality) {
    extract_pernode_sim_results(sim_dir,
                                skeleton           = "bringmann_2017_dataset1",
                                ord_cls_filter     = "ord5",
                                num_timepts_filter = 100,
                                centrality_filter  = centrality)
}
extract_b2 <- function(centrality) {
    extract_pernode_sim_results(sim_dir,
                                skeleton           = "bringmann_2017_dataset2",
                                ord_cls_filter     = "ord5",
                                num_timepts_filter = 100,
                                centrality_filter  = centrality)
}

b1_degree  <- extract_b1("degree")
b1_between <- extract_b1("betweenness")
b1_close   <- extract_b1("closeness")

b2_degree  <- extract_b2("degree")
b2_between <- extract_b2("betweenness")
b2_close   <- extract_b2("closeness")

b1_degree_freq  <- compute_pernode_max_freq(b1_degree)
plot_pernode_max_freq(b1_degree_freq, b1_degree)

b1_between_corr <- compute_pernode_correlations(b1_between, centrality_type = "betweenness")
plot_pernode_correlations(b1_between_corr, b1_between, centrality_type = "betweenness")

b1_close_corr <- compute_pernode_correlations(b1_close, centrality_type = "closeness")
plot_pernode_correlations(b1_close_corr, b1_close, centrality_type = "closeness")

b2_degree_freq  <- compute_pernode_max_freq(b2_degree)
plot_pernode_max_freq(b2_degree_freq, b2_degree)

b2_between_corr <- compute_pernode_correlations(b2_between, centrality_type = "betweenness")
plot_pernode_correlations(b2_between_corr, b2_between, centrality_type = "betweenness")

b2_close_corr <- compute_pernode_correlations(b2_close, centrality_type = "closeness")
plot_pernode_correlations(b2_close_corr, b2_close, centrality_type = "closeness")
