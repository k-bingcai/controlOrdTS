library(ggplot2)
library(tidyr)
library(dplyr)
library(kableExtra)


#' Function to extract simulation results
#'
#' @param sim_dir simulation directory
#' @param skeleton name of skeleton to plot for
extract_sim_results <- function(sim_dir,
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
    ordascont_loopvars <- c("_results.RDS", "_results_ordascont.RDS")
  } else {
    ordascont_loopvars <- c("_results.RDS")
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

        # Compute average over MC samples
        tmp_res <- lapply(res_i_cls_RDS,
                          function(x) as.matrix(subset(x, select = -c(num_timepts))))
        tmp_res <- simplify2array(tmp_res)
        avg_res <- apply(tmp_res, 1:2, mean, na.rm = TRUE)
        avg_res <- as.data.frame(avg_res)

        # Add back number of timepoints from row names
        avg_res$num_timepts <- as.integer(unlist(lapply(strsplit(rownames(avg_res), split = "=="),
                                                        function(x) x[2])))
        rownames(avg_res) <- NULL

        # Add ordascont indicator to data frame
        if (oac == "_results.RDS") {
          avg_res$ordascont <- FALSE
        } else if (oac == "_results_ordascont.RDS") {
          avg_res$ordascont <- TRUE
        } else {
          stop("[ERROR] Invalid `oac` value.")
        }

        # Append to main dataframe (mod_i, ord_cls)
        avg_res$mod_i   <- mod_i
        avg_res$ord_cls <- cls
        main_df <- rbind(main_df, avg_res)
        miss_df <- rbind(miss_df, res_i_cls_miss)

      }

    }

  }

  # Return
  return(list(main = main_df,
              miss = miss_df,
              skeleton = skeleton))

}


# Function for ord label
convert_ord_label <- function(x) {
  tools::toTitleCase(tail(strsplit(x, "ord")[[1]], 1))
}
convert_ord_label <- Vectorize(convert_ord_label)


#' Compute Spearman correlation between phi_mse and gramian recovery metrics,
#' with bootstrap SEs resampling at the model (mod_i) level.
#'
#' Correlation computed across models and num_timepts for each (ord_cls, ordascont).
#' Bootstrap resamples mod_i (not rows) because observations from the same model
#' across num_timepts are not independent.
#'
#' Returns corr_mse_sp_rank  = cor(phi_mse, gramian_sp_rank_corr)
#'         corr_mse_max_node = cor(phi_mse, est_correct_max_node)
#'         with SE and 95% CI for each.
#'
compute_mse_gramian_corr <- function(sim_results, B = 1000) {

  warning("[WARNING] Correlation is collapsed across num_timepts")

  df <- sim_results$main

  compute_corr <- function(d) {
    data.frame(
      corr_mse_sp_rank  = cor(d$phi_mse, d$gramian_sp_rank_corr,  method = "spearman"),
      corr_mse_max_node = cor(d$phi_mse, d$est_correct_max_node, method = "spearman")
    )
  }

  df %>%
    group_by(ord_cls, ordascont) %>%
    group_modify(function(d, key) {

      # Point estimate
      point <- compute_corr(d)

      # Bootstrap: resample mod_i with replacement, keeping all num_timepts per model
      mods  <- unique(d$mod_i)
      boots <- replicate(B, {
        mods_b <- sample(mods, length(mods), replace = TRUE)
        d_b    <- do.call(rbind, lapply(mods_b, function(m) d[d$mod_i == m, ]))
        compute_corr(d_b)
      }, simplify = FALSE)
      boots <- do.call(rbind, boots)

      data.frame(
        corr_mse_sp_rank     = point$corr_mse_sp_rank,
        corr_mse_sp_rank_se  = sd(boots$corr_mse_sp_rank),
        corr_mse_sp_rank_lo  = point$corr_mse_sp_rank  - 1.96 * sd(boots$corr_mse_sp_rank),
        corr_mse_sp_rank_hi  = point$corr_mse_sp_rank  + 1.96 * sd(boots$corr_mse_sp_rank),
        corr_mse_max_node    = point$corr_mse_max_node,
        corr_mse_max_node_se = sd(boots$corr_mse_max_node),
        corr_mse_max_node_lo = point$corr_mse_max_node - 1.96 * sd(boots$corr_mse_max_node),
        corr_mse_max_node_hi = point$corr_mse_max_node + 1.96 * sd(boots$corr_mse_max_node)
      )
    }) %>%
    ungroup()

}


#' Plot Spearman correlation between phi_mse and a gramian recovery metric
#'
#' @param corr_data Output of compute_mse_gramian_corr
#' @param sim_results Output of extract_sim_results (used for skeleton label)
#' @param column One of "corr_mse_sp_rank" or "corr_mse_max_node"
#'
plot_mse_gramian_corr <- function(corr_data, sim_results,
                                  column = c("corr_mse_sp_rank", "corr_mse_max_node")) {

  column <- match.arg(column)

  if (sim_results$skeleton == "bringmann_2017_dataset1") {
    plt_title <- "Bringmann's (2016) 6-Node System"
  } else if (sim_results$skeleton == "bringmann_2017_dataset2") {
    plt_title <- "Bringmann's (2016) 10-Node System"
  } else if (sim_results$skeleton == "scale_free_seeded") {
    plt_title <- "Scale Free Network"
  } else {
    stop("Invalid skeleton")
  }

  if (column == "corr_mse_sp_rank") {
    ylabel <- latex2exp::TeX("Spearman's $\\rho$ ($\\Phi_{mse}$,  $\\rho_{true,\\ est}$)")
  } else if (column == "corr_mse_max_node") {
    ylabel <- latex2exp::TeX("Spearman's $\\rho$ ($\\Phi_{mse}$,  P(max node))")
  }

  create_ordascont_label <- function(x) {
    ifelse(x == "TRUE", "Ordinal-as-Continuous", "Ordinal (DWLS)")
  }

  plot_data <- corr_data %>%
    mutate(ord_cls_lab = convert_ord_label(ord_cls),
           ordascont   = as.character(ordascont))

  lo_col <- paste0(column, "_lo")
  hi_col <- paste0(column, "_hi")

  ggplot(plot_data, aes(x = ord_cls_lab, y = !!sym(column))) +
    geom_point() +
    geom_errorbar(aes(ymin = !!sym(lo_col), ymax = !!sym(hi_col)),
                  linewidth = 0.3, width = 0.3) +
    geom_hline(yintercept = 0, lty = 3, alpha = 0.4) +
    ylim(c(-1, 0)) +
    facet_grid(~ ordascont, labeller = labeller(ordascont = create_ordascont_label)) +
    xlab("Number of Ordinal Categories") +
    ylab(ylabel) +
    theme_bw() +
    ggtitle(plt_title)

}


#' Produce a LaTeX table of point correlations with bootstrap SEs
#'
#' ordascont conditions appear as column groups, mirroring the plot facets.
#'
#' @param corr_data Output of compute_mse_gramian_corr
#'
table_mse_gramian_corr <- function(corr_data) {

  create_ordascont_label <- function(x) {
    ifelse(x, "Ordinal-as-Continuous", "Ordinal (DWLS)")
  }

  fmt <- function(d, val_col, se_col) {
    d %>%
      arrange(ord_cls) %>%
      mutate(ord_cls_lab   = convert_ord_label(ord_cls),
             ordascont_lab = factor(create_ordascont_label(ordascont),
                                    levels = c("Ordinal (DWLS)", "Ordinal-as-Continuous")),
             val = sprintf("%.3f (%.3f)", !!sym(val_col), !!sym(se_col))) %>%
      select(ord_cls_lab, ordascont_lab, val) %>%
      pivot_wider(names_from = ordascont_lab, values_from = val)
  }

  tbl_sp_rank  <- fmt(corr_data, "corr_mse_sp_rank",  "corr_mse_sp_rank_se")
  tbl_max_node <- fmt(corr_data, "corr_mse_max_node", "corr_mse_max_node_se")
  tbl <- rbind(tbl_sp_rank, tbl_max_node)
  n   <- nrow(tbl_sp_rank)

  knitr::kable(tbl, format = "latex", booktabs = TRUE, escape = FALSE,
               col.names = c("Ordinal Categories", "DWLS", "ML"),
               caption = "Spearman correlation between $\\Phi$ MSE and gramian recovery metrics (bootstrap SE in parentheses).") %>%
    kableExtra::pack_rows("$\\rho(\\Phi_{\\mathrm{mse}},\\ \\rho_{\\mathrm{true,est}})$",
                          1, n, escape = FALSE, bold = FALSE,
                          extra_latex_after = "\\addlinespace[0.3em]") %>%
    kableExtra::pack_rows("$\\rho(\\Phi_{\\mathrm{mse}},\\ P(\\mathrm{max\\ node}))$",
                          n + 1, 2*n, escape = FALSE, bold = FALSE,
                          latex_gap_space   = "0.8em",
                          extra_latex_after = "\\addlinespace[0.3em]")

}


# Extract simulations
sim_date   <- "20250115_111042"
sim_folder <- "/Users/bingcai/Desktop/UNC-CH/Projects/controlOrdTS-main/resources/simulations/May252026_RnR/"

bringmann_1_out <- extract_sim_results(paste0(sim_folder, sim_date),
                                       skeleton = "bringmann_2017_dataset1")
bringmann_2_out <- extract_sim_results(paste0(sim_folder, sim_date),
                                       skeleton = "bringmann_2017_dataset2")

b1_corr <- compute_mse_gramian_corr(bringmann_1_out)
plot_mse_gramian_corr(b1_corr, bringmann_1_out, column = "corr_mse_sp_rank")
plot_mse_gramian_corr(b1_corr, bringmann_1_out, column = "corr_mse_max_node")

b2_corr <- compute_mse_gramian_corr(bringmann_2_out)
plot_mse_gramian_corr(b2_corr, bringmann_2_out, column = "corr_mse_sp_rank")
plot_mse_gramian_corr(b2_corr, bringmann_2_out, column = "corr_mse_max_node")

# sf_corr <- compute_mse_gramian_corr(scale_free_out)
# plot_mse_gramian_corr(sf_corr, scale_free_out, column = "corr_mse_sp_rank")
# plot_mse_gramian_corr(sf_corr, scale_free_out, column = "corr_mse_max_node")

