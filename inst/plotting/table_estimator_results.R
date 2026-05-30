# --- Extract per-estimator summary tables from simulation results --- #
# Companion to plot_results.R.
# Addresses reviewer request to show ML and DWLS values directly,
# rather than only the DWLS-vs-ML difference.

library(dplyr)
library(tidyr)
library(knitr)
library(kableExtra)

convert_ord_label <- function(x) {
  tools::toTitleCase(tail(strsplit(x, "ord")[[1]], 1))
}
convert_ord_label <- Vectorize(convert_ord_label)


extract_sim_results <- function(sim_dir, skeleton, include_ordascont = TRUE) {

  ord_cls <- c("ord3", "ord5", "ord7", "ordinf")
  skeleton_dir <- paste(sim_dir, "models", skeleton, sep = "/")
  stopifnot(file.exists(skeleton_dir))

  main_df <- NULL
  miss_df <- NULL

  ordascont_loopvars <- if (include_ordascont) {
    c("_results.RDS", "_results_ordascont.RDS")
  } else {
    c("_results.RDS")
  }

  mod_files <- list.files(skeleton_dir)
  for (mod_i in mod_files) {
    for (cls in ord_cls) {
      for (oac in ordascont_loopvars) {

        res_i_cls_filename <- paste("TS_list_", mod_i, "_", cls, oac, sep = "")
        res_i_cls_filepath <- paste(skeleton_dir, mod_i, "results",
                                    res_i_cls_filename, sep = "/")

        if (file.exists(res_i_cls_filepath)) {
          res_i_cls_RDS_raw <- readRDS(res_i_cls_filepath)
        } else {
          cat(paste0("[WARNING] ", res_i_cls_filepath, " is missing\n"))
          next
        }

        res_i_cls_RDS <- Filter(function(x) !is.null(x), res_i_cls_RDS_raw)
        res_i_cls_miss <- data.frame(
          mod_i     = mod_i,
          ord_cls   = cls,
          num_miss  = length(res_i_cls_RDS_raw) - length(res_i_cls_RDS),
          num_total = length(res_i_cls_RDS_raw)
        )

        tmp_res <- lapply(res_i_cls_RDS,
                          function(x) as.matrix(subset(x, select = -c(num_timepts))))
        tmp_res <- simplify2array(tmp_res)
        avg_res <- as.data.frame(apply(tmp_res, 1:2, mean, na.rm = TRUE))

        avg_res$num_timepts <- as.integer(
          unlist(lapply(strsplit(rownames(avg_res), split = "=="), function(x) x[2]))
        )
        rownames(avg_res) <- NULL

        avg_res$ordascont <- (oac == "_results_ordascont.RDS")
        avg_res$mod_i     <- mod_i
        avg_res$ord_cls   <- cls

        main_df <- rbind(main_df, avg_res)
        miss_df <- rbind(miss_df, res_i_cls_miss)
      }
    }
  }

  list(main = main_df, miss = miss_df, skeleton = skeleton)
}


#' Summarise ML and DWLS performance for a given metric
#'
#' @param column        Name of the metric column (character)
#' @param data_to_plot  Output of extract_sim_results()
#' @return A long data.frame with columns: skeleton, metric, ord_cls_lab, num_timepts, ML, DWLS
table_estimators <- function(column, data_to_plot) {

  data_to_plot$main %>%
    mutate(ord_cls_lab = convert_ord_label(ord_cls)) %>%
    select(!!sym(column), mod_i, num_timepts, ord_cls_lab, ordascont) %>%
    pivot_wider(names_from   = ordascont,
                values_from  = !!sym(column),
                names_prefix = "est.") %>%
    group_by(ord_cls_lab, num_timepts) %>%
    summarise(DWLS = mean(est.FALSE, na.rm = TRUE),
              ML   = mean(est.TRUE,  na.rm = TRUE),
              .groups = "drop") %>%
    mutate(skeleton = data_to_plot$skeleton,
           metric   = column) %>%
    select(skeleton, metric, ord_cls_lab, num_timepts, ML, DWLS)

}


#' Render a booktabs LaTeX table for one metric
#'
#' Columns are grouped by ordinal level (3 / 5 / 7 / Inf), each showing
#' ML and DWLS side by side.  Rows are grouped by network skeleton.
#'
#' @param metric_name  One of the strings in `metrics`
#' @param all_tbl      Combined output of table_estimators() across datasets
#' @param digits       Decimal places to display
#' @param caption      LaTeX caption string
make_latex_table <- function(metric_name, all_tbl, digits = 3,
                             caption = NULL) {

  skeleton_labels <- c(
    bringmann_2017_dataset1 = "Bringmann (2016) 6-node",
    bringmann_2017_dataset2 = "Bringmann (2016) 10-node",
    scale_free_seeded       = "Scale-free"
  )

  ord_order <- c("3", "5", "7", "Inf")

  tbl <- all_tbl %>%
    filter(metric == metric_name) %>%
    mutate(
      ord_cls_lab = factor(ord_cls_lab, levels = ord_order),
      across(c(ML, DWLS), ~round(.x, digits))
    ) %>%
    pivot_longer(cols = c(ML, DWLS), names_to = "estimator", values_to = "value") %>%
    pivot_wider(
      names_from  = c(ord_cls_lab, estimator),
      values_from = value,
      names_sep   = "__"
    ) %>%
    arrange(skeleton, num_timepts)

  # Build ordered column names: 3__ML, 3__DWLS, 5__ML, 5__DWLS, ...
  # t() needed: as.vector(outer()) is column-major and would give all MLs then all DWLSs
  value_cols <- as.vector(t(outer(ord_order, c("ML", "DWLS"), paste, sep = "__")))
  tbl <- tbl %>% select(skeleton, num_timepts, all_of(value_cols))

  # Row grouping by skeleton (extract before renaming to avoid duplicate-name select)
  skeleton_col <- tbl$skeleton
  tbl_display  <- tbl %>%
    select(-skeleton) %>%
    mutate(num_timepts = as.integer(num_timepts))

  # Pretty column names (duplicates are fine once skeleton is dropped)
  colnames(tbl_display) <- c("Timepoints", rep(c("ML", "DWLS"), times = length(ord_order)))

  # Two header rows:
  #   outer: blank | "Number of ordinal categories" spanning all value cols
  #   inner: blank | 3 (2 cols) | 5 (2 cols) | 7 (2 cols) | Inf (2 cols)
  header_inner <- c(" " = 1,
                    setNames(rep(2, length(ord_order)), ord_order))
  header_outer <- c(" " = 1,
                    "Number of ordinal categories" = 2 * length(ord_order))

  if (is.null(caption)) {
    caption <- switch(
      metric_name,
      est_correct_max_node    = "P(Max node selected): mean across models by estimator, ordinal levels, and timepoints.",
      est_max_in_top20p_nodes = "P(Top 20\\% node selected): mean across models by estimator, ordinal levels, and timepoints.",
      gramian_sp_rank_corr    = "$\\rho_{\\text{true, estimated}}$: mean Spearman rank correlation between true and estimated gramian controllability."
    )
  }

  ktbl <- kbl(tbl_display,
              format   = "latex",
              booktabs = TRUE,
              digits   = digits,
              caption  = caption,
              escape   = FALSE) %>%
    kable_styling(latex_options = c("hold_position", "scale_down")) %>%
    add_header_above(header_inner, bold = TRUE) %>%
    add_header_above(header_outer, bold = TRUE)

  # Add skeleton group labels
  skeleton_levels <- unique(skeleton_col)
  for (skel in skeleton_levels) {
    rows <- which(skeleton_col == skel)
    ktbl <- ktbl %>%
      pack_rows(skeleton_labels[skel], min(rows), max(rows))
  }

  return(ktbl)

}


# ---- Run ------------------------------------------------------------------ #

if (!exists("bringmann_1_out")) {
  sim_date   <- "20250115_111042"
  sim_folder <- "/Users/bingcai/Desktop/UNC-CH/Projects/controlOrdTS-main/resources/simulations/May252026_RnR/"

  bringmann_1_out <- extract_sim_results(paste0(sim_folder, sim_date),
                                         skeleton = "bringmann_2017_dataset1")
  bringmann_2_out <- extract_sim_results(paste0(sim_folder, sim_date),
                                         skeleton = "bringmann_2017_dataset2")
  # scale_free_out  <- extract_sim_results(paste0(sim_folder, sim_date),
  #                                        skeleton = "scale_free_seeded")
}

metrics  <- c("est_correct_max_node", "est_max_in_top20p_nodes", "gramian_sp_rank_corr")
datasets <- list(bringmann_1_out, bringmann_2_out)

all_tables <- do.call(rbind, lapply(datasets, function(d) {
  do.call(rbind, lapply(metrics, function(m) table_estimators(m, d)))
}))

# Print one LaTeX table per metric
for (m in metrics) {
  cat("\n% ---- metric:", m, "----\n")
  print(make_latex_table(m, all_tables))
  cat("\n")
}
