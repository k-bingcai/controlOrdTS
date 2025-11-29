# ---- Continuous version with differencing ---- #

### Empirical example
rm(list=ls())
cat("\014")

# Seed
set.seed(1001)

# Libraries
library(dplyr)
library(tidyr)
library(tseries)
library(controlOrdTS)
library(Amelia)
library(ggplot2)
library(data.table)

warning("Data is differenced here")

# Read data (but we use only negative affect items)
sub_wright_data <- read.csv("extracted_data/NegAffect_Subset.csv")

# Remove Weekday and Weekend
sub_wright_data <- sub_wright_data %>%
  select(-c(Weekday, Weekend))

# Preprocess to fix the missing rows
uniq_ids            <- unique(sub_wright_data$ID)
uniq_ids            <- uniq_ids[!is.na(uniq_ids)]
id_data_cleaned_list <- vector("list", length(uniq_ids))
names(id_data_cleaned_list) <- uniq_ids
for (id in uniq_ids) {

  # Subset for one id and remove all NAs
  id_data_to_clean <- sub_wright_data %>%
    filter(ID == id) %>%
    filter(!is.na(Time))

  # Append missing times to bottom and rearrange
  id_time_values <- id_data_to_clean$Time
  min_time <- min(id_time_values)
  max_time <- max(id_time_values)
  stopifnot(min_time == 1)
  stopifnot(length(id_time_values) == length(unique(id_time_values)))
  all_times <- seq(min_time, max_time)
  missing_times <- all_times[!(all_times %in% id_time_values)]
  missing_rows  <- data.frame(ID = rep(id, length(missing_times)),
                              Time = missing_times,
                              Afraid = rep(NA, length(missing_times)),
                              Nervous = rep(NA, length(missing_times)),
                              Hostile = rep(NA, length(missing_times)),
                              Ashamed = rep(NA, length(missing_times)),
                              Upset = rep(NA, length(missing_times)))
  id_data_cleaned <- rbind(id_data_to_clean,
                           missing_rows) %>%
    arrange(Time)

  # Save to list
  id_data_cleaned_list[[as.character(id)]] <- id_data_cleaned

}

# Combine into big dataframe
sub_wright_data_cleaned <- do.call(rbind, id_data_cleaned_list)


# Function to check if data is staionary
check_person_stationary <- function(ts_df) {
  stopifnot(nrow(ts_df) > 0)
  all_stat <- TRUE
  for (c_i in 1:ncol(ts_df)) {
    # Disable warning about small p values
    suppressWarnings({
      adf_res <- tseries::adf.test(zoo::na.locf(ts_df[,c_i]),
                                   alternative = "stationary")
    })
    if (is.na(adf_res$p.value)) {
      all_stat <- NA
    } else {
      if (adf_res$p.value > 0.05) {
        all_stat <- FALSE
      }
    }
  }
  return(all_stat)
}

# Check stationarity and store only datasets with stationary TS
uniq_ids            <- unique(sub_wright_data_cleaned$ID)
uniq_ids            <- uniq_ids[!is.na(uniq_ids)]
vec_id_stat         <- NULL
list_stat_ts        <- vector("list", length(uniq_ids))
names(list_stat_ts) <- paste("ID=", uniq_ids, sep = "")
for (id in uniq_ids) {

  # Subest data
  id_ts <- sub_wright_data_cleaned %>%
    subset(ID == id) %>%
    select(Afraid, Nervous, Hostile, Ashamed, Upset)

  # I shouldn't store differenced data for imputation
  # Differencing
  # id_ts <- as.data.frame(apply(id_ts, 2, diff))

  # Afraid, Active, Alert, Nervous, Attentive,
  #      Determined, Hostile, Inspired, Ashamed, Upset)

  # Check stationarity
  num_timepts_nonNA <- sum(rowSums(!is.na(id_ts)) > 0)
  if (num_timepts_nonNA >= 30) {
    id_stat <- check_person_stationary(as.data.frame(apply(id_ts, 2, diff)))
  } else {
    id_stat <- NA
  }

  # Store in list
  if (!is.na(id_stat)) {
    if (id_stat) {
      list_stat_ts[[paste0("ID:",id)]] <- id_ts  # Store undifferenced data
    }
  }

  # Collate vector of stationary boolean
  vec_id_stat <- c(vec_id_stat, id_stat)

  # Print
  print(paste("ID:", id, "; Stationary:", id_stat))
}
list_stat_ts <- Filter(function(z) {!is.null(z)}, list_stat_ts)

# Filter out those with perfect collinearity
list_stat_ts <- Filter(function(x) {sum(abs(cor(x,
                                                use = "pairwise.complete.obs") - diag(ncol(x))) == 1) == 0},
                       list_stat_ts)

print("Number of Stationary IDs:")
print(length(list_stat_ts))


# --- Imputation with Amelia --- #
# Imputation function
impute_func <- function(df_to_impute) {

  # Add time variable
  df_to_impute$timevar <- 1:nrow(df_to_impute)

  # If no missing data
  if (!any(is.na(df_to_impute))) {
    return(list(imp1 = df_to_impute))
  }

  # Variables to impute
  emotion_vec <- c("Afraid", "Nervous", "Hostile", "Ashamed", "Upset")
  emotion_cols    <- which(colnames(df_to_impute) %in% emotion_vec)

  # Bounds on variables
  bds_all <- cbind(matrix(emotion_cols, ncol = 1),
                   matrix(rep(c(1,5), length(emotion_cols)), ncol = 2, byrow = TRUE))

  # Run imputations
  num_impute <- 10
  out_imp <- amelia(df_to_impute,
                    ts = "timevar", polytime = 3,
                    bounds = bds_all, max.resample = 100,
                    ords = emotion_vec,
                    m = num_impute,
                    parallel = "no") # , # "multicore",
                    # ncpus = 5)
  out_imp_noNAs <- Filter(function(z) {is.data.frame(z)}, out_imp$imputations)

  # Difference the imputed data
  differenced_imp <- lapply(out_imp_noNAs, function(z) as.data.frame(apply(z, 2, diff)))

  return(differenced_imp) # Remove NAs

}
imp_list_stat_ts <- lapply(list_stat_ts, impute_func)


# -------- To compute the metrics --------- #
# This function is hard-coded!
compute_metrics_one_person <- function(imputed_ts_list) {

  # Remove timevar
  ts_to_use <- lapply(imputed_ts_list, function(z) {subset(z, select = -c(timevar))})

  # Preprocess time series for both continuous and ordinal
  cont_ts <- lapply(ts_to_use, function(z) {z - sapply(z, mean)})
  # ord_ts  <- lapply(ts_to_use, function(z) {data.frame(lapply(z,
  #                                                             function(z) {
  #                                                               factor(z, levels = c(1,2,3,4,5), ordered = TRUE)
  #                                                             }))})

  # Rename the columns
  orig_colnames <- colnames(cont_ts[[1]])
  new_colnames  <- paste0("V", seq(1,5))
  for (list_i in 1:length(imputed_ts_list)) {
    colnames(cont_ts[[list_i]]) <- new_colnames
    # colnames(ord_ts[[list_i]]) <- new_colnames
  }

  # Compute sparse gvar and average the centrality measures
  gvar_out    <- lapply(cont_ts, function(z) { graphicalVAR::graphicalVAR(z, lambda_min_beta = 0.001) })
  central_out <- lapply(gvar_out, function(z) {
    deg   <- adj_m_to_centrality(t(z$beta[,-c(1)]), type = "degree")
    betw  <- adj_m_to_centrality(t(z$beta[,-c(1)]), type = "betweenness")
    close <- adj_m_to_centrality(t(z$beta[,-c(1)]), type = "closeness")
    return(list(degree = deg, betweenness = betw, closeness = close))
  })
  degree_only <- apply(do.call(rbind,
                               lapply(central_out, function(z) {z[["degree"]]})),
                       2, mean, na.rm = TRUE)
  betw_only <- apply(do.call(rbind,
                             lapply(central_out, function(z) {z[["betweenness"]]})),
                     2, mean, na.rm = TRUE)
  close_only <- apply(do.call(rbind,
                              lapply(central_out, function(z) {z[["closeness"]]})),
                      2, mean, na.rm = TRUE)

  # Put everything into dataframe
  degree_df <- data.frame(degree = degree_only)
  betw_df   <- data.frame(betweenness = betw_only)
  close_df  <- data.frame(closeness = close_only)
  stopifnot(identical(rownames(degree_df),rownames(betw_df)) &&
              identical(rownames(betw_df), rownames(close_df)))
  out_df <- cbind(data.frame(node = orig_colnames),
                  degree_df,
                  betw_df,
                  close_df)


  # ---- Here we compute gramian using Toeplitz method ---- #
  # Compute gramian values
  gram_func <- function(Phi) {
    diag(netcontrol::control_gramian(A = Phi,
                                     B = diag(dim(Phi)[1])))
  }
  toeplitz_cont <- lapply(cont_ts, function(z) { gram_func(fit_lavaan_VAR(input_ts = z)$VAR_est$Phi) })

  # # Handle warnings from ordinal
  # toeplitz_ord  <- lapply(ord_ts, function(z) {
  #   tryCatch({
  #     gram_func(fit_lavaan_VAR(input_ts = z, force_reorder = TRUE)$VAR_est$Phi)
  #   },
  #   warning = function(w) return(NA))
  # })
  # toeplitz_ord <- toeplitz_ord[!sapply(toeplitz_ord, function(x) all(is.na(x)))]
  cont_gram_mean <- apply(do.call(rbind, toeplitz_cont),
                          2, mean, na.rm = TRUE)
  # ord_gram_mean <- apply(do.call(rbind, toeplitz_ord),
  #                        2, mean, na.rm = TRUE)
  out_df <- cbind(out_df,
                  data.frame(cont_gram = cont_gram_mean))
  return(out_df)
}

# Use for loop to preserve names
id_list <- vector("list", length(imp_list_stat_ts))  # Remove debug here
for (id_i in 1:length(imp_list_stat_ts)) {           # Remove debug here

  id            <- names(imp_list_stat_ts[id_i])
  id_out_df     <- compute_metrics_one_person(imp_list_stat_ts[[id]])
  id_out_df$ID  <- id
  id_list[[id_i]] <- id_out_df

}
all_id_results <- do.call(rbind, id_list)

# Save results 
if (!dir.exists("results")) {
  dir.create("results", recursive = TRUE)
}
saveRDS(all_id_results, file = "results/all_id_results_contdiff.RDS")


# Log number of stationary
if (!dir.exists("logs")) {
  dir.create("logs", recursive = TRUE)
}
writeLines(
  paste("Number of Stationary IDs:", length(list_stat_ts)),
  "logs/01b_output.txt"
)

con <- file("logs/01b_output.txt", open = "a")
writeLines(c(
  paste0("---- Run at ", Sys.time(), " ----"),
  capture.output(sessionInfo()),
  ""
), con)
close(con)

# # --- Plot the results --- #
# # Plot distribution of max nodes by centrality / gramian
# max_node_indicator <- function(node_col, metric_cols, input_df) {
# 
#   # Extract node and metric df
#   node_df   <- input_df[,node_col,drop=FALSE]
#   metric_df <- input_df[,metric_cols]
# 
#   # Number of nodes
#   num_nodes <- nrow(node_df)
# 
#   # Loop through metrics
#   for (col_i in 1:ncol(metric_df)) {
# 
#     # Extract values and name
#     metric_i_vec <- metric_df[,col_i]
#     name_i <- names(metric_df)[col_i]
# 
#     # Check if there is no variability
#     if (length(unique(metric_i_vec)) == 1) {
#       metric_i_out <- rep(NA, num_nodes)
#     } else {
#       metric_i_max_indices <- which(metric_i_vec == max(metric_i_vec, na.rm = TRUE))
#       tmp_i_vec <- rep(0, num_nodes)
#       tmp_i_vec[metric_i_max_indices] <- 1
#       metric_i_out <- tmp_i_vec
#     }
# 
#     # Cbind to node df
#     tmp_i_df <- data.frame(placeholder = metric_i_out)
#     names(tmp_i_df)[names(tmp_i_df) == "placeholder"] <- name_i
#     node_df <- cbind(node_df, tmp_i_df)
#   }
# 
#   return(node_df)
# }
# # unique(all_id_results$ID)
# # test_df <- all_id_results %>% filter(ID == "ID:20")
# # max_node_indicator("node",
# #                    c("degree", "betweenness", "closeness", "cont_gram"),
# #                    test_df)
# # test_df
# 
# # Just loop; lazy to figure out dplyr syntax
# ids_to_loop     <- unique(all_id_results$ID)
# distribution_df <- vector("list", length(ids_to_loop))
# for (id_j in 1:length(ids_to_loop)) {
#   id_df_j <- all_id_results %>% filter(ID == ids_to_loop[id_j])
#   distribution_df[[id_j]] <- max_node_indicator("node",
#                                                 c("degree", "betweenness", "closeness", "cont_gram"),
#                                                 id_df_j)
# }
# distribution_df_summary <- do.call(rbind, distribution_df) %>%
#   group_by(node) %>%
#   summarise(
#     degree_max__prop = mean(degree, na.rm = TRUE),
#     betw_max__prop = mean(betweenness, na.rm = TRUE),
#     close_max__prop = mean(closeness, na.rm = TRUE),
#     cont_gram_max__prop = mean(cont_gram, na.rm = TRUE),
#     # ord_gram_max__prop = mean(ord_gram, na.rm = TRUE),
#     degree_max__n = sum(!is.na(degree)),
#     betw_max__n = sum(!is.na(betweenness)),
#     close_max__n = sum(!is.na(closeness)),
#     cont_gram_max__n = sum(!is.na(cont_gram)),
#     # ord_gram_max__n = sum(!is.na(ord_gram))
#   ) %>%
#   ungroup() %>%
#   pivot_longer(!node, names_to = c("centrality", "type"),
#                names_sep = "__") %>%
#   pivot_wider(names_from = "type", values_from = "value") %>%
#   mutate(se = sqrt(prop * (1 - prop) / n)) %>%
#   mutate(se_lower = pmax(prop - se, 0)) %>%
#   mutate(se_upper = pmin(prop + se, 1)) %>%
#   mutate(centrality = factor(centrality,
#                              levels = c("degree_max",
#                                         "betw_max",
#                                         "close_max",
#                                         "cont_gram_max")))
# 
# # Plot distribution
# ggplot(distribution_df_summary) +
#   geom_bar( aes(x=node, y=prop), stat="identity", fill="skyblue", alpha=0.8) +
#   geom_linerange( aes(x=node, ymin=se_lower, ymax=se_upper), colour="orange", alpha=0.6, size=1.3) +
#   theme_bw() +
#   facet_grid( ~ centrality,
#               labeller = as_labeller(c(`degree_max` = "Degree",
#                                        `betw_max` = "Betweenness",
#                                        `close_max` = "Closeness",
#                                        `cont_gram_max` = "Gramian (Continuous)"))) +
#   ggtitle("Distribution of Max Nodes") +
#   xlab("") +
#   ylab("Proportion of Max Nodes") +
#   theme(axis.text.x = element_text(angle = 45, vjust = 0.9, hjust=1)) +
#   ylim(c(0,1))
# 
