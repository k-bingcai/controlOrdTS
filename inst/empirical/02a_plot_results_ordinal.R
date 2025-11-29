library(ggplot2)
library(dplyr)
library(tidyr)

# Read in results 
all_id_results <- readRDS("results/all_id_results_ordinal.RDS")

if (!dir.exists("plots")) {
  dir.create("plots", recursive = TRUE)
}

# --- Plot the results --- #
# Plot distribution of max nodes by centrality / gramian
max_node_indicator <- function(node_col, metric_cols, input_df) {
  
  # Extract node and metric df
  node_df   <- input_df[,node_col,drop=FALSE]
  metric_df <- input_df[,metric_cols]
  
  # Number of nodes
  num_nodes <- nrow(node_df)
  
  # Loop through metrics
  for (col_i in 1:ncol(metric_df)) {
    
    # Extract values and name
    metric_i_vec <- metric_df[,col_i]
    name_i <- names(metric_df)[col_i]
    
    # Check if there is no variability
    if (length(unique(metric_i_vec)) == 1) {
      metric_i_out <- rep(NA, num_nodes)
    } else {
      metric_i_max_indices <- which(metric_i_vec == max(metric_i_vec, na.rm = TRUE))
      tmp_i_vec <- rep(0, num_nodes)
      tmp_i_vec[metric_i_max_indices] <- 1
      metric_i_out <- tmp_i_vec
    }
    
    # Cbind to node df
    tmp_i_df <- data.frame(placeholder = metric_i_out)
    names(tmp_i_df)[names(tmp_i_df) == "placeholder"] <- name_i
    node_df <- cbind(node_df, tmp_i_df)
  }
  
  return(node_df)
}
# unique(all_id_results$ID)
# test_df <- all_id_results %>% filter(ID == "ID:20")
# max_node_indicator("node",
#                    c("degree", "betweenness", "closeness", "cont_gram"),
#                    test_df)
# test_df

# Just loop; lazy to figure out dplyr syntax
ids_to_loop     <- unique(all_id_results$ID)
distribution_df <- vector("list", length(ids_to_loop))
for (id_j in 1:length(ids_to_loop)) {
  id_df_j <- all_id_results %>% filter(ID == ids_to_loop[id_j])
  distribution_df[[id_j]] <- max_node_indicator("node",
                                                c("degree", "betweenness", "closeness", "cont_gram", "ord_gram"),
                                                id_df_j)
}
distribution_df_summary <- do.call(rbind, distribution_df) %>%
  group_by(node) %>%
  summarise(
    degree_max__prop = mean(degree, na.rm = TRUE),
    betw_max__prop = mean(betweenness, na.rm = TRUE),
    close_max__prop = mean(closeness, na.rm = TRUE),
    cont_gram_max__prop = mean(cont_gram, na.rm = TRUE),
    ord_gram_max__prop = mean(ord_gram, na.rm = TRUE),
    degree_max__n = sum(!is.na(degree)),
    betw_max__n = sum(!is.na(betweenness)),
    close_max__n = sum(!is.na(closeness)),
    cont_gram_max__n = sum(!is.na(cont_gram)),
    ord_gram_max__n = sum(!is.na(ord_gram))
  ) %>%
  ungroup() %>%
  pivot_longer(!node, names_to = c("centrality", "type"),
               names_sep = "__") %>%
  pivot_wider(names_from = "type", values_from = "value") %>%
  mutate(se = sqrt(prop * (1 - prop) / n)) %>%
  mutate(se_lower = pmax(prop - se, 0)) %>%
  mutate(se_upper = pmin(prop + se, 1)) %>%
  mutate(centrality = factor(centrality,
                             levels = c("degree_max",
                                        "betw_max",
                                        "close_max",
                                        "cont_gram_max",
                                        "ord_gram_max")))

# Plot distribution
dist_plot <- ggplot(distribution_df_summary) +
  geom_bar( aes(x=node, y=prop), stat="identity", fill="skyblue", alpha=0.8) +
  geom_linerange( aes(x=node, ymin=se_lower, ymax=se_upper), colour="orange", alpha=0.6, size=1.3) +
  theme_bw() +
  facet_grid( ~ centrality,
              labeller = as_labeller(c(`degree_max` = "Degree",
                                       `betw_max` = "Betweenness",
                                       `close_max` = "Closeness",
                                       `cont_gram_max` = "Gramian (Continuous)",
                                       `ord_gram_max` = "Gramian (Ordinal)"))) +
  ggtitle("Distribution of Max Nodes") +
  xlab("") +
  ylab("Proportion of Max Nodes") +
  theme(axis.text.x = element_text(angle = 45, vjust = 0.9, hjust=1)) +
  ylim(c(0,1))

# Save plot
ggsave("plots/distr_maxnodes_raw.pdf", dist_plot,
       width = 9.67, height = 3.82, units = "in")

# Plot agreement
# test_df <- all_id_results %>% filter(ID == "ID:86")
check_maxnode_agree <- function(centrality_col, gram_col, input_df) {
  
  # Values to compare
  input_df        <- as.data.frame(input_df)
  cent_vals       <- input_df[,centrality_col]
  gram_vals       <- input_df[,gram_col]
  
  # print(cent_vals)
  # print(gram_vals)
  
  # --- Edge cases --- #
  # Set value to NA if no variability in centrality
  if (length(unique(cent_vals)) == 1) {
    # print(cent_vals)
    return(NA)
  }
  
  # Maximum gramian
  max_gram_index  <- which(gram_vals == max(gram_vals, na.rm = TRUE))
  stopifnot(length(max_gram_index) == 1)
  
  # Maximum centrality
  max_cent_index  <- which(cent_vals == max(cent_vals, na.rm = TRUE))
  
  return(any(max_cent_index %in% max_gram_index))
}
cont_agreement_df <- all_id_results %>%
  group_by(ID) %>%
  summarise(
    degree_agree = check_maxnode_agree("degree", "cont_gram", pick(everything())),
    betw_agree = check_maxnode_agree("betweenness", "cont_gram", pick(everything())),
    close_agree = check_maxnode_agree("closeness", "cont_gram", pick(everything()))
  ) %>%
  ungroup() %>%
  summarise(
    degree_agree__prop = mean(degree_agree, na.rm = TRUE),
    betw_agree__prop = mean(betw_agree, na.rm = TRUE),
    close_agree__prop = mean(close_agree, na.rm = TRUE),
    degree_agree__n = sum(!is.na(degree_agree)),
    betw_agree__n = sum(!is.na(betw_agree)),
    close_agree__n = sum(!is.na(close_agree))
  ) %>%
  pivot_longer(everything(), values_to = "value", names_to = c("centrality", "metric"), names_sep = "__") %>%
  pivot_wider(names_from = "metric", values_from = "value") %>%
  mutate(se = sqrt(prop * (1 - prop) / n))
ord_agreement_df <- all_id_results %>%
  group_by(ID) %>%
  summarise(
    degree_agree = check_maxnode_agree("degree", "ord_gram", pick(everything())),
    betw_agree = check_maxnode_agree("betweenness", "ord_gram", pick(everything())),
    close_agree = check_maxnode_agree("closeness", "ord_gram", pick(everything()))
  ) %>%
  ungroup() %>%
  summarise(
    degree_agree__prop = mean(degree_agree, na.rm = TRUE),
    betw_agree__prop = mean(betw_agree, na.rm = TRUE),
    close_agree__prop = mean(close_agree, na.rm = TRUE),
    degree_agree__n = sum(!is.na(degree_agree)),
    betw_agree__n = sum(!is.na(betw_agree)),
    close_agree__n = sum(!is.na(close_agree))
  ) %>%
  pivot_longer(everything(), values_to = "value", names_to = c("centrality", "metric"), names_sep = "__") %>%
  pivot_wider(names_from = "metric", values_from = "value") %>%
  mutate(se = sqrt(prop * (1 - prop) / n))

# Combine both dfs
cont_agreement_df$cont_type <- "Continuous"
ord_agreement_df$cont_type <- "Ordinal"
both_agreement_df <- rbind(cont_agreement_df, ord_agreement_df)

# Create plot
agree_plot <- ggplot(both_agreement_df) +
  geom_bar( aes(x=centrality, y=prop), stat="identity", fill="skyblue", alpha=0.8) +
  geom_linerange( aes(x=centrality, ymin=prop-se, ymax=prop+se), colour="orange", alpha=0.6, size=1.3) +
  theme_bw() +
  ggtitle("Agreement Between Centrality and Gramian") +
  xlab("Centrality") +
  ylab("Proportion Agreement for Maximal Node") +
  scale_x_discrete(limits = c("degree_agree", "betw_agree", "close_agree"),
                   labels = c("betw_agree" = "Betweenness",
                              "close_agree" = "Closeness",
                              "degree_agree"= "Degree")) +
  facet_wrap( ~ cont_type ) +
  ylim(c(0,1))
# agree_plot

ggsave("plots/agreement_gram_raw.pdf", agree_plot,
       width = 5.67, height = 3.82, units = "in")


# Log number of stationary
if (!dir.exists("logs")) {
  dir.create("logs", recursive = TRUE)
}

con <- file("logs/02a_output.txt", open = "a")
writeLines(c(
  paste0("---- Run at ", Sys.time(), " ----"),
  capture.output(sessionInfo()),
  ""
), con)
close(con)