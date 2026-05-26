# --- Functions to extract per-node gramian and centrality data --- #
# These are parallel to the functions in extract_fitted_results.R but return
# per-node vectors rather than scalar summary metrics.
# Per-node data enables computing, for each node, the Spearman correlation
# between (true gramian, true centrality) and (est gramian, true centrality)
# across models, with 95% CIs from MC replications.
#
# Note: estimated centrality is not computed because the estimated Phi is dense
# (lavaan estimates all entries freely), making centrality meaningless without
# a sparse graph structure.


#' Extract per-node gramian and centrality data across MC iterations
#'
#' @param mc_fitted_list Outer list of MC iterations (same structure as in extract_mc_results)
#' @param true_Phi True VAR transition matrix
#' @param centrality_type One of "degree", "betweenness", "closeness"
#'
#' @export
extract_mc_pernode <- function(mc_fitted_list, true_Phi,
                               centrality_type = c("degree", "betweenness", "closeness")) {

    centrality_type <- match.arg(centrality_type)
    lapply(mc_fitted_list, collate_pernode_timelen,
           true_Phi        = true_Phi,
           centrality_type = centrality_type)
}


#' Collate per-node data across time lengths for one MC iteration
#'
collate_pernode_timelen <- function(fitted_list, true_Phi,
                                    centrality_type = c("degree", "betweenness", "closeness")) {

    centrality_type <- match.arg(centrality_type)

    # Extract results from each item in the list of timelengths
    list_of_results <- mapply(function(i, x) {
        # Extract results
        tmp             <- compute_pernode_data(x, true_Phi, centrality_type)
        if (is.null(tmp)) return(NULL)

        # Append time length to the output of each list
        tmp$num_timepts <- tail(strsplit(i, split = "==")[[1]], 1)
        tmp
    }, names(fitted_list), fitted_list, SIMPLIFY = FALSE)

    # Combine into data.frame
    # list_of_results
    return(do.call(rbind, list_of_results))

}


#' Extract per-node gramian and centrality for a single fit object
#'
#' Returns a data frame with one row per node containing:
#'   - true_gramian: diagonal of control gramian from true Phi
#'   - est_gramian:  diagonal of control gramian from estimated Phi
#'   - true_centrality: centrality of each node from the true sparse skeleton
#'
compute_pernode_data <- function(lav_fitobj, true_Phi,
                                 centrality_type = c("degree", "betweenness", "closeness")) {

    centrality_type <- match.arg(centrality_type)

    # Return NULL if no fit object provided
    if (is.null(lav_fitobj)) {
        return(NULL)
    }

    est_Phi <- lav_fitobj$VAR_est$Phi
    if (is.null(est_Phi) || !is.matrix(est_Phi)) return(NULL)
    n       <- dim(true_Phi)[1]

    # True gramian and centrality (both from true Phi; fixed per model)
    true_diag_gramian <- diag(netcontrol::control_gramian(A = true_Phi,
                                                          B = diag(n)))
    # Use t(true_Phi) to convert from VAR convention to adjacency matrix convention
    true_centrality   <- adj_m_to_centrality(input_adj_m = t(true_Phi),
                                             type        = centrality_type)

    # Estimated gramian (from estimated Phi; varies across MC reps)
    est_diag_gramian <- diag(netcontrol::control_gramian(A = est_Phi,
                                                         B = diag(n)))

    data.frame(node            = seq_len(n),
               true_gramian    = true_diag_gramian,
               est_gramian     = est_diag_gramian,
               true_centrality = as.numeric(true_centrality))
}
