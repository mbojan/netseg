get_influential_nodes_top_k <- function(graph,
                                        membership,
                                        mode = "out",
                                        k_top = 10,
                                        balanced = FALSE) {
  if (length(membership) != igraph::vcount(graph)) {
    stop(sprintf("Number of nodes in the graph does not match the
                 number of memberships given."))
  }
  degs <- igraph::degree(graph, mode = ifelse(is.null(mode), "all", mode))

  if (k_top >= length(degs)) {
    stop(sprintf("Number of influential nodes required (%d) is more
                 than the total number of nodes in the graph (%d)",
                 k_top, length(degs)))
  } else if (k_top >= length(degs) / 4) {

    warning("Number of influential nodes is bigger than a quarter
            of the nodes in the graph. This might cause overestimation of
            the polarization.", call. = FALSE)
  }

  if (!balanced) {

    idx <- order(degs, decreasing = TRUE)[1:k_top]
    if (length(unique(membership[idx])) < length(unique(membership))) {
      # Without an influential node in every group, one pole gets no
      # opinions and the dipole moment cannot be computed.
      warning("All influential nodes belong to the same group. Consider using
              'balanced' = TRUE or supplying 'influential_nodes'.", call. = FALSE)
    }
    return(idx)
  } else {
    uq_memberships <- unique(membership)
    n_uq_memberships <- length(uq_memberships)
    balanced_inf_nodes <- integer(0)

    k_per_community <- k_top %/% n_uq_memberships


    for (mem in uq_memberships) {
      sub_mem_mask <- membership == mem
      sub_indices <- which(sub_mem_mask)
      sub_degrees <- degs[sub_indices]

      if (length(sub_degrees) < k_per_community) {
        stop(sprintf("Some of the groups do not have enough nodes to have
                        %d per group influential nodes. Try decreasing the
                        number of influential nodes.",
                        k_per_community))
      }

      take_k <- min(k_per_community, length(sub_degrees))
      idx <- order(sub_degrees, decreasing = TRUE)[1:take_k]
      balanced_inf_nodes <- c(balanced_inf_nodes, sub_indices[idx])
    }
    return(balanced_inf_nodes)
  }
}
