get_boundary_nodes_relaxed <- function(graph, membership, mode = NULL) {

  is_directed <- igraph::is_directed(graph) # Check the directionality
  edges <- igraph::ends(graph, igraph::E(graph), names = FALSE)
  # A self-loop is not a tie to a fellow group member, so it must not make
  # a node look connected to its own group.
  not_loop <- edges[, 1] != edges[, 2]
  edges <- edges[not_loop, , drop = FALSE]

  if (nrow(edges) == 0) {
    return(igraph::V(graph)[NULL])
    # In the final update the above code now returns an empty vertex sequence to keep
    # it consistent with the rest of the function. This is also consistent with the
    # upper level function call.
  }

  if (!is_directed) {
    if (!is.null(mode)) {
      # If mode is given but the network is undirected, raises warning
      warning("An undirected graph is given as an argument but a mode for directed
              definition of boundary is stated, mode will be ignored", call. = FALSE)

    }
    s <- edges[, 1] # source nodes
    t <- edges[, 2] # target nodes


    cross_mask <- membership[s] != membership[t] # different membership nodes.
    has_outside <- logical(igraph::vcount(graph)) # initiate for each node
    has_outside[c(s[cross_mask], t[cross_mask])] <- TRUE # these are the ones w out

    internal_mask <- membership[s] == membership[t] # These are internal nodes
    has_inside <- logical(igraph::vcount(graph))
    has_inside[c(s[internal_mask], t[internal_mask])] <- TRUE

    boundary_nodes <- which(has_outside & has_inside)



    return(igraph::V(graph)[as.integer(boundary_nodes)])


  } else {
    if (is.null(mode)) {
      stop("A directed graph is passed as an argument but 'mode' is NULL")
    }

    s <- edges[, 1]
    t <- edges[, 2]
    mask <- membership[s] != membership[t]
    mutual_mask <- igraph::which_mutual(graph)[not_loop]

    valid_inter_edges <- mutual_mask & mask
    # lets pull the candidates first.
    candidates <- unique(c(s[valid_inter_edges], t[valid_inter_edges]))

    same_group_mask <- membership[s] == membership[t]
    # apply the same version but according to the mode.
    if (mode == "out") {
      valid_inner_nodes <- unique(s[same_group_mask])
    } else if (mode == "in") {
      valid_inner_nodes <- unique(t[same_group_mask])
    } else {
      stop("'mode' can only be 'in' or 'out'.")
    }

    boundary_nodes <- intersect(candidates, valid_inner_nodes)

    return(igraph::V(graph)[as.integer(boundary_nodes)])
  }
}

get_boundary_nodes <- function(graph, membership, mode = NULL) {
  # This function is updated and it returns a vertex sequence now as suggested.
  is_directed <- igraph::is_directed(graph)
  edges <- igraph::ends(graph, igraph::E(graph), names = FALSE)
  # A self-loop is not a tie to a fellow group member, so it must not make
  # a node look connected to its own group.
  not_loop <- edges[, 1] != edges[, 2]
  edges <- edges[not_loop, , drop = FALSE]

  if (nrow(edges) == 0) {
    return(igraph::V(graph)[NULL])
    # In the final update the above code now returns an empty vertex sequence to keep
    # it consistent with the rest of the function.
  }

  if (!is_directed) {
    if (!is.null(mode)) {
      warning("An undirected graph is given as an argument but a mode for
              directed definition of boundary is stated, mode will be ignored",
              call. = FALSE)
    }
    s <- edges[, 1]
    t <- edges[, 2]

    mask <- membership[s] != membership[t]
    is_candidate <- logical(igraph::vcount(graph))
    is_candidate[c(s[mask], t[mask])] <- TRUE

    s_is_cand <- is_candidate[s]
    t_is_cand <- is_candidate[t]
    # everything is the same as the relaxed definition
    # but in this case, one of the nodes should be boundary
    # and the other one should be internal.
    # So we pull an xor operator, it returns TRUE only
    # two nodes are different type.
    boundary_edge_mask <- xor(s_is_cand, t_is_cand)

    s_bound <- s[boundary_edge_mask]
    t_bound <- t[boundary_edge_mask]
    s_cand_filtered <- s_is_cand[boundary_edge_mask]

    boundary_nodes <- ifelse(s_cand_filtered, s_bound, t_bound)

    return(igraph::V(graph)[as.integer(unique(boundary_nodes))])

  } else {
    if (is.null(mode)) {
      stop("A directed graph is passed as an argument but 'mode' is NULL")
    }
    s <- edges[, 1]
    t <- edges[, 2]
    diff_group_mask <- membership[s] != membership[t]
    mutual_mask <- igraph::which_mutual(graph)[not_loop]

    valid_inter_edges <- diff_group_mask & mutual_mask
    candidates <- unique(c(s[valid_inter_edges], t[valid_inter_edges]))

    is_candidate <- logical(igraph::vcount(graph))
    is_candidate[candidates] <- TRUE

    same_group_mask <- membership[s] == membership[t]
    s_same <- s[same_group_mask]
    t_same <- t[same_group_mask]

    s_is_cand <- is_candidate[s_same]
    t_is_cand <- is_candidate[t_same]

    if (mode == "out") {
      valid_condition <- s_is_cand & (!t_is_cand)
      valid_boundary_nodes <- s_same[valid_condition]
    } else if (mode == "in") {
      valid_condition <- t_is_cand & (!s_is_cand)
      valid_boundary_nodes <- t_same[valid_condition]
    } else {
      stop("'mode' can be either 'in' or 'out'")
    }

    return(igraph::V(graph)[as.integer(unique(valid_boundary_nodes))])
  }
}

count_bc_balance <- function(graph, boundary_nodes, membership, mode = NULL) {
  # This is the math definition of the metric. In this function we
  # just calculate the ratio.
  if (igraph::is_directed(graph) && !is.null(mode)) {
    neigh_list <- igraph::ego(graph, order = 1,
                              nodes = boundary_nodes,
                              mode = mode,
                              mindist = 1)
  } else {
    neigh_list <- igraph::ego(graph, order = 1,
                              nodes = boundary_nodes,
                              mindist = 1)
  }

  is_boundary <- logical(igraph::vcount(graph))
  is_boundary[boundary_nodes] <- TRUE
  bc_balance <- numeric(length(boundary_nodes))

    # for each node assign bc balance score

  for (i in seq_along(boundary_nodes)) {
    b_node <- boundary_nodes[i]
    neighbors <- as.numeric(neigh_list[[i]])

    if (length(neighbors) == 0) {
      # If is disconnected, this is a check, by definition
      # this should not be possible. But in directed
      # version this might be possible.
      di_count <- 0
      db_count <- 0

    } else {
      neighbor_is_bound <- is_boundary[neighbors]
      diff_community <- membership[b_node] != membership[neighbors]

      # basic counting.
      di_count <- sum(!neighbor_is_bound & !diff_community)
      # According to the original paper's definition at p.5 of the article.
      db_count <- sum(diff_community)

    }

    bc_balance[i] <- (di_count) / (di_count + db_count)
  }

  return(bc_balance)
}

process_null_graph_bc <- function(null_graph, membership, relax, mode = NULL) {
  #we are applying the same function again and again across the null models.
  if (relax) {
    boundary_nodes <- get_boundary_nodes_relaxed(null_graph, membership, mode = mode)
  } else {
    boundary_nodes <- get_boundary_nodes(null_graph, membership, mode = mode)
  }

  if (length(boundary_nodes) == 0) {
    return(NA_real_)
  }

  bc_balance_null <- count_bc_balance(null_graph, boundary_nodes, membership, mode = mode)
  return(mean(bc_balance_null, na.rm = TRUE))
}



#' Boundary Connectivity
#'
#' @description Calculates boundary connectivity for networks with an arbitrary
#' number of groups. Boundary connectivity captures the behaviour of boundary
#' nodes, i.e. nodes that interact with the other groups.
#' A node is a boundary node if and only if it has at least one edge to a node
#' in a different group and at least one edge to a member of its own group that
#' is not connected to any node belonging to another group.
#' The index is computed as the average, across boundary nodes, of the ratio of
#' within-group edges to total edges. An expected value under a null model is
#' then subtracted from this average.
#'
#' @details
#' When \code{relax} = TRUE the function uses the relaxed definition of a node is
#' considered on the boundary if it is connected to a group other than its own
#' and is also connected to at least one node from its own group, even if the
#' node it is connected to is also a boundary node.
#'
#' @param g An \code{igraph} graph object.
#' @param vattr Group memberships: either a character scalar naming a vertex
#'   attribute of \code{g}, or an atomic vector of length
#'   \code{igraph::vcount(g)}. Non-numeric values are coerced through a factor.
#' @param null_models A list of \code{igraph} graph objects for baseline comparison.
#' @param relax Logical. If TRUE, uses the relaxed definition of a boundary node.
#' @param mode Character. "out", "in", or NULL. Determines directionality requirement.
#'
#' @return A numeric Boundary Connectivity score, or NA if no boundary nodes exist.
#' @references Guerra, Pedro, et al. "A measure of polarization on social media networks based on community boundaries." (2013).
#' @examples
#' boundary_connectivity(WhiteKinship, "gender")
#' @export
boundary_connectivity <- function(g, vattr, null_models = NULL, relax = FALSE,
                                  mode = NULL) {
  if (!igraph::is_igraph(g)) {
    stop(
      sprintf("'g' must be an igraph object, received %s instead.",
              class(g)[1]),
      call. = FALSE
    )
  }

  if (!igraph::is_connected(g, mode = "weak")) {
    warning("Graph is not weakly connected, this might result in unexpected behaviour", call. = FALSE)
  }

  # A single string is an attribute name; a longer character vector is
  # taken as memberships.
  if (is.character(vattr) && length(vattr) == 1) {
    if (!vattr %in% igraph::vertex_attr_names(g)) {
      stop(sprintf("'g' has no vertex attribute '%s'.", vattr), call. = FALSE)
    }
    membership <- igraph::vertex_attr(g, vattr)
  } else {
    membership <- vattr
  }

  if (!is.null(null_models)) {
    if (!all(sapply(null_models, inherits, "igraph"))) {
      stop("Null models can only contain igraph objects.")
    }
    # Membership values are carried across graphs. It is fundamental that
    # they have the same number of nodes and mode. This is a costly check
    # if the supplied list is long, but it is better to implement a guardrail
    # here to avoid confusion for the end-user ahead.

    if (any(sapply(null_models, igraph::vcount) != igraph::vcount(g))) {
      stop("All null models must have the same number of vertices as the graph.")
    }
    if (any(sapply(null_models, igraph::is_directed) != igraph::is_directed(g))) {
      stop("All null models must have the same directedness as the graph.")
    }
  }

  if (length(membership) != igraph::vcount(g)) {
    # If membership list does not match the number of vertices.
    stop(sprintf("Shape mismatch: %d memberships for %d vertices.", length(membership), igraph::vcount(g)))
  }

  if (anyNA(membership)) {
    # In R, comparisons with NA return NA instead of TRUE/FALSE, which would
    # silently drop these vertices from the boundary calculation.
    stop("Membership contains NA values; every vertex must belong to a group.")
  }

  if (!is.numeric(membership)) {
    # If membership is given as non numeric, forcing it to string, factor for
    # transforming them ordered numbers and as integer to make them numbers
    membership <- as.integer(as.factor(as.character(membership)))
  }

  if (!is.logical(relax) || length(relax) != 1L || is.na(relax)) {
    # NA is also of logical type in R, and a vector of logicals would break
    # if (relax), so relax must be exactly one TRUE or FALSE.
    stop("'relax' must be a single TRUE or FALSE.")
  }
  # below we get the boundary nodes according to definition.
  if (relax) {
    boundary_nodes <- get_boundary_nodes_relaxed(g, membership, mode = mode)
  } else {
    boundary_nodes <- get_boundary_nodes(g, membership, mode = mode)
  }
  #If there are no boundary nodes, internal function returns zero.
  #Since the metric is not defined, returning NA_real_ is appropriate.
  if (length(boundary_nodes) == 0) {
    warning("There are no boundary nodes in the graph, returning NA.", call. = FALSE)
    return(NA_real_)
  }
  if (is.null(null_models)) {
    bc_balance <- count_bc_balance(g, boundary_nodes, membership = membership, mode = mode)
    return(mean(bc_balance, na.rm = TRUE) - 0.5)

  } else {
    bc_balance <- count_bc_balance(g, boundary_nodes, membership = membership, mode = mode)
    bc_score <- mean(bc_balance, na.rm = TRUE)
    # If null models are given, we are calculating the expected value
    # from the counts.
    expected_ratio <- sapply(null_models, function(nm) {
      process_null_graph_bc(nm, membership, relax, mode)
    })

    if (any(is.na(expected_ratio))) {
      warning("At least one null-model does not contain boundary nodes.", call. = FALSE)
    }

    expected_ratio_mean <- mean(expected_ratio, na.rm = TRUE)

    if (is.na(expected_ratio_mean)) {
      stop("None of the null-models contain boundary nodes.")
    } else {
      return(bc_score - expected_ratio_mean)
    }
  }
}


