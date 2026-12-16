run_label_propagation <- function(graph,
                                  influential_nodes,
                                  membership,
                                  ego_included,
                                  max_iter,
                                  update_tolerance,
                                  mode) {
  n_nodes <- igraph::vcount(graph)
  inf_membership <- membership[influential_nodes]
  inf_opinions <- ifelse(inf_membership == min(membership), -1, 1)

  opinion_array <- numeric(n_nodes)
  opinion_array[influential_nodes] <- inf_opinions

  A <- igraph::as_adjacency_matrix(graph, sparse = TRUE)
  if (igraph::is_directed(graph)) {
    if (mode == "in") {
      A <- Matrix::t(A)
    } else if (mode == "all") {
      A <- A + Matrix::t(A)
      A[A > 1] <- 1
    }
    # mode == "out": A is used as is.
  }

  if (ego_included) {
    diag_A <- Matrix::diag(A)
    Matrix::diag(A) <- diag_A + 1
  } else {
    Matrix::diag(A) <- 0
  }
  row_sums <- Matrix::rowSums(A)
  zero_deg <- row_sums == 0
  row_sums[zero_deg] <- 1

  inv_D <- Matrix::Diagonal(x = 1 / row_sums)
  T_matrix <- inv_D %*% A
  if (any(zero_deg)) {
    zero_idx <- which(zero_deg)
    T_matrix[cbind(zero_idx, zero_idx)] <- 1
  }
  for (current_iter in 1:max_iter) {
    next_opinions <- as.numeric(T_matrix %*% opinion_array)
    next_opinions[influential_nodes] <- inf_opinions

    max_change <- max(abs(next_opinions - opinion_array))
    opinion_array <- next_opinions

    if (max_change < update_tolerance) {
      break
    }
  }

  if (current_iter == max_iter && max_change >= update_tolerance) {
    warning(sprintf(
      "Reached specified maximum number of iterations for propagation
      but total change is still bigger than tolerance.
      Last cycle's biggest opinion change is %f, tolerance is %f.",
      max_change, update_tolerance),
      call. = FALSE)
  }

  return(opinion_array)
}

calculate_dipole_moment <- function(graph, opinion_array) {
  v <- igraph::vcount(graph)
  # Nodes with opinion exactly 0 (e.g. not reachable from any influential
  # node) belong to neither pole: A+ = P(X > 0) and A- = P(X < 0).
  v_plus <- sum(opinion_array > 0)
  v_minus <- sum(opinion_array < 0)

  delta_A <- abs(v_plus - v_minus) / v

  gc_plus <- mean(opinion_array[opinion_array > 0])
  gc_minus <- mean(opinion_array[opinion_array < 0])

  d <- abs(gc_plus - gc_minus) / 2
  dipole <- (1 - delta_A) * d

  return(dipole)
}




#' Dipole Moment
#'
#' @description Calculates the dipole moment to quantify structural polarization in a network.
#'
#' @details
#' Influential nodes get fixed opinions of -1 and +1 according to their group,
#' all other nodes start at 0, and opinions are propagated until convergence.
#' Nodes whose opinion stays exactly 0 belong to neither pole, these nodes are
#' disconnected and cannot be influenced by the selected influential nodes.
#'
#' In the original model a node's new opinion is the mean of its neighbours'
#' opinions only, which corresponds to \code{ego_included = FALSE}. With
#' \code{ego_included = TRUE} the node's own opinion is also included; this
#' leads to the same converged opinions but avoids oscillation in some graphs.
#'
#' @param g An \code{igraph} graph object.
#' @param vattr Group memberships: either a character scalar naming a vertex
#'   attribute of \code{g}, or an atomic vector of length
#'   \code{igraph::vcount(g)} with exactly two distinct values.
#' @param ego_included Logical. If TRUE, a node's current opinion is considered while calculating opinion propagation.
#' @param update_tolerance Numeric. Convergence threshold between 0 and 1.
#' @param max_iter Integer. Maximum number of update cycles.
#' @param k_top Integer. Number of highest-degree nodes to select as influential.
#'   Must be at least the number of groups. If \code{NULL} (default), 10 nodes
#'   are selected. Cannot be combined with \code{influential_nodes}.
#' @param influential_nodes Nodes with fixed extreme opinions: a vertex sequence
#'   of \code{g} (see \code{igraph::V()}) or a vector of vertex indices.
#'   If supplied, nodes are not selected by degree, so \code{k_top} must be \code{NULL}.
#' @param balanced Logical. Ensure equal number of top-degree nodes from both communities.
#'   If \code{NULL} (default), \code{TRUE} is used. Ignored, with a warning, when
#'   \code{influential_nodes} is supplied.
#' @param mode Character or \code{NULL}. Used only for directed graphs: "in" makes each node
#'   average the opinions of nodes pointing to it, "out" of the nodes it points to, and
#'   "all" or \code{NULL} ignore edge direction. Ignored for undirected graphs.
#'
#' @return A numeric dipole moment score.
#' @references Morales, Alfredo Jose, et al. "Measuring political polarization: Twitter shows the two sides of Venezuela." (2015), Chaos 25.
#' @examples
#' dipole_moment(Classroom, "gender", k_top = 4)
#' @export
dipole_moment <- function(g,
                          vattr,
                          ego_included = TRUE,
                          update_tolerance = 1e-6,
                          max_iter = 10000,
                          k_top = NULL,
                          influential_nodes = NULL,
                          balanced = NULL,
                          mode = "in") {


  if (!igraph::is_igraph(g)) {
    stop(sprintf("'g' must be an igraph object, received %s instead.",
                 class(g)[1]), call. = FALSE)
  }
  graph <- g

  # A single string is an attribute name; a longer vector is taken as memberships.
  if (is.character(vattr) && length(vattr) == 1) {
    if (!vattr %in% igraph::vertex_attr_names(graph)) {
      stop(sprintf("'g' has no vertex attribute '%s'.", vattr), call. = FALSE)
    }
    membership <- igraph::vertex_attr(graph, vattr)
  } else {
    membership <- vattr
  }

  if (length(membership) != igraph::vcount(graph)) {
    stop(sprintf("Shape mismatch: %d memberships for %d vertices.",
                 length(membership), igraph::vcount(graph)), call. = FALSE)
  }

  if (anyNA(membership)) {
    # In R, comparisons with NA return NA instead of TRUE/FALSE, so missing
    # group memberships are not allowed.
    stop("Membership contains NA values; every vertex must belong to a group.",
         call. = FALSE)
  }

  # Turn the membership attribute to integers an order them with as.factor
  mem_factor <- as.factor(as.character(membership))
  uq_membership <- levels(mem_factor)
  membership <- as.integer(mem_factor)

  if (length(uq_membership) != 2) {
    # The original definition of the metric permits only two groups.
    stop(sprintf("Dipole moment can only be calculated with exactly two unique
                 membership values, given membership contains %d unique values.",
                 length(uq_membership)))
  }

  if (max_iter <= 0){
    # For label propagation the iteration number must be positive.
    stop("Expected a positive integer for max_iter.")
  }
  if (update_tolerance <= 0 || update_tolerance >= 1){
    # Update tolerance is the difference in opinions. The change must be lower
    # than tolerance for algorithm to keep working.
    stop("Expected a float in between 0 and 1 for 'update_tolerance'.")
  }
  if (!is.logical(ego_included) || length(ego_included) != 1 || is.na(ego_included)) {
    stop("'ego_included' must be a single TRUE or FALSE.", call. = FALSE)
  }

  if (!is.null(influential_nodes)) {
    # User can only pick one of them. Either you can supply the influential
    # nodes or you can use the vanilla approach and high degree nodes
    # will become the beginning of the spread.
    if (!is.null(k_top)) {
      stop("'influential_nodes' and 'k_top' are mutually exclusive arguments.")
    }
    if (isTRUE(balanced)) {
      warning("'balanced' is ignored when 'influential_nodes' is supplied.",
              call. = FALSE)
    }
  } else {
    # Defaults for selecting influential nodes by degree.
    if (is.null(k_top)) k_top <- 10
    if (is.null(balanced)) balanced <- TRUE
  }

  if (igraph::is_directed(graph)) {
    if (is.null(mode)) {
      mode <- "all"
    }
    if (!is.character(mode) || length(mode) != 1 || !(mode %in% c("in", "out", "all"))) {
      stop("For directed graphs, 'mode' must be one of 'in', 'out', 'all' or NULL.")
    }
  } else {
    mode <- "all"
  }

  # Opinions spread in the opposite direction of `mode`: with "in" a node
  # averages the opinions of the nodes pointing to it, so opinions flow along
  # out-edges. Influential nodes are therefore picked by the opposite degree.
  seed_mode <- switch(mode, "in" = "out", "out" = "in", "all")


  if (!is.null(k_top)) {
    if (k_top < length(uq_membership)) {
      stop(sprintf("Expected at least 1 influential node for each unique group.
                   Received %d influential nodes for %d groups.",
                   k_top, length(uq_membership)))
    }
    influential_nodes <- get_influential_nodes_top_k(graph,
                                                     membership,
                                                     mode = seed_mode,
                                                     k_top = k_top,
                                                     balanced = balanced)
  } else {
    influential_nodes <- validate_influential_nodes(graph, influential_nodes)
  }

  if (length(unique(membership[influential_nodes])) < 2) {
    # Without one influential node in each group one pole stays empty
    # and the dipole moment is undefined since the metric itself is not
    # defined.
    warning("All influential nodes belong to the same group, so one pole is empty; returning NA.",
            call. = FALSE)
    return(NA_real_)
  }

  opinion_array <- run_label_propagation(graph,
                                         influential_nodes,
                                         membership,
                                         ego_included,
                                         max_iter,
                                         update_tolerance,
                                         mode = mode)
  dipole <- calculate_dipole_moment(graph, opinion_array)

  return(dipole)
}
