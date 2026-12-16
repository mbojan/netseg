# Expected values follow from the definition in Morales et al. (2015):
# dipole = (1 - delta_A) * d, with delta_A = |n_plus - n_minus| / n and
# d = |gc_plus - gc_minus| / 2.

# Analytic cases ---------------------------------------------------------------
# Each group is a star around its seed, and the seeds are linked by one edge.
# Every leaf converges to its own seed's opinion, so gc_plus = 1, gc_minus = -1
# and d = 1. The score then depends only on the group sizes through delta_A.

test_that("perfectly polarised, equal-sized groups give a dipole moment of 1", {
  star_graph <- igraph::make_graph(~ 1-2, 1-3, 1-4, 4-5, 4-6)
  group_membership <- c(1, 1, 1, 2, 2, 2)

  score <- dipole_moment(star_graph, group_membership, influential_nodes = c(1, 4))

  expect_equal(score, 1, tolerance = 1e-4)
})

test_that("unequal group sizes reduce the dipole moment through delta_A", {
  star_graph <- igraph::make_graph(~ 1-2, 1-3, 1-4, 1-5, 5-6)
  group_membership <- c(1, 1, 1, 1, 2, 2)
  # n_minus = 4, n_plus = 2: delta_A = 2 / 6, so dipole = (1 - 1/3) * 1 = 2/3

  score <- dipole_moment(star_graph, group_membership, influential_nodes = c(1, 5))

  expect_equal(score, 2 / 3, tolerance = 1e-4)
})


simulate_sbm_dipole <- function(p_in, p_out, nodes_per_group = 100) {
  pref_matrix <- matrix(c(p_in, p_out,
                          p_out, p_in),
                        nrow = 2, byrow = TRUE)
  sbm_graph <- igraph::sample_sbm(n = 2 * nodes_per_group,
                                  pref.matrix = pref_matrix,
                                  block.sizes = c(nodes_per_group, nodes_per_group),
                                  directed = TRUE)
  dipole_moment(g = sbm_graph,
                vattr = rep(1:2, each = nodes_per_group),
                ego_included = TRUE,
                k_top = 10,
                balanced = TRUE,
                mode = "in")
}

test_that("a segregated SBM scores higher than an unstructured SBM of equal density", {
  set.seed(3)
  n_sim <- 5
  segregated_scores <- replicate(n_sim, simulate_sbm_dipole(p_in = 0.08, p_out = 0.004))
  unstructured_scores <- replicate(n_sim, simulate_sbm_dipole(p_in = 0.042, p_out = 0.042))
  all_scores <- c(segregated_scores, unstructured_scores)

  expect_true(all(all_scores >= 0 & all_scores <= 1))
  expect_gt(mean(segregated_scores), mean(unstructured_scores))
})
