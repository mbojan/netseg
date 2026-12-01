testthat::context("Testing Boundary Connectivity")


testthat::test_that("boundary_connectivity yields 0.15 for WhiteKinship data",{

  bc <- boundary_connectivity(WhiteKinship, "gender", relax = FALSE)
  testthat::expect_equal(bc, 0.15)
  # Manual calculation returns 0.15 for this network.
  # There are three boundary nodes (Brother's Daughter,
  # Brother's Son, Sister's Son) They have (0.6, 0.75, 0.6)
  # d_i / d_i + d_b ratio. Mean of this is 0.65, minus 0.5
  # would be equal to 0,15.

})

testthat::test_that("get_boundary_nodes returns correct boundary nodes in WhiteKinship data",{
  bnodes <- get_boundary_nodes(WhiteKinship,
                               igraph::vertex_attr(WhiteKinship,
                                                            "gender"))
  testthat::expect_equal(length(bnodes$name), 3)
  testthat::expect_equal(sum(bnodes$name == c("Brother's Daughter",
                                              "Brother's Son",
                                              "Sister's Son")), 3 )


  # The above equation means that there are exactly 3 boundary nodes
  # with the above names.

})

testthat::test_that("get_boundary_nodes returns correct nodes for directed graphs",{
  # mode definition out test first
  bnodes <- get_boundary_nodes(Classroom,
                               igraph::vertex_attr(Classroom, "gender"),
                               mode = "out")
  testthat::expect_equal(length(bnodes$name), 2)
  testthat::expect_equal(sum(bnodes$name == c(1006,1042)), 2)
  # mode definition in test
  bnodes <- get_boundary_nodes(Classroom,
                               igraph::vertex_attr(Classroom, "gender"),
                               mode = "in")
  testthat::expect_equal(length(bnodes$name), 2)
  testthat::expect_equal(sum(bnodes$name == c(1006,1042)), 2)
})

testthat::test_that("boundary_connectivity warns and returns the correct value for Classroom data", {
  # Since the graph is not weakly connected, it might result
  # with unexpected behaviour warnings should come up.
  expected_warning_message <- "Graph is not weakly connected, this might result in unexpected behaviour"

  testthat::expect_warning(
    boundary_connectivity_value <- boundary_connectivity(Classroom, "gender", mode = "out"),
    regexp = expected_warning_message,
    fixed  = TRUE
  )
  # Below is the manual value that we would expect when the
  # mode is out.
  testthat::expect_equal(boundary_connectivity_value, 0.25)
})






testthat::test_that("boundary_connectivity gives the same value for every membership format", {
  gender <- igraph::vertex_attr(WhiteKinship, "gender")
  testthat::expect_equal(boundary_connectivity(WhiteKinship, "gender"), 0.15)
  testthat::expect_equal(boundary_connectivity(WhiteKinship, gender), 0.15)
  testthat::expect_equal(boundary_connectivity(WhiteKinship, factor(gender)), 0.15)
  testthat::expect_equal(boundary_connectivity(WhiteKinship, as.integer(factor(gender))), 0.15)
})

testthat::test_that("boundary_connectivity rejects null models that do not match the graph", {
  testthat::expect_error(
    boundary_connectivity(WhiteKinship, "gender",
                          null_models = list(igraph::make_ring(3))),
    "same number of vertices"
  )
  testthat::expect_error(
    boundary_connectivity(WhiteKinship, "gender",
                          null_models = list(igraph::as_directed(WhiteKinship))),
    "same directedness"
  )
  # The graph as its own null model gives observed - expected = 0.
  testthat::expect_equal(
    boundary_connectivity(WhiteKinship, "gender", null_models = list(WhiteKinship)),
    0
  )
})

testthat::test_that("boundary_connectivity rejects NA memberships", {
  gender <- igraph::vertex_attr(WhiteKinship, "gender")
  gender[1] <- NA
  testthat::expect_error(
    boundary_connectivity(WhiteKinship, gender),
    "NA values"
  )
})

testthat::test_that("boundary_connectivity rejects invalid relax values", {
  testthat::expect_error(boundary_connectivity(WhiteKinship, "gender", relax = NA),
                         "single TRUE or FALSE")
  testthat::expect_error(boundary_connectivity(WhiteKinship, "gender", relax = c(TRUE, FALSE)),
                         "single TRUE or FALSE")
  testthat::expect_error(boundary_connectivity(WhiteKinship, "gender", relax = "yes"),
                         "single TRUE or FALSE")
})

test_that("self-loops do not create boundary nodes", {
  g <- igraph::make_graph(c(1, 2, 2, 2, 1, 3), directed = FALSE)
  igraph::V(g)$grp <- c(1, 2, 1)
  bnodes <- get_boundary_nodes_relaxed(g, igraph::V(g)$grp)
  expect_equal(as.integer(bnodes), 1L)
  # Node 1 is the only boundary node, with d_i = 1 and d_b = 1
  expect_equal(boundary_connectivity(g, "grp", relax = TRUE), 0)

  gd <- igraph::make_graph(c(1, 2, 2, 1, 2, 2, 1, 3), directed = TRUE)
  igraph::V(gd)$grp <- c(1, 2, 1)
  bnodes <- get_boundary_nodes_relaxed(gd, igraph::V(gd)$grp, mode = "out")
  expect_equal(as.integer(bnodes), 1L)
})

test_that("mode is validated once in boundary_connectivity()", {
  expect_error(boundary_connectivity(Classroom, "gender", mode = "bogus"))
  expect_error(boundary_connectivity(WhiteKinship, "gender", mode = "bogus"))
  # Directed graphs default to mode = "out"
  expect_equal(
    suppressWarnings(boundary_connectivity(Classroom, "gender")),
    suppressWarnings(boundary_connectivity(Classroom, "gender", mode = "out"))
  )
  # One warning for an undirected graph, however many null models there are
  w <- testthat::capture_warnings(
    boundary_connectivity(WhiteKinship, "gender", mode = "in",
                          null_models = list(WhiteKinship, WhiteKinship))
  )
  expect_equal(w, "'mode' is ignored for undirected graphs.")
  expect_no_warning(boundary_connectivity(WhiteKinship, "gender"))
})
