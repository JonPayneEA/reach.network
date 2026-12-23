links <- function(from, to) {
  data.frame(osid = paste0("r", seq_along(from)), startnode = from, endnode = to)
}
edges <- function(graph) {
  e <- igraph::as_data_frame(graph, what = "edges")
  e[order(e$from, e$to), ]
}
quietly <- function(expr) suppressMessages(expr)

test_that("build_ngd_graph() makes one directed edge per link", {
  g <- quietly(build_ngd_graph(links(c("a", "b"), c("b", "c"))))
  expect_true(igraph::is_directed(g))
  expect_equal(igraph::ecount(g), 2)
  expect_equal(igraph::E(g)$reach_id, c("r1", "r2"))
})

test_that("build_ngd_graph() names the columns it lacks", {
  expect_error(build_ngd_graph(data.frame(osid = "r1", startnode = "a")), "endnode")
})

test_that("simplify_network() contracts a Y to its confluence, headwaters and outlet", {
  # a -> b -> c, d -> c, c -> e -> f: b and e are passed through.
  g <- quietly(build_ngd_graph(links(c("a", "b", "d", "c", "e"), c("b", "c", "c", "e", "f"))))
  e <- edges(quietly(simplify_network(g))$graph)
  expect_equal(e$from, c("a", "c", "d"))
  expect_equal(e$to, c("c", "f", "c"))
  expect_equal(e$n_reaches, c(2, 2, 1))
})

test_that("simplify_network() keeps a gauge's node", {
  g <- quietly(build_ngd_graph(links(c("a", "b", "c"), c("b", "c", "d"))))
  e <- edges(quietly(simplify_network(g, c(Weir = "b")))$graph)
  expect_equal(e$from, c("a", "b"))
  expect_equal(e$to, c("b", "d"))
})

test_that("simplify_network() ends when the network holds a loop", {
  # a -> b -> c -> d -> b, with an outlet c -> e. A loop that can be reached has a node with
  # three links, which is kept, so the walk downstream stops there.
  setTimeLimit(elapsed = 10, transient = TRUE)
  on.exit(setTimeLimit(elapsed = Inf))
  g <- quietly(build_ngd_graph(links(c("a", "b", "c", "d", "c"), c("b", "c", "d", "b", "e"))))
  e <- edges(quietly(simplify_network(g))$graph)
  expect_equal(e$from, c("a", "b", "c", "c"))
  expect_equal(e$to, c("b", "c", "b", "e"))
})
