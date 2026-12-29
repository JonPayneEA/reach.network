# ============================================================ #
# Tool:         test_plots
# Description:  The chart style: colours from reach.viz only, and charts that draw what they are given
# Flode Module: reach.network
# Author:       Jonathan Payne
# Created:      2026-12-28
# Tier:         3
# Inputs:       Small made-up data
# Outputs:      testthat expectations
# Dependencies: testthat, reach.viz
# ============================================================ #

test_that("no colour is written outside the style file", {
  folder <- testthat::test_path("..", "..", "R")
  skip_if_not(file.exists(file.path(folder, "style.R")), "the source is not here")
  files <- setdiff(list.files(folder, "[.]R$"), "style.R")
  code <- unlist(lapply(file.path(folder, files), readLines, encoding = "UTF-8"))
  found <- grep("#[0-9A-Fa-f]{6}\\b|[\"']gr[ea]y[0-9]*[\"']|steelblue|darkred|theme_(bw|minimal|void)",
                code, value = TRUE)
  expect_equal(found, character(0))
})

# a -> b -> c -> e -> f with d and g joining: gauges at b and e, and an outlet that is not the
# last node.
diagram <- function() {
  ends <- rbind(c("a", "b"), c("b", "c"), c("d", "c"), c("c", "e"), c("e", "f"), c("g", "e"))
  g <- build_ngd_graph(data.frame(osid = paste0("r", 1:6), startnode = ends[, 1],
                                  endnode = ends[, 2]))
  s <- simplify_network(g, c(G1 = "b", G2 = "e"))
  list(graph = s$graph, layout = hierarchical_layout(s$graph, s$node_meta))
}
quiet <- function(expr) suppressWarnings(suppressMessages(expr))
rain <- data.frame(gauge_id = c("R1", "R2"), gauge_name = c("Hill", "Farm"), gauge_type = "rain")
# G2 and R2 have no model.
models <- data.frame(gauge_id = c("G1", "G1", "R1"), model_name = c("PDM", "Routing", "PDM"))

test_that("the schematic draws gauges with and without a model", {
  d <- quiet(diagram())
  p <- plot_schematic(d$graph, d$layout, models, rain)
  labels <- unlist(lapply(seq_along(p$layers), function(i) ggplot2::layer_data(p, i)$label))
  expect_true(all(c("G1\nPDM \u00b7 Routing", "G2", "Hill\nPDM", "Farm") %in% labels))
})

test_that("rain gauge boxes do not touch", {
  d <- quiet(diagram())
  p <- plot_schematic(d$graph, d$layout, NULL, rain)
  boxes <- ggplot2::layer_data(p, 7)
  expect_equal(nrow(boxes), 2)
  expect_gt(boxes$ymin[1], boxes$ymax[2])
})

test_that("the interactive diagram draws wherever the outlet falls, with and without rain", {
  d <- quiet(diagram())
  outlet <- which(d$layout$type == "outlet")
  expect_lt(outlet, nrow(d$layout))
  nodes <- plot_interactive(d$graph, d$layout, models)$x$nodes
  expect_equal(which(nodes$borderWidth == 3), outlet)
  expect_equal(nrow(plot_interactive(d$graph, d$layout, models, rain)$x$nodes), nrow(nodes) + 2)
})

test_that("the map draws a gauge with no model", {
  at <- function(x, y) sf::st_point(c(4e5 + x, 3e5 + y))
  river <- sf::st_sf(id = 1, geometry = sf::st_sfc(
    sf::st_linestring(rbind(at(0, 0), at(900, 900))), crs = 27700))
  gauges <- sf::st_sf(gauge_id = c("G1", "G2", "R1"), gauge_name = c("Weir", "Lock", "Hill"),
                      gauge_type = c("flow", "stage", "rain"), snapped = c(TRUE, FALSE, FALSE),
                      geometry = sf::st_sfc(at(0, 0), at(900, 0), at(0, 900), crs = 27700))
  expect_warning(p <- plot_spatial(river, gauges, models), "unsnapped")
  expect_equal(ggplot2::layer_data(p, 3)$label, "Weir\nPDM \u00b7 Routing")
  expect_equal(ggplot2::layer_data(p, 5)$label, "Lock\n[unsnapped]")
})

test_that("fills are pale and solid", {
  # 14% of black and 86% of white is 219.3 of 255, which is DB.
  local_mocked_bindings(.type_colours = function() c(other = "#000000"))
  expect_equal(.type_fill("other"), "#DBDBDB")
})

line <- function(...) sf::st_linestring(matrix(c(...), ncol = 2, byrow = TRUE))
# Two headwaters meet at c, then c -> d -> o. Upper and Lower are both on the reach d -> o.
gauged <- function() {
  net <- sf::st_sf(
    osid = paste0("r", 1:4), startnode = c("h1", "h2", "c", "d"), endnode = c("c", "c", "d", "o"),
    geometry = sf::st_sfc(line(0, 1000, 500, 500), line(1000, 1000, 500, 500),
                          line(500, 500, 500, 250), line(500, 250, 500, 0), crs = 27700)
  )
  gauges <- sf::st_sf(
    gauge_id = c("G1", "G2", "G3"), gauge_name = c("Upper", "Lower", "Side"), gauge_type = "flow",
    geometry = sf::st_sfc(sf::st_point(c(500, 200)), sf::st_point(c(500, 50)),
                          sf::st_point(c(100, 900)), crs = 27700)
  )
  s <- simplify_network(build_ngd_graph(net), gauge_node_map(snap_gauges(gauges, net), net))
  list(graph = s$graph, layout = hierarchical_layout(s$graph, s$node_meta))
}

# Guard: Lower vanished, and no model name was drawn
test_that("gauges that share a reach are both named, each with its models", {
  d <- quiet(gauged())
  models <- data.frame(gauge_id = c("G1", "G2", "G2"), model_name = c("PDM", "ISIS", "KW"))
  p <- plot_schematic(d$graph, d$layout, models)
  labels <- unlist(lapply(seq_along(p$layers), function(i) ggplot2::layer_data(p, i)$label))
  expect_true(all(c("Upper\nPDM\nLower\nISIS \u00b7 KW", "Side") %in% labels))
  titles <- plot_interactive(d$graph, d$layout, models)$x$nodes$title
  expect_true(paste0("<b>Upper</b><br>Type: gauge<br>Models: PDM<br>",
                     "<b>Lower</b><br>Type: gauge<br>Models: ISIS \u00b7 KW") %in% titles)
})
