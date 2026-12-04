test_that("plot_throne_workflow() returns a ggplot for every step", {
  skip_if_not_installed("ggplot2")
  steps <- c("all", names(throne:::workflow_steps()))
  for (s in steps) {
    expect_s3_class(plot_throne_workflow(highlight = s), "ggplot")
  }
  expect_s3_class(
    plot_throne_workflow(highlight = c("match_data", "knot_p")), "ggplot"
  )
})

test_that("highlight selects the right nodes and edges", {
  skip_if_not_installed("ggplot2")
  ids <- throne:::workflow_nodes()$id
  expect_setequal(throne:::resolve_highlight("all", ids), ids)
  expect_setequal(throne:::resolve_highlight("knot_p", ids), "knot_p")
  expect_true(all(unlist(throne:::workflow_steps()) %in% ids))

  # every edge joins two existing nodes
  nodes <- throne:::workflow_nodes()
  edges <- throne:::workflow_edges(nodes)
  expect_true(all(c(edges$from, edges$to) %in% ids))
})

test_that("unknown highlight values give an informative error", {
  skip_if_not_installed("ggplot2")
  expect_error(plot_throne_workflow(highlight = "nope"), "Unknown `highlight`")
  expect_error(plot_throne_workflow(highlight = 1), "character vector")
})
