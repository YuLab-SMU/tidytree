context("tidynetwork")

.make_explicit_net <- function(with_gamma = TRUE) {
    nodes <- tibble::tibble(
        node = 1:7,
        label = c("a", "b", "c", "d", "h", "i", "r"),
        isTip = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
        is_hybrid = c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)
    )
    edges <- tibble::tibble(
        from = c(7L, 7L, 5L, 5L, 6L, 6L, 6L),
        to = c(5L, 6L, 1L, 2L, 3L, 4L, 5L),
        edge_type = c("hybrid_major", "tree", "tree", "tree",
                      "tree", "tree", "hybrid_minor")
    )
    if (with_gamma) {
        edges$gamma <- c(0.8, NA, NA, NA, NA, NA, 0.2)
    }
    list(nodes = nodes, edges = edges)
}

test_that("tidynetwork constructs an explicit network", {
    x <- .make_explicit_net()
    net <- tidynetwork(x$nodes, x$edges)

    expect_s3_class(net, "tidynetwork")
    expect_equal(net$type, "explicit")
    expect_true(net$rooted)
    expect_true(net$directed)
    expect_equal(Ntip(net), 4)
    expect_equal(Nnode(net), 3)
    expect_equal(
        net$edges$edge_type,
        c("hybrid_major", "tree", "tree", "tree",
          "tree", "tree", "hybrid_minor")
    )
})

test_that("missing node/edge columns are derived", {
    x <- .make_explicit_net()
    net <- tidynetwork(x$nodes[, c("node", "label")],
                       x$edges[, c("from", "to", "gamma")])

    expect_equal(net$nodes$isTip,
                 c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
    expect_equal(net$nodes$is_hybrid,
                 c(FALSE, FALSE, FALSE, FALSE, TRUE, FALSE, FALSE))
    expect_equal(
        net$edges$edge_type,
        c("hybrid_major", "tree", "tree", "tree",
          "tree", "tree", "hybrid_minor")
    )
})

test_that("tidynetwork validates explicit networks", {
    x <- .make_explicit_net()

    bad_nodes <- x$nodes
    bad_nodes$node[2] <- 1L
    expect_error(tidynetwork(bad_nodes, x$edges), "unique")

    bad_edges <- x$edges
    bad_edges$to[3] <- 99L
    expect_error(tidynetwork(x$nodes, bad_edges), "unknown node")

    bad_edges <- x$edges
    bad_edges$from[3] <- bad_edges$to[3]
    expect_error(tidynetwork(x$nodes, bad_edges), "self-loop")

    bad_edges <- x$edges
    bad_edges$gamma[7] <- 0.3
    expect_error(tidynetwork(x$nodes, bad_edges), "sum to 1")

    bad_edges <- x$edges
    bad_edges$edge_type[1] <- "tree"
    expect_error(tidynetwork(x$nodes, bad_edges), "hybrid_major")
})

test_that("tidynetwork rejects cyclic explicit networks", {
    nodes <- tibble::tibble(node = 1:3)
    edges <- tibble::tibble(
        from = c(1L, 2L, 3L),
        to = c(2L, 3L, 2L),
        gamma = c(0.6, NA, 0.4),
        edge_type = c("hybrid_major", "tree", "hybrid_minor")
    )
    expect_error(tidynetwork(nodes, edges), "acyclic")
})

test_that("tidynetwork constructs a split network", {
    nodes <- tibble::tibble(node = 1:5,
                            label = c("a", "b", "c", "d", NA))
    edges <- tibble::tibble(
        from = c(5L, 5L, 5L, 5L),
        to = 1:4,
        length = c(1, 2, 3, 4),
        split_id = c(1L, 1L, 2L, 2L)
    )
    net <- tidynetwork(nodes, edges, type = "split",
                       splits = list(c(1L, 2L), c(3L, 4L)))

    expect_s3_class(net, "tidynetwork")
    expect_equal(net$type, "split")
    expect_false(net$rooted)
    expect_false(net$directed)
    expect_equal(Ntip(net), 4)
    expect_equal(net$edges$edge_type, rep("split", 4))
    expect_equal(net$splits, list(c(1L, 2L), c(3L, 4L)))
})

test_that("tidynetwork validates split networks", {
    nodes <- tibble::tibble(node = 1:5,
                            label = c("a", "b", "c", "d", NA))
    edges <- tibble::tibble(from = c(5L, 5L, 5L, 5L), to = 1:4,
                            length = 1)
    expect_error(tidynetwork(nodes, edges, type = "split",
                             rooted = TRUE),
                 "unrooted and undirected")
    expect_error(tidynetwork(nodes, edges, type = "split",
                             splits = list(c(1L, 9L))),
                 "non-tip node")
})
