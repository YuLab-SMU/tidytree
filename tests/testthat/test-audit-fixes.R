context("audit fixes")

## A. grouping / annotation namespace collisions -----------------------------

test_that("grouping vs annotation collisions resolve consistently across verbs", {
    set.seed(1)
    tr <- ape::rtree(8)
    tb <- as_tibble(tr)
    tb$group <- paste0("user", seq_len(nrow(tb)))
    td <- groupClade(as.treedata(tb), c(CladeA = 11, CladeB = 13))
    td <- suppressMessages(td)

    view <- as_tibble(td)
    expect_false(any(c("group.x", "group.y") %in% colnames(view)))
    expect_true("group" %in% colnames(view))
    expect_true(is.factor(view$group))

    expect_equal(as.character(pull(td, group))[1:3],
                 c("user1", "user2", "user3"))
    filtered <- expect_error(filter(td, group == "user1"), NA)
    expect_equal(get.data(filtered)$group, "user1")
    selected <- expect_error(select(td, node, group), NA)
    expect_equal(selected$group[1:3], c("user1", "user2", "user3"))

    tdm <- mutate(td, score = 1)
    expect_true("group" %in% colnames(get.data(tdm)))
    expect_false("group.x" %in% colnames(get.data(tdm)))
    expect_false("group.y" %in% colnames(get.data(tdm)))
    expect_equal(get.data(tdm)$group[1:3], c("user1", "user2", "user3"))
})

test_that("collision with columns in both @data and @extraInfo hides .x/.y in the view", {
    tr <- ape::read.tree(text = "(((A:1,B:1):1,(C:1,D:1):1):1,(E:1,F:1):1);")
    td <- treedata(
        phylo = tr,
        data = tibble::tibble(node = 1:11, group = paste0("d", 1:11), score = 1:11),
        extraInfo = tibble::tibble(node = 1:11, group = paste0("e", 1:11), note = paste0("n", 1:11))
    )
    td2 <- groupClade(td, 9)   # node 9 is internal in this tree
    cols <- colnames(as_tibble(td2))
    expect_false(any(c("group.x", "group.y") %in% cols))
    expect_true("group" %in% cols)
    expect_equal(as_tibble(td2)$group, as_tibble(td2)$group)

    tdm <- suppressMessages(mutate(td2, score = score + 10))
    expect_true(all(c("group.x", "group.y") %in% colnames(get.data(tdm))))
    expect_equal(nrow(get.data(tdm)), nrow(as_tibble(tdm@phylo)))
})

test_that("scalar @phylo attributes do not shadow same-named annotation columns", {
    tr <- ape::read.tree(text = "(((A:1,B:1):1,(C:1,D:1):1):1,(E:1,F:1):1);")
    tb <- as_tibble(tr)
    tb$score <- seq_len(nrow(tb)) * 10
    td <- as.treedata(tb)
    attr(td@phylo, "score") <- 1

    expect_silent(view <- as_tibble(td))
    expect_true("score" %in% colnames(view))
    expect_equal(view$score, tb$score)
})

test_that("reserved structural attribute names are rejected as group_name", {
    tr <- ape::rtree(6)
    expect_error(groupClade(tr, 8, group_name = "order"), "reserved")
    expect_error(groupClade(treedata(phylo = tr), 8, group_name = "order"), "reserved")
    expect_error(groupOTU(tr, 1, group_name = "order"), "reserved")
    expect_equal(attr(tr, "order"), "cladewise")
    expect_error(ape::reorder.phylo(tr), NA)
})

## B. conversion and tree rebuilding ------------------------------------------

test_that("root.edge survives as_tibble -> as.phylo round trip", {
    tr <- ape::rtree(4)
    tr$root.edge <- 7
    tb <- as_tibble(tr)
    expect_equal(tb$branch.length[tb$parent == tb$node], 7)
    back <- as.phylo(tb)
    expect_equal(back$root.edge, 7)
})

test_that("root.treedata works and drop.tip.treedata preserves grouping", {
    tr <- ape::rtree(6)
    td <- treedata(phylo = tr)
    rooted <- root(td, outgroup = td@phylo$tip.label[1])
    expect_s4_class(rooted, "treedata")
    expect_equal(Ntip(rooted), Ntip(tr))

    grp <- groupOTU(tr, list(g1 = tr$tip.label[1:2]))
    td_g <- treedata(phylo = grp)
    dropped <- drop.tip(td_g, tr$tip.label[1])
    expect_false(is.null(attr(dropped@phylo, "group")))
    expect_equal(length(attr(dropped@phylo, "group")),
                 ape::Nnode(dropped@phylo, internal.only = FALSE))
})

test_that("parent annotation column does not create ghost rows in as_tibble", {
    tr <- ape::read.tree(text = "(((t1:1,t2:1):2,t3:3):4,(t4:1,t5:1):2);")
    td <- treedata(
        phylo = tr,
        data = tibble::tibble(node = 1:7, parent = c(6, 6, 7, 7, NA, NA, NA),
                              info = c("a", "b", "c", "d", NA, NA, NA))
    )
    view <- as_tibble(td)
    expect_equal(nrow(view), nrow(as_tibble(tr)))
    expect_true("parent.anno" %in% colnames(view))
    expect_true(tidytree:::valid.tbl_tree2(view))
})

## C. traversal / relationships on sparse and filtered trees -----------------

.make_filtered_tbl <- function() {
    nwk <- paste0("(((((((A:4,B:4):6,C:5):8,D:6):3,E:21):10,",
                  "((F:4,G:12):14,H:8):13):13,((I:5,J:2):30,",
                  "(K:11,L:11):2):17):4,M:56);")
    tb <- as_tibble(ape::read.tree(text = nwk))
    tb[tb$node %in% c(6L, 7L, 8L, 21L, 22L), ]
}

test_that("offspring matches offspring_bulk on filtered tbl_tree", {
    tb_sub <- .make_filtered_tbl()
    expect_setequal(offspring(tb_sub, 21L)$node,
                    offspring_bulk(tb_sub, nodes = 21L)[["21"]])
    expect_setequal(offspring(tb_sub, 21L, self_include = TRUE)$node,
                    c(21L, 8L, 22L, 6L, 7L))
    tips <- offspring(tb_sub, 21L, tiponly = TRUE, self_include = TRUE)
    expect_setequal(tips$node, c(6L, 7L, 8L))
    expect_false(anyNA(tips$node))
})

test_that("offspring multi-node tiponly+self_include uses topology not leaf count", {
    df <- data.frame(parent = c(1L, 1L, 2L, 2L),
                     node = c(1L, 2L, 200L, 300L),
                     label = c("root", "A", "t1", "t2"))
    tb <- as_tibble(df)
    class(tb) <- c("tbl_tree", class(tb))
    r <- offspring(tb, c(1L, 2L), tiponly = TRUE, self_include = TRUE)
    expect_equal(r[["1"]]$node, c(200L, 300L))
    expect_equal(r[["2"]]$node, c(200L, 300L))

    tb_sp <- as_tibble(data.frame(
        parent = c(5L, 5L, 5L, 100L, 100L, 200L, 200L),
        node = c(5L, 100L, 200L, 102L, 103L, 201L, 202L),
        label = c("root", "A", "B", "y", "z", "p", "q")))
    class(tb_sp) <- c("tbl_tree", class(tb_sp))
    expect_equal(offspring(tb_sp, c(102L, 103L), tiponly = TRUE,
                           self_include = TRUE)[["102"]]$node, 102L)
})

test_that("ancestor and MRCA work on filtered tbl_tree", {
    tb_sub <- .make_filtered_tbl()
    expect_error(ancestor(tb_sub, 6L), NA)
    expect_setequal(ancestor(tb_sub, 6L)$node, c(22L, 21L))
    expect_equal(MRCA(tb_sub, 6L, 7L)$node, 22L)
})

test_that("ancestor ordering is consistent across classes and row order", {
    set.seed(3)
    tr <- ape::rtree(10)
    tb <- as_tibble(tr)
    expect_equal(ancestor(tb, 4L)$node, ancestor(tr, 4L))
    expect_equal(ancestor(tb, 4L)$node, ancestor(treedata(phylo = tr), 4L))
    expect_equal(ancestor(tb[rev(seq_len(nrow(tb))), ], 4L)$node,
                 ancestor(tb, 4L)$node)
})

test_that("MRCA and ancestor accept internal node labels", {
    tr <- ape::read.tree(text = "((t3,t4,t8),(t6,t7),t5);")
    tr$node.label <- c("clade1", "clade2", "rootnode")
    tb <- as_tibble(tr)
    expect_equal(MRCA(tb, "t3", "clade1")$node, nodeid(tr, "clade1"))
    expect_equal(MRCA(tr, "t3", "clade1"), nodeid(tr, "clade1"))
    expect_equal(ancestor(tr, "t3"), ancestor(tb, "t3")$node)
})

test_that("groupOTU handles sparse ids, connect, abandon and empty input", {
    tb_sp <- as_tibble(data.frame(
        parent = c(5L, 5L, 5L, 100L, 100L, 200L, 200L),
        node = c(5L, 100L, 200L, 102L, 103L, 201L, 202L),
        label = c("root", "A", "B", "y", "z", "p", "q")))
    class(tb_sp) <- c("tbl_tree", class(tb_sp))
    expect_equal(as.character(groupOTU(tb_sp, c("y", "z"))$group),
                 c("0", "1", "0", "1", "1", "0", "0"))
    expect_equal(as.character(groupOTU(tb_sp, c("y", "z"))$group),
                 as.character(groupClade(tb_sp, 100L)$group))

    set.seed(123)
    tr3 <- ape::rtree(12)
    tb3 <- as_tibble(tr3)
    grp <- list(g1 = tr3$tip.label[1:3], g2 = tr3$tip.label[4:7])
    expect_equal(as.character(groupOTU(tb3, grp, connect = TRUE)$group),
                 as.character(attr(groupOTU(tr3, grp, connect = TRUE), "group")))
    grp3 <- list(g1 = tr3$tip.label[1:4], g2 = tr3$tip.label[3:7],
                 g3 = tr3$tip.label[6:9])
    expect_equal(as.character(groupOTU(tb3, grp3, overlap = "abandon")$group),
                 as.character(attr(groupOTU(tr3, grp3, overlap = "abandon"), "group")))
    expect_equal(as.character(groupOTU(tb3, character())$group),
                 rep("0", nrow(tb3)))
    expect_equal(as.character(groupOTU(tb3, list())$group),
                 rep("0", nrow(tb3)))
})

## D. tidynetwork -------------------------------------------------------------

.make_net_explicit <- function() {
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
                      "tree", "tree", "hybrid_minor"),
        gamma = c(0.8, NA, NA, NA, NA, NA, 0.2)
    )
    list(nodes = nodes, edges = edges)
}

test_that("as.tidynetwork has working methods", {
    tr <- ape::rtree(5)
    net <- expect_error(as.tidynetwork(tr), NA)
    expect_s3_class(net, "tidynetwork")
    expect_equal(Ntip(net), 5)
    expect_s3_class(as.tidynetwork(net), "tidynetwork")
    expect_s3_class(as.tidynetwork(as_tibble(tr)), "tidynetwork")
    expect_s3_class(as.tidynetwork(treedata(phylo = tr)), "tidynetwork")
})

test_that("tidynetwork S3 generics and Nnode internal.only work", {
    x <- .make_net_explicit()
    net <- tidynetwork(x$nodes, x$edges)
    expect_true(isTip(net, 1))
    expect_false(isTip(net, 5))
    expect_equal(Nnode(net, internal.only = TRUE), 3)
    expect_equal(Nnode(net, internal.only = FALSE), 7)
})

test_that("gamma/edge_type semantics are consistent", {
    x <- .make_net_explicit()
    edges <- x$edges[, c("from", "to", "gamma")]
    edges$gamma[edges$to == 5 & edges$from == 6] <- 0.5
    edges$gamma[edges$to == 5 & edges$from == 7] <- 0.5
    net <- expect_error(tidynetwork(x$nodes, edges), NA)
    expect_true(all(c("hybrid_major", "hybrid_minor") %in%
                    net$edges$edge_type[net$edges$to == 5]))

    bad <- x$edges
    bad$gamma <- c(0.2, NA, NA, NA, NA, NA, 0.8)
    expect_error(tidynetwork(x$nodes, bad), "gamma")
})

test_that("split network validation is complete", {
    nodes <- tibble::tibble(node = 1:5, label = c("a", "b", "c", "d", NA))
    edges <- tibble::tibble(from = c(5L, 5L, 5L, 5L), to = 1:4)

    bad_tip <- nodes
    bad_tip$isTip <- rep(FALSE, 5)
    expect_error(tidynetwork(bad_tip, edges, type = "split"),
                 "isTip")
    net <- expect_error(tidynetwork(nodes, edges, type = "split",
                                    splits = list(1:2)), NA)
    expect_equal(Ntip(net), 4)

    bad_hybrid <- nodes
    bad_hybrid$is_hybrid <- c(NA, FALSE, FALSE, FALSE, FALSE)
    expect_error(tidynetwork(bad_hybrid, edges, type = "split"),
                 "missing")

    e_char <- edges
    e_char$split_id <- c("10", "10", "2", "2")
    expect_error(tidynetwork(nodes, e_char, type = "split",
                             splits = list(1:2, 3:4)),
                 "integer")
    e_oor <- edges
    e_oor$split_id <- c(10L, 10L, 2L, 2L)
    expect_error(tidynetwork(nodes, e_oor, type = "split",
                             splits = list(1:2, 3:4)),
                 "index")
})

test_that("node ids must be integer-valued and explicit networks reject split metadata", {
    nd <- data.frame(node = c(1.5, 2.5, 3.5), label = c("a", "b", "r"))
    ed <- data.frame(from = c(3.5, 3.5), to = c(1.5, 2.5))
    expect_error(tidynetwork(nd, ed), "integer")

    nd2 <- data.frame(node = factor(c("a", "b", "r")), label = c("a", "b", "r"))
    ed2 <- data.frame(from = factor(c("r", "r")), to = factor(c("a", "b")))
    expect_error(tidynetwork(nd2, ed2), "factor")

    n10 <- tibble::tibble(node = 1:4, isTip = c(TRUE, TRUE, TRUE, FALSE))
    e10 <- tibble::tibble(from = c(4L, 4L, 4L), to = 1:3,
                          split_id = c(999L, NA_integer_, NA_integer_))
    expect_error(tidynetwork(n10, e10, splits = list("garbage")),
                 "split")
})
