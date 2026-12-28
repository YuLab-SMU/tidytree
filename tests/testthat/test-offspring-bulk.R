## offspring_bulk() computes the descendants of many nodes in one post-order
## pass. It must agree with offspring() node by node.

test_that("offspring_bulk() matches offspring() for every internal node", {
    for (n in c(5, 20, 100)) {
        for (s in 1:3) {
            set.seed(s)
            tb <- as_tibble(ape::rtree(n))
            got <- offspring_bulk(tb)
            expect_gt(length(got), 0L)
            for (nd in as.integer(names(got))) {
                expect_setequal(got[[as.character(nd)]], offspring(tb, nd)$node)
            }
        }
    }
})

test_that("offspring_bulk(tips_only = TRUE) matches offspring(tiponly = TRUE)", {
    set.seed(1)
    tb <- as_tibble(ape::rtree(30))
    got <- offspring_bulk(tb, tips_only = TRUE)
    for (nd in as.integer(names(got))) {
        expect_setequal(got[[as.character(nd)]],
                        offspring(tb, nd, tiponly = TRUE)$node)
    }
})

test_that("offspring_bulk() honours the nodes argument", {
    set.seed(2)
    tb <- as_tibble(ape::rtree(20))
    internal <- unique(tb$parent[tb$parent != tb$node])
    picked <- internal[1:3]
    got <- offspring_bulk(tb, nodes = picked)
    expect_identical(names(got), as.character(picked))
    for (nd in picked) {
        expect_setequal(got[[as.character(nd)]], offspring(tb, nd)$node)
    }
})

test_that("offspring_bulk() does not include the node itself", {
    set.seed(3)
    tb <- as_tibble(ape::rtree(10))
    got <- offspring_bulk(tb)
    for (nd in as.integer(names(got))) {
        expect_false(nd %in% got[[as.character(nd)]])
    }
})

test_that("offspring_bulk() handles a ladder tree", {
    tr <- ape::stree(50, type = "left")
    tb <- as_tibble(tr)
    got <- offspring_bulk(tb)
    for (nd in as.integer(names(got))) {
        expect_setequal(got[[as.character(nd)]], offspring(tb, nd)$node)
    }
})

test_that("offspring_bulk() handles a star tree", {
    tr <- ape::stree(20, type = "star")
    tb <- as_tibble(tr)
    got <- offspring_bulk(tb)
    for (nd in as.integer(names(got))) {
        expect_setequal(got[[as.character(nd)]], offspring(tb, nd)$node)
    }
})

test_that("offspring_bulk() rejects multiPhylo", {
    expect_error(offspring_bulk(ape::rmtree(2, 5)), "multiPhylo")
})

test_that("offspring_bulk() accepts a phylo object", {
    set.seed(4)
    tr <- ape::rtree(10)
    got <- offspring_bulk(tr)
    expect_gt(length(got), 0L)
    for (nd in as.integer(names(got))) {
        expect_setequal(got[[as.character(nd)]], offspring(tr, nd))
    }
})

test_that("offspring_bulk() covers the root for a phylo object", {
    ## a phylo edge matrix never lists the root as a child, so the root has to
    ## be found as the parent that is not a child; getting this wrong made the
    ## root come back with no descendants at all
    set.seed(5)
    tr <- ape::rtree(8)
    root <- ape::Ntip(tr) + 1L
    got <- offspring_bulk(tr)
    expect_true(as.character(root) %in% names(got))
    expect_equal(length(got[[as.character(root)]]),
                 ape::Ntip(tr) + ape::Nnode(tr) - 1L)
})

test_that("offspring_bulk() agrees with offspring() on a tbl_tree root", {
    set.seed(6)
    tb <- as_tibble(ape::rtree(12))
    root <- tb$node[tb$parent == tb$node][1]
    got <- offspring_bulk(tb)
    expect_setequal(got[[as.character(root)]], offspring(tb, root)$node)
})

test_that("offspring_bulk() accepts a treedata object and matches phylo", {
    set.seed(7)
    tr <- ape::rtree(15)
    td <- treedata(phylo = tr)
    expect_identical(offspring_bulk(td), offspring_bulk(tr))
    expect_identical(offspring_bulk(td, tips_only = TRUE),
                     offspring_bulk(tr, tips_only = TRUE))

    td2 <- as.treedata(as_tibble(tr))
    got2 <- offspring_bulk(td2)
    ref  <- offspring_bulk(tr)
    expect_identical(names(got2), names(ref))
    for (nm in names(ref)) {
        expect_setequal(got2[[nm]], ref[[nm]])
    }
})

test_that("offspring_bulk() handles unary-node trees and out-of-range node requests", {
    tr <- ape::read.tree(text = "((((sp1)u3)u2)u1,sp2)root;")
    tb <- as_tibble(tr)
    u1 <- tb$node[tb$label == "u1"]
    got <- offspring_bulk(tr, nodes = c(u1, 999L))
    expect_setequal(got[[as.character(u1)]], offspring(tb, u1)$node)
    expect_identical(got[["999"]], integer())
})

test_that("offspring_bulk(tips_only = TRUE) works on filtered tbl_tree and sparse TaxIDs", {
    ## Filtered tbl_tree where remaining tip IDs (6, 7, 8) are all > remaining n_tip (3)
    nwk <- "(((((((A:4,B:4):6,C:5):8,D:6):3,E:21):10,((F:4,G:12):14,H:8):13):13,((I:5,J:2):30,(K:11,L:11):2):17):4,M:56);"
    tb <- as_tibble(ape::read.tree(text = nwk))
    tb_sub <- tb[tb$node %in% c(6L, 7L, 8L, 21L, 22L), ]
    got_tips <- offspring_bulk(tb_sub, nodes = c(21L, 22L), tips_only = TRUE)
    expect_setequal(got_tips[["21"]], c(6L, 7L, 8L))
    expect_setequal(got_tips[["22"]], c(6L, 7L))

    ## Sparse huge node IDs (NCBI TaxID style)
    df_tax <- data.frame(
        parent = c(1L, 1L, 590L, 590L),
        node   = c(1L, 590L, 28901L, 3500000L)
    )
    got_tax <- offspring_bulk(df_tax, nodes = c(1L, 590L), tips_only = TRUE)
    expect_setequal(got_tax[["1"]], c(28901L, 3500000L))
    expect_setequal(got_tax[["590"]], c(28901L, 3500000L))

    ## Non-cladewise phylo edge permutation
    set.seed(99)
    tr_p <- ape::rtree(20)
    tr_p$edge <- tr_p$edge[sample(nrow(tr_p$edge)), , drop = FALSE]
    attr(tr_p, "order") <- NULL
    tb_p <- as_tibble(tr_p)
    got_p <- offspring_bulk(tr_p)
    for (nd in as.integer(names(got_p))) {
        expect_setequal(got_p[[as.character(nd)]], offspring(tb_p, nd)$node)
    }

    ## Reticulate DAG & cyclic graph safety
    df_dag <- data.frame(
        parent = c(1L, 1L, 2L, 3L, 4L),
        node   = c(2L, 3L, 4L, 4L, 5L)
    )
    got_dag <- offspring_bulk(df_dag, nodes = c(2L, 3L))
    expect_setequal(got_dag[["2"]], c(4L, 5L))
    expect_setequal(got_dag[["3"]], c(4L, 5L))

    df_cyc <- data.frame(parent = c(1L, 2L, 3L), node = c(2L, 3L, 2L))
    got_cyc <- offspring_bulk(df_cyc, nodes = 1L)
    expect_setequal(got_cyc[["1"]], c(2L, 3L))
})
