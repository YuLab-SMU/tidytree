test_that("group access APIs work across phylo, treedata, and tbl_tree", {
  tr <- ape::rtree(5)
  tr <- groupClade(tr, .node = 6, group_name = "clade")
  tr <- groupOTU(tr, .node = tr$tip.label[1:2], group_name = "otu")

  expect_equal(group_names(tr), c("clade", "otu"))
  expect_equal(as.character(get_group(tr, "otu")),
               as.character(attr(tr, "otu")))
  g <- get_groups(tr)
  expect_equal(names(g), c("node", "clade", "otu"))
  expect_equal(g$node, seq_len(ape::Nnode(tr, internal.only = FALSE)))

  only_clade <- drop_group(tr, "otu")
  expect_equal(group_names(only_clade), "clade")
  all_dropped <- drop_group(tr)
  expect_equal(group_names(all_dropped), character(0))

  td <- treedata(phylo = tr)
  expect_equal(group_names(td), c("clade", "otu"))
  expect_equal(as.character(get_group(td, "clade")),
               as.character(attr(tr, "clade")))

  tbl <- tibble::as_tibble(tr)
  expect_equal(group_names(tbl), c("clade", "otu"))
  expect_equal(as.character(get_group(tbl, "otu")),
               as.character(attr(tr, "otu")))
  gt <- get_groups(tbl)
  expect_equal(gt$node, tbl$node)
  expect_equal(names(gt), c("node", "clade", "otu"))
})

test_that("get_groups returns node-only tibble and missing names are explicit", {
  tr <- ape::rtree(4)
  expect_equal(group_names(tr), character(0))
  expect_equal(names(get_groups(tr)), "node")
  expect_equal(get_groups(tr)$node,
               seq_len(ape::Nnode(tr, internal.only = FALSE)))

  tbl <- tibble::as_tibble(tr)
  tbl <- tbl[rev(seq_len(nrow(tbl))), , drop = FALSE]
  expect_equal(names(get_groups(tbl)), "node")
  expect_equal(get_groups(tbl)$node, tbl$node)

  expect_error(get_group(tr), "must be supplied")
  expect_error(get_group(tr, "missing"), "not found")
  expect_error(drop_group(tr, "missing"), "not found")
})

test_that("legacy fallback recognises only a node-length factor named group", {
  tr <- ape::rtree(4)
  n <- ape::Nnode(tr, internal.only = FALSE)
  attr(tr, "grp") <- factor(rep(c("a", "b"), length.out = n))
  expect_equal(group_names(tr), character(0))
  tbl <- tibble::as_tibble(tr)
  expect_true("grp" %in% names(tbl))
  expect_equal(group_names(tbl), character(0))
  kept <- drop_group(tr)
  expect_equal(attr(kept, "grp"), attr(tr, "grp"))

  attr(tr, "group") <- factor(rep(c("a", "b"), length.out = n))
  expect_equal(group_names(tr), "group")
  tbl2 <- tibble::as_tibble(tr)
  expect_equal(attr(tbl2, ".tidytree_group_cols"), "group")
  dropped <- drop_group(tr)
  expect_null(attr(dropped, "group"))
})

test_that("drop_group preserves annotations and unmarked attributes", {
  tr <- groupClade(ape::rtree(4), .node = 5, group_name = "group")
  n <- ape::Nnode(tr, internal.only = FALSE)
  td <- treedata(phylo = tr)
  td@data <- tibble::tibble(node = seq_len(n),
                            group = paste0("user", seq_len(n)),
                            group.anno = letters[seq_len(n)])
  td@extraInfo <- tibble::tibble(node = seq_len(n),
                                 group = paste0("extra", seq_len(n)))
  out <- drop_group(td, "group")
  expect_equal(group_names(out), character(0))
  expect_equal(out@data$group, td@data$group)
  expect_equal(out@extraInfo$group, td@extraInfo$group)

  tbl <- tibble::as_tibble(tr)
  tbl$group.anno <- seq_len(nrow(tbl))
  orig_anno <- tbl$group.anno
  out_tbl <- drop_group(tbl, "group")
  expect_false("group" %in% names(out_tbl))
  expect_equal(out_tbl$group.anno, orig_anno)

  tr2 <- ape::rtree(4)
  n2 <- ape::Nnode(tr2, internal.only = FALSE)
  attr(tr2, "group") <- factor(rep("user", n2))
  attr(tr2, "grp") <- factor(rep(c("a", "b"), length.out = n2))
  attr(tr2, ".tidytree_group_cols") <- "grp"
  expect_equal(group_names(tr2), "grp")
  out2 <- drop_group(tr2)
  expect_equal(group_names(out2), character(0))
  expect_true(!is.null(attr(out2, "group")))
})

test_that("build_new_tree preserves valid group markers and drops stale ones", {
  tr <- groupClade(ape::rtree(5), .node = 6, group_name = "grp")
  res <- tidytree:::build_new_labels(tr)
  pruned <- ape::drop.tip(res$tree, "t1")
  node_map <- tidytree:::old_new_node_mapping(res$tree, pruned)
  out <- tidytree:::build_new_tree(pruned, res$node2old_new_lab,
                                   template = tr, node_map = node_map)
  expect_equal(attr(out, ".tidytree_group_cols"), "grp")
  expect_equal(as.character(get_group(out, "grp")),
               as.character(attr(out, "grp")))

  attr(tr, ".tidytree_group_cols") <- c("grp", "stale")
  out2 <- tidytree:::build_new_tree(pruned, res$node2old_new_lab,
                                    template = tr, node_map = node_map)
  expect_equal(attr(out2, ".tidytree_group_cols"), "grp")
})

test_that("ordinary factor columns are safe when dropping all groups", {
  x <- as_tibble(ape::read.tree(text = "((A,B),C);"))
  x$group <- factor(seq_len(nrow(x)))
  expect_identical(group_names(x), character())
  expect_identical(drop_group(x), x)
})
