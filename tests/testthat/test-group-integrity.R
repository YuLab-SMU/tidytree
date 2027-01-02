test_that("build_new_tree remaps grouping attributes by old node identity", {
  tr <- ape::rtree(5)
  n <- ape::Nnode(tr, internal.only = FALSE)
  attr(tr, "grp") <- factor(seq_len(n))

  res <- tidytree:::build_new_labels(tr)
  pruned <- ape::drop.tip(res$tree, "t1")
  node_map <- tidytree:::old_new_node_mapping(res$tree, pruned)
  out <- tidytree:::build_new_tree(pruned, res$node2old_new_lab,
                                   template = tr, node_map = node_map)

  old_grp <- as.character(attr(tr, "grp"))
  expected <- rep(NA_character_, ape::Nnode(pruned, internal.only = FALSE))
  expected[node_map$new] <- old_grp[node_map$old]
  expect_equal(as.character(attr(out, "grp")), expected)

  missing_new <- node_map$new[1]
  node_map2 <- node_map[node_map$new != missing_new, , drop = FALSE]
  out2 <- tidytree:::build_new_tree(pruned, res$node2old_new_lab,
                                    template = tr, node_map = node_map2)
  expect_true(is.na(attr(out2, "grp")[missing_new]))
})

test_that("grouping functions reject protected structural names", {
  tbl <- tibble::as_tibble(ape::rtree(4))
  protected <- c("node", "parent", "label", "branch.length", "isTip",
                 "class", "names", "order", "reroot", "node_map",
                 ".tidytree_group_cols")
  for (nm in protected) {
    expect_error(groupOTU(tbl, .node = 1, group_name = nm))
    expect_error(groupClade(tbl, .node = 1, group_name = nm))
  }
})

test_that("tbl_tree grouping preserves colliding user columns and supports regroup", {
  tr <- ape::rtree(5)
  tbl <- tibble::as_tibble(tr)
  tbl$group <- paste0("user", seq_len(nrow(tbl)))
  tbl$group.anno <- seq_len(nrow(tbl))
  orig_user <- tbl$group
  orig_anno <- tbl$group.anno

  g1 <- groupOTU(tbl, .node = tr$tip.label[1:2], group_name = "group")
  expect_true("group.anno1" %in% names(g1))
  expect_equal(g1$group.anno1, orig_user)
  expect_equal(g1$group.anno, orig_anno)
  expect_true(is.factor(g1$group))
  expect_equal(attr(g1, ".tidytree_group_cols"), "group")

  g2 <- groupOTU(g1, .node = tr$tip.label[3:4], group_name = "group")
  expect_equal(sort(names(g2)[startsWith(names(g2), "group.anno")]),
               c("group.anno", "group.anno1"))
  expect_equal(g2$group.anno1, orig_user)
  expect_equal(attr(g2, ".tidytree_group_cols"), "group")

  g3 <- groupClade(g2, .node = 3, group_name = "group")
  expect_equal(sort(names(g3)[startsWith(names(g3), "group.anno")]),
               c("group.anno", "group.anno1"))
  expect_equal(g3$group.anno1, orig_user)
  expect_equal(attr(g3, ".tidytree_group_cols"), "group")
})

test_that("as_tibble records grouping columns for tbl_tree regroup", {
  tr <- ape::rtree(4)
  n <- ape::Nnode(tr, internal.only = FALSE)
  attr(tr, "grp") <- factor(rep(c("a", "b"), length.out = n))
  tbl <- tibble::as_tibble(tr)
  expect_equal(attr(tbl, ".tidytree_group_cols"), "grp")

  tbl2 <- groupOTU(tbl, .node = 1, group_name = "grp")
  expect_equal(attr(tbl2, ".tidytree_group_cols"), "grp")
  expect_false("grp.anno" %in% names(tbl2))
})

test_that("as_tibble handles grouping suffixes from actual annotation slots", {
  tr <- ape::rtree(4)
  n <- ape::Nnode(tr, internal.only = FALSE)
  attr(tr, "group") <- factor(rep(c("A", "B"), length.out = n))

  td <- treedata(phylo = tr)
  td@data <- tibble::tibble(node = seq_len(n),
                             group = paste0("d", seq_len(n)),
                             group.anno = letters[seq_len(n)])
  td@extraInfo <- tibble::tibble(node = seq_len(n),
                                 group = paste0("e", seq_len(n)))
  out <- tibble::as_tibble(td)
  expect_true("group" %in% names(out))
  expect_false(any(c("group.x", "group.y") %in% names(out)))
  expect_true("group.anno" %in% names(out))
  expect_true(is.factor(out$group))
  expect_equal(out$group.anno[match(seq_len(n), out$node)], letters[seq_len(n)])

  tr2 <- ape::rtree(4)
  n2 <- ape::Nnode(tr2, internal.only = FALSE)
  attr(tr2, "group") <- factor(rep(c("A", "B"), length.out = n2))
  td2 <- treedata(phylo = tr2)
  td2@data <- tibble::tibble(node = seq_len(n2),
                              group.x = seq_len(n2),
                              group.y = seq_len(n2) + 10L,
                              group.anno = letters[seq_len(n2)])
  td2@extraInfo <- tibble::tibble()
  out2 <- tibble::as_tibble(td2)
  expect_true(all(c("group.x", "group.y", "group.anno") %in% names(out2)))
  expect_equal(out2$group.x[match(seq_len(n2), out2$node)], seq_len(n2))
  expect_equal(out2$group.y[match(seq_len(n2), out2$node)], seq_len(n2) + 10L)

  annot <- tidytree:::.extract_annotda.treedata(td2)
  expect_true(all(c("group", "group.x", "group.y", "group.anno") %in% names(annot)))
})
