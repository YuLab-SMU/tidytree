test_that("groups use fixed storage with a legacy mirror", {
    tr <- ape::rtree(4)
    tr <- groupClade(tr, .node = 5, group_name = "clade")
    store <- attr(tr, ".tidytree_groups")
    expect_true(is.list(store))
    expect_equal(names(store), "clade")
    expect_equal(as.character(store$clade), as.character(attr(tr, "clade")))
    expect_equal(group_names(tr), "clade")
    expect_equal(as.character(get_group(tr, "clade")),
                 as.character(attr(tr, "clade")))
})

test_that("multiple groups are stored, replaced and dropped together", {
    tr <- ape::rtree(4)
    tr <- groupClade(tr, .node = 5, group_name = "family")
    tr <- groupOTU(tr, .node = tr$tip.label[1:2], group_name = "genus")
    expect_equal(group_names(tr), c("family", "genus"))
    expect_equal(names(attr(tr, ".tidytree_groups")), c("family", "genus"))
    expect_equal(as.character(attr(tr, "genus")),
                 as.character(get_group(tr, "genus")))

    tr2 <- groupClade(tr, .node = 5, group_name = "family")
    expect_equal(group_names(tr2), c("family", "genus"))
    out <- drop_group(tr2, "genus")
    expect_equal(group_names(out), "family")
    expect_null(attr(out, "genus"))
    expect_true(is.list(attr(out, ".tidytree_groups")))
})

test_that("legacy phylo objects and marker objects remain readable", {
    tr <- ape::rtree(4)
    n <- ape::Nnode(tr, internal.only = FALSE)
    attr(tr, "group") <- factor(rep(c("a", "b"), length.out = n))
    expect_equal(group_names(tr), "group")
    expect_equal(as.character(get_group(tr, "group")),
                 as.character(attr(tr, "group")))
    dropped <- drop_group(tr)
    expect_null(attr(dropped, "group"))
    expect_equal(group_names(dropped), character(0))

    tr2 <- ape::rtree(4)
    attr(tr2, "group") <- factor(rep("user", n))
    attr(tr2, "grp") <- factor(rep(c("a", "b"), length.out = n))
    attr(tr2, ".tidytree_group_cols") <- "grp"
    expect_equal(group_names(tr2), "grp")
    out <- drop_group(tr2)
    expect_equal(group_names(out), character(0))
    expect_true(!is.null(attr(out, "group")))
})

test_that("safe mirror does not overwrite unrelated attributes", {
    tr <- ape::rtree(4)
    attr(tr, "clade") <- "metadata"
    tr <- groupClade(tr, .node = 5, group_name = "clade")
    expect_equal(attr(tr, "clade"), "metadata")
    expect_equal(group_names(tr), "clade")
    expect_true(is.factor(get_group(tr, "clade")))
    tb <- as_tibble(tr)
    expect_true(is.factor(tb$clade))
    expect_equal(as.character(tb$clade),
                 as.character(get_group(tr, "clade")))
    out <- drop_group(tr, "clade")
    expect_equal(attr(out, "clade"), "metadata")
    expect_equal(group_names(out), character(0))
})

test_that("pruning and rerooting preserve group store and node identity", {
    tr <- ape::rtree(5)
    tr <- groupClade(tr, .node = 6, group_name = "clade")
    td <- treedata(phylo = tr)
    orig <- get_group(tr, "clade")
    dropped <- drop.tip(td, tr$tip.label[1])
    expect_equal(group_names(dropped@phylo), "clade")
    expect_true(is.list(attr(dropped@phylo, ".tidytree_groups")))
    expect_equal(as.character(attr(dropped@phylo, "clade")),
                 as.character(get_group(dropped@phylo, "clade")))
    g <- get_group(dropped@phylo, "clade")
    nt <- ape::Ntip(dropped@phylo)
    expected <- orig[match(dropped@phylo$tip.label, tr$tip.label)]
    expect_equal(as.character(g[seq_len(nt)]), as.character(expected))

    rooted <- root(td, outgroup = tr$tip.label[2])
    expect_equal(group_names(rooted@phylo), "clade")
    gr <- get_group(rooted@phylo, "clade")
    ntr <- ape::Ntip(rooted@phylo)
    expected_r <- orig[match(rooted@phylo$tip.label, tr$tip.label)]
    expect_equal(as.character(gr[seq_len(ntr)]), as.character(expected_r))
})

test_that("treedata view shows grouping and renames colliding annotations", {
    tr <- groupClade(ape::rtree(4), .node = 5, group_name = "group")
    n <- ape::Nnode(tr, internal.only = FALSE)
    td <- treedata(
        phylo = tr,
        data = tibble::tibble(node = seq_len(n),
                              group = paste0("u", seq_len(n)),
                              score = seq_len(n))
    )
    view <- suppressMessages(as_tibble(td))
    expect_true(all(c("group", "group.anno", "score") %in% names(view)))
    expect_false(any(c("group.x", "group.y") %in% names(view)))
    expect_true(is.factor(view$group))
    expect_equal(view$group.anno, td@data$group)
    meta <- attr(view, ".tidytree_annotation_meta")
    expect_true(is.data.frame(meta))
    expect_true(all(c("view", "original", "slot") %in% names(meta)))

    back <- as.treedata(view)
    expect_equal(group_names(back), "group")
    expect_equal(as.character(get_group(back, "group")),
                 as.character(get_group(tr, "group")))
    expect_equal(get.data(back)$group, td@data$group)
    expect_equal(get.data(back)$score, td@data$score)
})

test_that("collisions from both annotation slots are deterministic and reversible", {
    tr <- groupClade(ape::rtree(4), .node = 5, group_name = "group")
    n <- ape::Nnode(tr, internal.only = FALSE)
    td <- treedata(
        phylo = tr,
        data = tibble::tibble(node = seq_len(n),
                              group = paste0("d", seq_len(n)),
                              score = seq_len(n)),
        extraInfo = tibble::tibble(node = seq_len(n),
                                   group = paste0("e", seq_len(n)),
                                   note = paste0("n", seq_len(n)))
    )
    view <- suppressMessages(as_tibble(td))
    expect_false(any(c("group.x", "group.y") %in% names(view)))
    expect_true(all(c("group", "group.anno", "group.anno1",
                      "score", "note") %in% names(view)))
    expect_equal(view$group.anno, td@data$group)
    expect_equal(view$group.anno1, td@extraInfo$group)

    back <- as.treedata(view)
    expect_equal(group_names(back), "group")
    expect_equal(back@data$group, td@data$group)
    expect_equal(back@extraInfo$group, td@extraInfo$group)
    expect_equal(get.data(back)$group.x, td@data$group)
    expect_equal(get.data(back)$group.y, td@extraInfo$group)
})

test_that("existing .anno annotation is preserved when grouping collides", {
    tr <- groupClade(ape::rtree(4), .node = 5, group_name = "group")
    n <- ape::Nnode(tr, internal.only = FALSE)
    td <- treedata(
        phylo = tr,
        data = tibble::tibble(node = seq_len(n),
                              group = paste0("d", seq_len(n)),
                              group.anno = letters[seq_len(n)])
    )
    view <- suppressMessages(as_tibble(td))
    expect_equal(view$group.anno, td@data$group.anno)
    expect_equal(view$group.anno1, td@data$group)
    back <- as.treedata(view)
    expect_equal(back@data$group, td@data$group)
    expect_equal(back@data$group.anno, td@data$group.anno)
})

test_that("tbl_tree provenance survives select, rename, mutate and left_join", {
    tr <- groupClade(ape::rtree(4), .node = 5, group_name = "group")
    n <- ape::Nnode(tr, internal.only = FALSE)
    td <- treedata(
        phylo = tr,
        data = tibble::tibble(node = seq_len(n),
                              group = paste0("u", seq_len(n)),
                              score = seq_len(n)),
        extraInfo = tibble::tibble(node = seq_len(n), note = paste0("n", seq_len(n)))
    )
    view <- suppressMessages(as_tibble(td))

    sel <- select(view, -note)
    expect_s3_class(sel, "tbl_tree")
    back_sel <- as.treedata(sel)
    expect_equal(get.data(back_sel)$group, td@data$group)
    expect_equal(get.data(back_sel)$score, td@data$score)
    expect_false("note" %in% names(get.data(back_sel)))

    ren <- rename(view, grp = group, anno = group.anno)
    expect_s3_class(ren, "tbl_tree")
    expect_true("grp" %in% group_names(ren))
    back_ren <- as.treedata(ren)
    expect_equal(get.data(back_ren)$group, td@data$group)
    expect_equal(get.data(back_ren)$score, td@data$score)

    mut <- mutate(view, extra = 1)
    expect_s3_class(mut, "tbl_tree")
    back_mut <- as.treedata(mut)
    expect_equal(get.data(back_mut)$group, td@data$group)
    expect_equal(get.data(back_mut)$extra, rep(1, nrow(view)))

    joined <- left_join(view, tibble::tibble(node = view$node, joined = seq_len(nrow(view))),
                        by = "node")
    expect_s3_class(joined, "tbl_tree")
    back_join <- as.treedata(joined)
    expect_equal(get.data(back_join)$group, td@data$group)
    expect_equal(get.data(back_join)$joined, seq_len(nrow(view)))
})

test_that("tbl_tree grouping preserves colliding annotations and restores groups", {
    tbl <- as_tibble(ape::rtree(4))
    tbl$group <- paste0("user", seq_len(nrow(tbl)))
    tbl$group.anno <- seq_len(nrow(tbl))
    g <- groupOTU(tbl, .node = 1, group_name = "group")
    expect_true("group.anno1" %in% names(g))
    expect_equal(g$group.anno1, tbl$group)
    expect_equal(g$group.anno, tbl$group.anno)
    meta <- attr(g, ".tidytree_annotation_meta")
    expect_true(any(meta$view == "group.anno1" &
                    meta$original == "group" &
                    meta$slot == "data"))

    back <- as.treedata(g)
    expect_equal(group_names(back), "group")
    expect_equal(back@data$group, tbl$group)
    expect_equal(back@data$group.anno, tbl$group.anno)
    expect_equal(as.character(get_group(back, "group")),
                 as.character(g$group))
    p <- as.phylo(g)
    expect_equal(group_names(p), "group")
    expect_equal(as.character(get_group(p, "group")),
                 as.character(g$group))
})

test_that("treedata rename updates fixed group store and mirror", {
    tr <- groupClade(ape::rtree(4), .node = 5, group_name = "clade")
    td <- treedata(phylo = tr)
    td2 <- rename(td, family = clade)
    expect_equal(group_names(td2), "family")
    expect_equal(names(attr(td2@phylo, ".tidytree_groups")), "family")
    expect_equal(as.character(get_group(td2, "family")),
                 as.character(attr(tr, "clade")))
    expect_true("family" %in% colnames(as_tibble(td2)))
})
