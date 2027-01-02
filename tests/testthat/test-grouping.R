context("grouping")


nwk <- '(((((((A:4,B:4):6,C:5):8,D:6):3,E:21):10,((F:4,G:12):14,H:8):13):13,((I:5,J:2):30,(K:11,L:11):2):17):4,M:56);'

tree <- read.tree(text=nwk)

d <- as_tibble(tree)
x <- groupClade(d, c(17, 21))

test_that("group by clade", {
    expect_equal(filter(x, group == 1 & node != 17)$node, offspring(d, 17)$node)
    expect_equal(filter(x, group == 2 & node != 21)$node, offspring(d, 21)$node)
})

cls <- list(c1=c("A", "B", "C", "D", "E"),
            c2=c("F", "G", "H"),
            c3=c("L", "K", "I", "J"),
            c4="M")

y <- groupOTU(d, cls)

test_that("group by taxa", {
    expect_equal(filter(y, group == 'c1')$node,
                 filter(d, node %in% c(filter(d, node %in% 1:5)$parent, 1:5))$node)
    expect_equal(filter(y, group == 'c2')$node,
                 filter(d, node %in% c(filter(d, node %in% 6:8)$parent, 6:8))$node)
    expect_equal(filter(y, group == 'c3')$node,
                 sort(filter(d, node %in% c(filter(d, node %in% 9:12)$parent, 9:12, MRCA(d, 9, 12)$node))$node))
     expect_equal(filter(y, group == 'c4')$node, 13:14)
})

test_that("groupClade handles single-child (unary) taxonomy branches consistently (#51)", {
    nwk_gtdb <- paste0(
        "(((((((Terriglobusroseus)Terriglobus)Acidobacteriaceae)Acidobacteriales)Acidobacteriae)Acidobacteriota,",
        "(((((Corynebacteriumglutamicum)Corynebacterium)Mycobacteriaceae)Mycobacteriales,",
        "(((Nocardiopsisdassonvillei)Nocardiopsis)Streptosporangiaceae)Streptosporangiales)Actinomycetia)Actinobacteriota,",
        "(((((Echinicolavietnamensis)Echinicola)Cyclobacteriaceae)Cytophagales)Bacteroidia)Bacteroidota,",
        "(((((Meiothermus_Bsilvanus)Meiothermus_B)Thermaceae)Deinococcales)Deinococci)Deinococcota,",
        "(((((Hungateiclostridiumthermocellum)Hungateiclostridium)Acetivibrionaceae)Acetivibrionales,",
        "(((Clostridium_Pperfringens)Clostridium_P)Clostridiaceae)Clostridiales)Clostridia)Firmicutes_A,",
        "(((((Desulfosporosinusacidiphilus)Desulfosporosinus)Desulfitobacteriaceae)Desulfitobacteriales)Desulfitobacteriia)Firmicutes_B)Bacteria);"
    )
    tr_gtdb <- read.tree(text = nwk_gtdb)
    td_gtdb <- as.treedata(as_tibble(tr_gtdb))
    tb_gtdb <- as_tibble(tr_gtdb)

    gp_phylo <- as_tibble(groupClade(tr_gtdb, c(35, 30)))
    gp_td    <- as_tibble(groupClade(td_gtdb, c(35, 30)))
    gp_tbl   <- groupClade(tb_gtdb, c(35, 30))

    expect_identical(gp_phylo$group, gp_tbl$group)
    expect_identical(gp_td$group, gp_tbl$group)

    expected_30 <- sort(c(30L, offspring(tb_gtdb, 30L)$node))
    expected_35 <- sort(c(35L, offspring(tb_gtdb, 35L)$node))
    expect_equal(sort(gp_phylo$node[gp_phylo$group == "2"]), expected_30)
    expect_equal(sort(gp_phylo$node[gp_phylo$group == "1"]), expected_35)
    expect_true(all(c(30L, 31L, 32L, 33L) %in% gp_phylo$node[gp_phylo$group == "2"]))

    ## Named list input with custom group_name
    grouping <- list(Clostridia = 35L, Deinococci = 30L)
    gl_phylo <- as_tibble(groupClade(tr_gtdb, grouping, group_name = "Taxon"))
    gl_tbl   <- groupClade(tb_gtdb, grouping, group_name = "Taxon")
    expect_identical(gl_phylo$Taxon, gl_tbl$Taxon)
    expect_equal(sort(gl_phylo$node[gl_phylo$Taxon == "Deinococci"]), expected_30)
    expect_equal(sort(gl_phylo$node[gl_phylo$Taxon == "Clostridia"]), expected_35)
})

test_that("groupClade handles multi-tip clades with unary stems, deep unary chains, polytomies, tips, and root", {
    ## Multi-tip clade with a unary stem above its MRCA
    tr_stem <- read.tree(text = "((((sp1,sp2)Class_A)Phylum_A,(((sp3,sp4)Class_B)Phylum_B))Root);")
    tb_stem <- as_tibble(tr_stem)
    pa <- tb_stem$node[tb_stem$label == "Phylum_A"]
    pb <- tb_stem$node[tb_stem$label == "Phylum_B"]

    g_stem_p <- as_tibble(groupClade(tr_stem, c(Phylum_A = pa, Phylum_B = pb)))
    g_stem_t <- groupClade(tb_stem, c(Phylum_A = pa, Phylum_B = pb))
    expect_identical(g_stem_p$group, g_stem_t$group)
    expect_equal(as.character(g_stem_p$group[g_stem_p$node == pa]), "Phylum_A")
    expect_equal(as.character(g_stem_p$group[g_stem_p$node == pb]), "Phylum_B")

    ## Deep unary chain (depth 25)
    nwk_chain <- paste0(paste(rep("(", 25), collapse = ""), "leaf",
                        paste(paste0(")u", 25:1), collapse = ""), ";")
    nwk_deep <- paste0("(outgroup,", sub(";$", "", nwk_chain), ")root;")
    tr_deep <- read.tree(text = nwk_deep)
    tb_deep <- as_tibble(tr_deep)
    u1 <- tb_deep$node[tb_deep$label == "u1"]
    g_deep_p <- as_tibble(groupClade(tr_deep, u1))
    g_deep_t <- groupClade(tb_deep, u1)
    expect_identical(g_deep_p$group, g_deep_t$group)
    expect_equal(sum(g_deep_p$group == "1"), 26L)

    ## Tip node clade & root node clade on phylo and tbl_tree
    tr_star <- ape::stree(8, type = "star")
    tb_star <- as_tibble(tr_star)
    g_tip_p <- as_tibble(groupClade(tr_star, c(Tip1 = 1L, Tip3 = 3L)))
    g_tip_t <- groupClade(tb_star, c(Tip1 = 1L, Tip3 = 3L))
    expect_identical(g_tip_p$group, g_tip_t$group)
    expect_equal(g_tip_p$node[g_tip_p$group == "Tip1"], 1L)
    expect_equal(g_tip_p$node[g_tip_p$group == "Tip3"], 3L)

    ## Root node covers all nodes
    rn <- rootnode(tr_star)
    g_root_p <- as_tibble(groupClade(tr_star, rn))
    expect_true(all(g_root_p$group == "1"))
})

test_that("groupClade honours overlap modes identically across phylo, treedata, and tbl_tree", {
    tr <- read.tree(text = "((((A:1,B:1):1,(C:1,D:1):1):1,((E:1,F:1):1,G:1):1):1,H:3);")
    tb <- as_tibble(tr)
    td <- as.treedata(tb)
    outer_nd <- MRCA(tr, "A", "D")
    inner_nd <- MRCA(tr, "A", "B")
    tip_a <- nodeid(tr, "A")
    nodes <- c(Outer = outer_nd, Inner = inner_nd)

    for (ov in c("overwrite", "origin", "abandon")) {
        gp <- as_tibble(groupClade(tr, nodes, overlap = ov))
        gd <- as_tibble(groupClade(td, nodes, overlap = ov))
        gt <- groupClade(tb, nodes, overlap = ov)
        expect_identical(gp$group, gt$group)
        expect_identical(gd$group, gt$group)
    }

    g_ow <- as_tibble(groupClade(tr, nodes, overlap = "overwrite"))
    expect_equal(as.character(g_ow$group[g_ow$node == inner_nd]), "Inner")

    g_or <- as_tibble(groupClade(tr, nodes, overlap = "origin"))
    expect_equal(as.character(g_or$group[g_or$node == inner_nd]), "Outer")

    ## 3-way overlap under abandon: abandoned nodes must stay NA even if a 3rd clade covers them
    g_ab3 <- as_tibble(groupClade(tr, c(Outer = outer_nd, Inner = inner_nd, TipA = tip_a),
                                  overlap = "abandon"))
    expect_true(is.na(g_ab3$group[g_ab3$node == tip_a]))
    expect_true(is.na(g_ab3$group[g_ab3$node == inner_nd]))
    expect_equal(as.character(g_ab3$group[g_ab3$node == outer_nd]), "Outer")
})

test_that("groupClade is invariant to tbl_tree row order and preserves single/partial/list/character names", {
    tb_orig <- as_tibble(tree)
    set.seed(123)
    tb_shuf <- tb_orig[sample(nrow(tb_orig)), ]
    class(tb_shuf) <- class(tb_orig)

    g_orig <- groupClade(tb_orig, c(Clade17 = 17L, Clade21 = 21L))
    g_shuf <- groupClade(tb_shuf, c(Clade17 = 17L, Clade21 = 21L))
    expect_identical(
        as.character(g_orig$group[order(g_orig$node)]),
        as.character(g_shuf$group[order(g_shuf$node)])
    )

    ## Single named clade preserves its name (previously hardcoded to 1)
    g_single_t <- groupClade(tb_orig, c(SingleClade = 17L))
    g_single_p <- as_tibble(groupClade(tree, c(SingleClade = 17L)))
    expect_identical(g_single_t$group, g_single_p$group)
    expect_setequal(levels(g_single_t$group), c("0", "SingleClade"))

    ## Partially named vector assigns numeric fallback (not empty string "")
    g_part <- groupClade(tb_orig, c(Named = 17L, 21L))
    expect_false("" %in% levels(g_part$group))
    expect_setequal(levels(g_part$group), c("0", "1", "Named"))

    ## List with multiple roots (including nested roots) in one group
    g_multi <- as_tibble(groupClade(tree, list(Combined = c(17L, 18L, 21L))))
    expected_comb <- sort(unique(c(17L, offspring(tb_orig, 17L)$node,
                                   21L, offspring(tb_orig, 21L)$node)))
    expect_equal(sort(g_multi$node[g_multi$group == "Combined"]), expected_comb)

    ## Character node labels work on phylo and tbl_tree
    tr_lab <- read.tree(text = "(((A,B)N1,(C,D)N2)Root);")
    expect_identical(
        as_tibble(groupClade(tr_lab, c(G1 = "N1", G2 = "D")))$group,
        groupClade(as_tibble(tr_lab), c(G1 = "N1", G2 = "D"))$group
    )

    ## Numeric factor level ordering preserved for >= 10 unnamed clades
    set.seed(7)
    tr_big <- rtree(30)
    g12 <- groupClade(tr_big, 1:12)
    expect_identical(levels(attr(g12, "group")), as.character(0:12))

    ## Empty and out-of-bounds .node handled gracefully
    g_empty <- as_tibble(groupClade(tree, integer(0)))
    expect_true(all(g_empty$group == "0"))
    g_oob <- as_tibble(groupClade(tree, c(NA_integer_, 9999L)))
    expect_true(all(g_oob$group == "0"))
})

test_that("groupClade O(N+K) engine matches brute-force clade oracle across random & ladder trees", {
    naive_oracle <- function(tb, nodes, overlap) {
        n <- max(tb$node)
        foc <- integer(n)
        st <- integer(n)
        nxt <- 1L
        for (nd in nodes) {
            hit <- c(nd, offspring(tb, nd)$node)
            if (overlap == "origin") {
                sn <- hit[st[hit] == 0L]
            } else if (overlap == "abandon") {
                cf <- st[hit] != 0L
                foc[hit[cf]] <- NA_integer_
                st[hit[cf]] <- -1L
                sn <- hit[!cf]
            } else {
                sn <- hit
            }
            if (length(sn) > 0L) {
                foc[sn] <- nxt
                st[sn] <- 1L
                nxt <- nxt + 1L
            }
        }
        factor(foc[tb$node])
    }

    trees <- list(
        { set.seed(11); ape::rtree(25) },
        ape::stree(20, type = "left"),
        read.tree(text = "((((a,b)u1)u2,(c)u3)u4,((d,e,f)u5,g)u6)root;")
    )

    for (k in seq_along(trees)) {
        tr <- trees[[k]]
        ## Also shuffle phylo$edge into non-cladewise order to ensure zero
        ## reliance on ape's cladewise ordering assumption
        tr_perm <- tr
        set.seed(500 + k)
        perm <- sample(nrow(tr_perm$edge))
        tr_perm$edge <- tr_perm$edge[perm, , drop = FALSE]
        if (!is.null(tr_perm$edge.length)) {
            tr_perm$edge.length <- tr_perm$edge.length[perm]
        }
        attr(tr_perm, "order") <- NULL

        tb <- as_tibble(tr)
        for (trial in 1:5) {
            set.seed(100 * k + trial)
            picked <- sample(tb$node, 7L, replace = TRUE)
            for (ov in c("overwrite", "origin", "abandon")) {
                ref <- naive_oracle(tb, picked, ov)
                got_t <- groupClade(tb, picked, overlap = ov)$group
                got_p <- as_tibble(groupClade(tr, picked, overlap = ov))$group
                got_perm <- as_tibble(groupClade(tr_perm, picked, overlap = ov))$group
                expect_identical(got_t, ref)
                expect_identical(got_p, ref)
                expect_identical(got_perm, ref)
            }
        }
    }
})

test_that("groupClade handles treedata re-grouping without .x/.y column collision", {
    tr <- ape::rtree(8)
    tb1 <- groupClade(as_tibble(tr), 10)
    tb1$score <- seq_len(nrow(tb1)) * 0.5
    td1 <- as.treedata(tb1)

    ## Re-grouping td1 must replace `group` cleanly while keeping `score`
    td2 <- groupClade(td1, c(CladeA = 11, CladeB = 13))
    out <- as_tibble(td2)
    expect_true("group" %in% colnames(out))
    expect_false(any(c("group.x", "group.y") %in% colnames(out)))
    expect_true("score" %in% colnames(out))
    expect_identical(out$group, as_tibble(groupClade(tr, c(CladeA = 11, CladeB = 13)))$group)
})

test_that("groupClade.treedata never drops a user column named like the group", {
    tr <- ape::rtree(8)
    tb <- as_tibble(tr)
    tb$group <- paste0("user", seq_len(nrow(tb)))
    tb$score <- seq_len(nrow(tb)) * 0.5
    td <- as.treedata(tb)

    td2 <- groupClade(td, c(CladeA = 11, CladeB = 13))

    ## The annotation slots must be byte-for-byte untouched
    expect_identical(td2@data, td@data)
    expect_identical(td2@extraInfo, td@extraInfo)
    expect_identical(get.data(td2)$group, tb$group)

    ## The tidy view shows the grouping and keeps the annotation under .anno
    out <- suppressMessages(as_tibble(td2))
    expect_false(any(c("group.x", "group.y") %in% colnames(out)))
    expect_true("group.anno" %in% colnames(out))
    expect_identical(out$group,
                     as_tibble(groupClade(tr, c(CladeA = 11, CladeB = 13)))$group)
    expect_identical(out$group.anno, tb$group)
    expect_identical(out$score, tb$score)

    back <- as.treedata(out)
    expect_identical(get.data(back)$group, tb$group)
    expect_equal(as.character(get_group(back, "group")),
                 as.character(get_group(td2, "group")))
})

test_that("as_tibble.treedata explains a group/annotation name collision once", {
    tr <- ape::rtree(8)
    tb <- as_tibble(tr)
    tb$Taxon <- paste0("user", seq_len(nrow(tb)))
    td <- groupClade(as.treedata(tb), 10, group_name = "Taxon")

    ## A distinct group_name gives a fresh frequency id, so the one-time
    ## message is guaranteed to fire here regardless of test order.
    expect_message(out <- as_tibble(td), "get.data")
    expect_false(any(c("Taxon.x", "Taxon.y") %in% colnames(out)))
    expect_true("Taxon.anno" %in% colnames(out))
    expect_identical(out$Taxon.anno, tb$Taxon)
    expect_true(is.factor(out$Taxon))
    expect_identical(get.data(td)$Taxon, tb$Taxon)
})

test_that("groupClade guards against NA/empty character labels, sparse TaxIDs, filtered subforests, DAGs, and cycles", {
    ## 1. NA and "" in character .node must NOT match unlabelled internal nodes
    tr_partial <- read.tree(text = "((A,B)CladeAB,(C,D));")
    g_na_p <- as_tibble(groupClade(tr_partial, c(G1 = "CladeAB", Bad1 = NA_character_, Bad2 = "")))
    g_na_t <- groupClade(as_tibble(tr_partial), c(G1 = "CladeAB", Bad1 = NA_character_, Bad2 = ""))
    expect_identical(g_na_p$group, g_na_t$group)
    expect_equal(as.character(g_na_p$group[g_na_p$node == rootnode(tr_partial)]), "0")
    expect_equal(sum(g_na_p$group == "G1"), 3L)

    ## 2. Sparse / large NCBI TaxID-style node IDs and zero/negative IDs
    tb_tax <- tibble(
        parent = c(1L, 1L, 2L, 590L, 1L, 9606L, 0L, 0L, -5L),
        node   = c(1L, 2L, 590L, 28901L, 9606L, 3500000L, 0L, -5L, -10L),
        label  = c("root", "Bacteria", "Salmonella", "S_enterica", "Homo", "H_sapiens", "zroot", "n1", "n2")
    )
    class(tb_tax) <- c("tbl_tree", class(tb_tax))
    g_tax <- groupClade(tb_tax, c(Sal = 590L, Neg = -5L))
    expect_equal(g_tax$node[g_tax$group == "Sal"], c(590L, 28901L))
    expect_equal(g_tax$node[g_tax$group == "Neg"], c(-5L, -10L))

    ## 3. Filtered tbl_tree (disconnected subforest without original root) + empty tbl_tree
    tb_sub <- dplyr::filter(as_tibble(tree), node %in% c(17L, 18L, 19L, 20L, 1L, 2L, 3L, 4L, 5L))
    class(tb_sub) <- c("tbl_tree", class(tb_sub))
    g_sub <- groupClade(tb_sub, c(Sub19 = 19L))
    expect_setequal(g_sub$node[g_sub$group == "Sub19"], c(19L, 20L, 1L, 2L, 3L))

    tb_empty <- tb_sub[0, ]
    g_emp_tbl <- groupClade(tb_empty, 17L)
    expect_equal(nrow(g_emp_tbl), 0L)
    expect_true(is.factor(g_emp_tbl$group))

    ## 4. All nodes abandoned under overlap = "abandon"
    rn <- rootnode(tree)
    g_all_ab <- as_tibble(groupClade(tree, c(rn, rn), overlap = "abandon"))
    expect_true(all(is.na(g_all_ab$group)))

    ## 5. Reticulate DAG (hybrid node 5 has two parents 2 and 3)
    tb_dag <- tibble(
        parent = c(1L, 1L, 1L, 2L, 2L, 3L, 3L, 5L),
        node   = c(1L, 2L, 3L, 4L, 5L, 5L, 6L, 7L),
        label  = paste0("n", c(1, 2, 3, 4, 5, 5, 6, 7))
    )
    class(tb_dag) <- c("tbl_tree", class(tb_dag))
    g_dag <- groupClade(tb_dag, c(From3 = 3L))
    expect_setequal(unique(g_dag$node[g_dag$group == "From3"]), c(3L, 5L, 6L, 7L))

    ## 6. Malformed cyclic table terminates cleanly without infinite loop
    tb_cyc <- tibble(
        parent = c(1L, 1L, 3L, 2L),
        node   = c(1L, 2L, 2L, 3L),
        label  = c("r", "a", "a", "b")
    )
    class(tb_cyc) <- c("tbl_tree", class(tb_cyc))
    g_cyc <- groupClade(tb_cyc, 2L)
    expect_setequal(unique(g_cyc$node[g_cyc$group == "1"]), c(2L, 3L))
})
