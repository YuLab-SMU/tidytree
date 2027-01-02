#' Build an integer-indexed children adjacency list from parent/node vectors
#'
#' Uses a pre-constructed compact factor with `split.default()` to skip
#' `as.factor()`'s string formatting and sorting overhead.
#' @noRd
#' @keywords internal
.build_children_list <- function(node, parent, max_id) {
    kids <- vector("list", max_id)
    keep <- !is.na(parent) & !is.na(node) & (parent != node)
    if (!any(keep)) {
        return(kids)
    }
    pk <- parent[keep]
    nk <- node[keep]
    up <- unique(pk)
    f <- match(pk, up)
    attr(f, "levels") <- as.character(seq_along(up))
    class(f) <- "factor"
    kids[up] <- unname(split.default(nk, f))
    kids
}

#' Collect a clade (root(s) plus all descendants) with cycle-safe BFS
#' @noRd
#' @keywords internal
.clade_collect_nodes <- function(kids, roots, buf, seen) {
    n_roots <- length(roots)
    if (n_roots == 0L) {
        return(integer())
    }
    n <- 0L
    for (r in roots) {
        if (!seen[r]) {
            seen[r] <- TRUE
            n <- n + 1L
            buf[n] <- r
        }
    }
    head <- 1L
    while (head <= n) {
        ch <- kids[[buf[head]]]
        head <- head + 1L
        if (length(ch) > 0L) {
            fresh <- ch[!seen[ch]]
            len <- length(fresh)
            if (len > 0L) {
                seen[fresh] <- TRUE
                buf[(n + 1L):(n + len)] <- fresh
                n <- n + len
            }
        }
    }
    ## Reset only touched entries in `seen` so the logical buffer is reusable
    ## in O(|Clade|) rather than O(N) per group.
    hit <- buf[seq_len(n)]
    seen[hit] <- FALSE
    hit
}

#' Build a factor directly from group-slot winners in O(N + K)
#'
#' Produces bit-for-bit identical levels and integer codes to `base::factor()`
#' while sorting/hashing at most `K + 1` group labels instead of `N` node entries.
#' @noRd
#' @keywords internal
.slots_to_factor <- function(win_out, abandoned_out, used_groups,
                             has_name, nms, any_named, n_groups) {
    n_out <- length(win_out)
    if (n_out == 0L) {
        return(factor(character()))
    }

    lbl_map <- if (any_named) rep("0", n_groups + 1L) else integer(n_groups + 1L)
    next_num <- 1L
    for (i in seq_len(n_groups)) {
        if (!used_groups[i]) next
        if (has_name[i]) {
            lbl_map[i + 1L] <- nms[i]
        } else {
            lbl_map[i + 1L] <- if (any_named) as.character(next_num) else next_num
            next_num <- next_num + 1L
        }
    }

    has_ab <- !is.null(abandoned_out) && any(abandoned_out)
    if (has_ab) {
        valid_slots <- win_out[!abandoned_out] + 1L
    } else {
        valid_slots <- win_out + 1L
    }

    if (length(valid_slots) == 0L) {
        return(structure(rep.int(NA_integer_, n_out),
                         levels = character(),
                         class = "factor"))
    }

    present_slot_mask <- tabulate(valid_slots, nbins = n_groups + 1L) > 0L
    present_vals <- unique(lbl_map[present_slot_mask])
    lvls <- sort(present_vals)

    slot_to_code <- integer(n_groups + 1L)
    slot_to_code[present_slot_mask] <- match(lbl_map[present_slot_mask], lvls)

    codes <- slot_to_code[win_out + 1L]
    if (has_ab) {
        codes[abandoned_out] <- NA_integer_
    }
    structure(codes, levels = as.character(lvls), class = "factor")
}

#' Cycle-safe BFS fallback for DAGs, cyclic tables, or multi-root abandon groups
#' @noRd
#' @keywords internal
.group_clade_bfs_fallback <- function(node, parent, roots_list, query_ids,
                                      overlap, max_id, has_name, nms, any_named) {
    n_groups <- length(roots_list)
    kids <- .build_children_list(node, parent, max_id)
    buf <- integer(max_id)
    seen <- logical(max_id)
    ## state: 0L = unassigned, 1L = assigned, -1L = abandoned
    state <- integer(max_id)
    win <- integer(max_id)
    used_groups <- logical(n_groups)

    for (i in seq_len(n_groups)) {
        roots <- roots_list[[i]]
        if (length(roots) == 0L) next
        hit <- .clade_collect_nodes(kids, roots, buf, seen)

        if (overlap == "origin") {
            sn <- hit[state[hit] == 0L]
        } else if (overlap == "abandon") {
            conflict <- state[hit] != 0L
            if (any(conflict)) {
                hc <- hit[conflict]
                win[hc] <- 0L
                state[hc] <- -1L
            }
            sn <- hit[!conflict]
        } else {
            sn <- hit
        }

        if (length(sn) > 0L) {
            win[sn] <- i
            state[sn] <- 1L
            used_groups[i] <- TRUE
        }
    }

    abandoned_out <- if (overlap == "abandon") (state[query_ids] == -1L) else NULL
    .slots_to_factor(
        win_out = win[query_ids],
        abandoned_out = abandoned_out,
        used_groups = used_groups,
        has_name = has_name,
        nms = nms,
        any_named = any_named,
        n_groups = n_groups
    )
}

#' Shared clade assignment kernel for tbl_tree, phylo, and treedata
#'
#' Defines `Clade(v) = {v} U Descendants(v)` uniformly for internal nodes,
#' unary/single-child chains, multifurcations, tips, roots, and disconnected
#' subforests.
#'
#' On trees and forests (each node has at most one parent), uses zero-list
#' vectorized pointer jumping (`O(log D)` C-level vector passes, <= 16 passes
#' even on depth-50,000 ladder trees) plus direct `O(N + K)` factor assembly.
#' Transparently compacts sparse/non-standard node IDs (e.g. NCBI TaxIDs) and
#' falls back to cycle-safe BFS on reticulate DAGs or malformed cyclic inputs.
#' @noRd
#' @keywords internal
.group_clade_factor <- function(parent, node, .node,
                                query_ids,
                                overlap = "overwrite",
                                max_id = NULL,
                                label_lookup = NULL) {
    overlap <- match.arg(overlap, c("origin", "overwrite", "abandon"))

    n_out <- length(query_ids)
    if (n_out == 0L) {
        return(factor(character()))
    }

    if (length(.node) == 0L) {
        return(structure(rep.int(1L, n_out), levels = "0", class = "factor"))
    }

    ## Resolve character/factor labels BEFORE any ID compaction
    is_list <- is.list(.node)
    nms <- names(.node)
    n_groups <- length(.node)
    has_name <- if (is.null(nms)) {
        rep(FALSE, n_groups)
    } else {
        !is.na(nms) & nzchar(nms)
    }
    any_named <- any(has_name)

    raw_roots <- vector("list", n_groups)
    for (i in seq_len(n_groups)) {
        r <- if (is_list) .node[[i]] else .node[i]
        if (is.factor(r)) {
            r <- as.character(r)
        }
        if (is.character(r)) {
            ## Filter NA and "" so they never match unlabelled internal nodes
            r <- r[!is.na(r) & nzchar(r)]
            r <- if (length(r) > 0L && !is.null(label_lookup)) label_lookup(r) else integer()
        } else {
            r <- as.integer(r)
        }
        raw_roots[[i]] <- r[!is.na(r)]
    }

    ## Compact sparse, huge (e.g. NCBI TaxID), zero, or negative node IDs into 1..M
    valid_vals <- c(parent[!is.na(parent)], node[!is.na(node)], query_ids[!is.na(query_ids)])
    if (length(valid_vals) == 0L) {
        return(structure(rep.int(NA_integer_, n_out), levels = character(), class = "factor"))
    }
    min_val <- min(valid_vals)
    max_val <- if (is.null(max_id)) max(valid_vals) else max(as.integer(max_id), max(valid_vals))
    dense_limit <- max(8L * (length(node) + n_out), 4096L)

    if (min_val < 1L || max_val > dense_limit) {
        universe <- unique(valid_vals)
        parent <- match(parent, universe)
        node <- match(node, universe)
        query_ids <- match(query_ids, universe)
        max_id <- length(universe)
        roots_list <- lapply(raw_roots, function(r) {
            m <- match(r, universe)
            unique(m[!is.na(m)])
        })
    } else {
        max_id <- as.integer(max_val)
        roots_list <- lapply(raw_roots, function(r) {
            unique(r[r >= 1L & r <= max_id])
        })
    }

    has_multi_root <- any(lengths(roots_list) > 1L)
    keep <- !is.na(parent) & !is.na(node) & (parent != node)
    pk <- parent[keep]
    nk <- node[keep]

    ## Reticulate DAG (node with >1 parent) or multi-root abandon: use cycle-safe BFS
    if ((overlap == "abandon" && has_multi_root) || anyDuplicated(nk) > 0L) {
        return(.group_clade_bfs_fallback(
            node = nk, parent = pk, roots_list = roots_list,
            query_ids = query_ids, overlap = overlap, max_id = max_id,
            has_name = has_name, nms = nms, any_named = any_named
        ))
    }

    ## Fast O(log D) vectorized pointer-jumping path for trees & forests
    anc <- integer(max_id)
    anc[nk] <- pk
    active <- which(anc > 0L)
    max_steps <- as.integer(ceiling(log2(max_id + 1))) + 1L
    abandoned_out <- NULL

    if (overlap == "overwrite") {
        win <- integer(max_id)
        for (i in seq_len(n_groups)) {
            r <- roots_list[[i]]
            if (length(r)) win[r] <- i
        }
        step <- 0L
        while (length(active) > 0L && step < max_steps) {
            step <- step + 1L
            a <- anc[active]
            pa <- win[a]
            upd <- pa > win[active]
            if (any(upd)) {
                win[active[upd]] <- pa[upd]
            }
            na <- anc[a]
            anc[active] <- na
            active <- active[na > 0L]
        }
        if (length(active) > 0L) {
            ## Directed cycle detected in malformed input; fall back to cycle-safe BFS
            return(.group_clade_bfs_fallback(
                node = nk, parent = pk, roots_list = roots_list,
                query_ids = query_ids, overlap = overlap, max_id = max_id,
                has_name = has_name, nms = nms, any_named = any_named
            ))
        }
        used_groups <- lengths(roots_list) > 0L
    } else if (overlap == "origin") {
        inf_id <- n_groups + 1L
        win <- rep.int(inf_id, max_id)
        for (i in rev(seq_len(n_groups))) {
            r <- roots_list[[i]]
            if (length(r)) win[r] <- i
        }
        step <- 0L
        while (length(active) > 0L && step < max_steps) {
            step <- step + 1L
            a <- anc[active]
            pa <- win[a]
            upd <- pa < win[active]
            if (any(upd)) {
                win[active[upd]] <- pa[upd]
            }
            na <- anc[a]
            anc[active] <- na
            active <- active[na > 0L]
        }
        if (length(active) > 0L) {
            return(.group_clade_bfs_fallback(
                node = nk, parent = pk, roots_list = roots_list,
                query_ids = query_ids, overlap = overlap, max_id = max_id,
                has_name = has_name, nms = nms, any_named = any_named
            ))
        }
        win[win == inf_id] <- 0L
        used_groups <- tabulate(win, nbins = n_groups) > 0L
    } else {
        ## overlap == "abandon" (<= 1 root per group)
        inf_id <- n_groups + 1L
        win <- integer(max_id)
        first_win <- rep.int(inf_id, max_id)
        cnt <- integer(max_id)
        for (i in seq_len(n_groups)) {
            r <- roots_list[[i]]
            if (length(r)) {
                cnt[r] <- cnt[r] + 1L
                win[r] <- i
                if (first_win[r] == inf_id) first_win[r] <- i
            }
        }
        step <- 0L
        while (length(active) > 0L && step < max_steps) {
            step <- step + 1L
            a <- anc[active]
            ca <- cnt[a]
            has_ca <- ca > 0L
            if (any(has_ca)) {
                act_c <- active[has_ca]
                a_c <- a[has_ca]
                cnt[act_c] <- cnt[act_c] + ca[has_ca]
                pa <- win[a_c]
                upd_w <- pa > win[act_c]
                if (any(upd_w)) win[act_c[upd_w]] <- pa[upd_w]
                fa <- first_win[a_c]
                upd_f <- fa < first_win[act_c]
                if (any(upd_f)) first_win[act_c[upd_f]] <- fa[upd_f]
            }
            na <- anc[a]
            anc[active] <- na
            active <- active[na > 0L]
        }
        if (length(active) > 0L) {
            return(.group_clade_bfs_fallback(
                node = nk, parent = pk, roots_list = roots_list,
                query_ids = query_ids, overlap = overlap, max_id = max_id,
                has_name = has_name, nms = nms, any_named = any_named
            ))
        }
        abandoned <- cnt >= 2L
        first_win[first_win == inf_id] <- 0L
        used_groups <- tabulate(first_win, nbins = n_groups) > 0L
        win[abandoned] <- 0L
        abandoned_out <- abandoned[query_ids]
    }

    .slots_to_factor(
        win_out = win[query_ids],
        abandoned_out = abandoned_out,
        used_groups = used_groups,
        has_name = has_name,
        nms = nms,
        any_named = any_named,
        n_groups = n_groups
    )
}

#' @method groupClade tbl_tree
#' @export
groupClade.tbl_tree <- function(.data, .node,
                                group_name = "group",
                                overlap = "overwrite", ...) {

    overlap <- match.arg(overlap, c("origin", "overwrite", "abandon"))
    valid.tbl_tree(.data)
    .check_group_name(group_name)
    .data <- .prepare_tbl_group_col(.data, group_name)

    if (nrow(.data) == 0L) {
        .data[[group_name]] <- factor(character())
        return(.record_tbl_group_col(.data, group_name))
    }

    label_lookup <- function(lbl) {
        m <- match(lbl, .data$label)
        .data$node[m[!is.na(m)]]
    }
    .data[[group_name]] <- .group_clade_factor(
        parent = .data$parent,
        node = .data$node,
        .node = .node,
        query_ids = .data$node,
        overlap = overlap,
        label_lookup = label_lookup
    )
    .record_tbl_group_col(.data, group_name)
}
