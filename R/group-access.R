## Shared helpers for the grouping access API. `phylo` stores groups in the
## fixed `.tidytree_groups` list and keeps a safe legacy attribute mirror.
## `tbl_tree` records grouping columns and annotation provenance as attributes.

.tidytree_groups_attr <- ".tidytree_groups"
.tidytree_group_mirrors_attr <- ".tidytree_group_mirrors"
.tidytree_annotation_meta_attr <- ".tidytree_annotation_meta"

.has_group_marker <- function(x) {
    !is.null(attr(x, ".tidytree_group_cols", exact = TRUE))
}

.group_marker_names <- function(x) {
    nm <- attr(x, ".tidytree_group_cols", exact = TRUE)
    if (is.null(nm)) character(0) else as.character(nm)
}

.set_group_marker <- function(x, names) {
    attr(x, ".tidytree_group_cols") <- unique(as.character(names))
    x
}

.group_mirror_names <- function(x) {
    nm <- attr(x, .tidytree_group_mirrors_attr, exact = TRUE)
    if (is.null(nm)) character(0) else as.character(nm)
}

.has_group_store <- function(x) {
    is.list(attr(x, .tidytree_groups_attr, exact = TRUE))
}

.group_store <- function(x) {
    s <- attr(x, .tidytree_groups_attr, exact = TRUE)
    if (is.list(s)) s else list()
}

.phylo_group_names <- function(phy) {
    n <- ape::Nnode(phy, internal.only = FALSE)
    store <- attr(phy, .tidytree_groups_attr, exact = TRUE)
    if (is.list(store)) {
        nm <- names(store)
        if (is.null(nm)) return(character(0))
        ok <- vapply(store, function(v) {
            is.factor(v) && length(v) == n
        }, logical(1))
        return(nm[ok])
    }
    if (.has_group_marker(phy)) {
        nm <- intersect(.group_marker_names(phy), .group_attr_names(phy, n))
        return(nm[vapply(nm, function(nm_i) {
            is.factor(attr(phy, nm_i, exact = TRUE))
        }, logical(1))])
    }
    val <- attr(phy, "group", exact = TRUE)
    if (is.factor(val) && length(val) == n) "group" else character(0)
}

.phylo_group_value <- function(phy, name) {
    store <- attr(phy, .tidytree_groups_attr, exact = TRUE)
    if (is.list(store) && name %in% names(store)) {
        return(store[[name]])
    }
    if (name %in% .phylo_group_names(phy)) {
        return(attr(phy, name, exact = TRUE))
    }
    NULL
}

.write_phylo_group <- function(phy, name, value, mirror = TRUE) {
    old_store <- attr(phy, .tidytree_groups_attr, exact = TRUE)
    old_groups <- .phylo_group_names(phy)
    old_mirrors <- .group_mirror_names(phy)
    old_legacy <- if (!is.list(old_store)) old_groups else character(0)

    groups <- if (is.list(old_store)) old_store else list()
    if (!is.list(old_store)) {
        for (g in old_groups) {
            v <- attr(phy, g, exact = TRUE)
            if (!is.null(v)) groups[[g]] <- v
        }
    }
    groups[[name]] <- value
    attr(phy, .tidytree_groups_attr) <- groups

    mirrors <- old_mirrors
    if (mirror) {
        cur <- attr(phy, name, exact = TRUE)
        safe <- is.null(cur) || name %in% old_mirrors || name %in% old_legacy
        if (safe) {
            attr(phy, name) <- value
            mirrors <- unique(c(mirrors, name))
        } else {
            mirrors <- setdiff(mirrors, name)
        }
    }
    attr(phy, .tidytree_group_mirrors_attr) <- unique(mirrors)
    attr(phy, ".tidytree_group_cols") <- names(groups)
    phy
}

.set_phylo_groups <- function(phy, groups) {
    old_store <- attr(phy, .tidytree_groups_attr, exact = TRUE)
    old_groups <- .phylo_group_names(phy)
    old_mirrors <- .group_mirror_names(phy)
    old_legacy <- if (!is.list(old_store)) old_groups else character(0)

    for (nm in setdiff(old_mirrors, names(groups))) {
        attr(phy, nm) <- NULL
    }
    for (nm in setdiff(old_legacy, names(groups))) {
        attr(phy, nm) <- NULL
    }
    attr(phy, .tidytree_groups_attr) <- if (length(groups)) groups else list()

    mirrors <- character(0)
    for (nm in names(groups)) {
        cur <- attr(phy, nm, exact = TRUE)
        safe <- is.null(cur) || nm %in% old_mirrors || nm %in% old_legacy
        if (safe) {
            attr(phy, nm) <- groups[[nm]]
            mirrors <- c(mirrors, nm)
        }
    }
    attr(phy, .tidytree_group_mirrors_attr) <- unique(mirrors)
    attr(phy, ".tidytree_group_cols") <- names(groups)
    phy
}

.tbl_group_names <- function(x) {
    if (!.has_group_marker(x)) return(character(0))
    nm <- setdiff(intersect(.group_marker_names(x), colnames(x)),
                  .tidytree_structural_cols)
    nm[vapply(nm, function(col) is.factor(x[[col]]), logical(1))]
}

.object_group_names <- function(x) {
    if (inherits(x, "treedata")) return(.phylo_group_names(x@phylo))
    if (inherits(x, "phylo")) return(.phylo_group_names(x))
    if (inherits(x, "tbl_tree")) return(.tbl_group_names(x))
    stop("unsupported object class: ", paste(class(x), collapse = "/"),
         call. = FALSE)
}

.tidytree_empty_annotation_meta <- function() {
    tibble::tibble(view = character(), original = character(), slot = character())
}

.tidytree_get_annotation_meta <- function(x) {
    meta <- attr(x, .tidytree_annotation_meta_attr, exact = TRUE)
    if (!is.data.frame(meta) ||
        !all(c("view", "original", "slot") %in% names(meta))) {
        return(.tidytree_empty_annotation_meta())
    }
    tibble::as_tibble(meta[, c("view", "original", "slot"), drop = FALSE])
}

.tidytree_set_annotation_meta <- function(x, meta) {
    if (is.null(meta) || nrow(meta) == 0L) {
        attr(x, .tidytree_annotation_meta_attr) <- NULL
    } else {
        attr(x, .tidytree_annotation_meta_attr) <-
            tibble::as_tibble(meta[, c("view", "original", "slot"), drop = FALSE])
    }
    x
}

.restore_tbl_provenance <- function(x, group_cols, meta, map = NULL) {
    if (!inherits(x, "tbl_tree")) return(x)
    if (!is.null(map)) {
        mapped_groups <- unname(map[group_cols])
        group_cols <- mapped_groups[!is.na(mapped_groups)]
        if (nrow(meta) > 0L) {
            meta$view <- unname(map[meta$view])
            meta <- meta[!is.na(meta$view), , drop = FALSE]
        }
    }
    group_cols <- intersect(group_cols, colnames(x))
    if (length(group_cols) > 0L) {
        attr(x, ".tidytree_group_cols") <- group_cols
    } else {
        attr(x, ".tidytree_group_cols") <- NULL
    }
    if (nrow(meta) > 0L) {
        meta <- meta[meta$view %in% colnames(x), , drop = FALSE]
    }
    .tidytree_set_annotation_meta(x, meta)
}

#' List grouping variables
#'
#' Return the names of grouping variables associated with a tree or tidy tree
#' table. Explicitly recorded groups are preferred. For unmarked `phylo` and
#' `treedata` objects only a node-length factor named `group` is recognised as
#' a legacy group; unmarked `tbl_tree` objects never infer groups from columns.
#' Stale markers that are not factor columns or that name structural fields are
#' ignored.
#'
#' @param x A `phylo`, `treedata`, or `tbl_tree` object.
#' @return A character vector of grouping variable names.
#' @export
group_names <- function(x) {
    .object_group_names(x)
}

#' Extract one grouping variable
#'
#' @param x A `phylo`, `treedata`, or `tbl_tree` object.
#' @param name A single grouping variable name.
#' @return A factor vector in tree node order or table row order.
#' @export
get_group <- function(x, name) {
    if (missing(name)) {
        stop("`name` must be supplied", call. = FALSE)
    }
    if (!is.character(name) || length(name) != 1L ||
        is.na(name) || !nzchar(name)) {
        stop("`name` must be a single non-empty character string",
             call. = FALSE)
    }
    available <- group_names(x)
    if (!name %in% available) {
        stop("group '", name, "' not found", call. = FALSE)
    }
    if (inherits(x, "treedata")) {
        return(.phylo_group_value(x@phylo, name))
    }
    if (inherits(x, "phylo")) {
        return(.phylo_group_value(x, name))
    }
    if (inherits(x, "tbl_tree")) {
        return(x[[name]])
    }
    stop("unsupported object class: ", paste(class(x), collapse = "/"),
         call. = FALSE)
}

#' Get all grouping variables
#'
#' @param x A `phylo`, `treedata`, or `tbl_tree` object.
#' @return A tibble with a `node` column and one column per grouping variable.
#'   Tree objects are ordered by node number; tidy tree tables keep their
#'   current row order. With no groups, only the `node` column is returned.
#' @export
get_groups <- function(x) {
    nms <- group_names(x)
    if (inherits(x, "tbl_tree")) {
        node <- if ("node" %in% colnames(x)) x[["node"]] else seq_len(nrow(x))
        out <- tibble::tibble(node = node)
        for (nm in nms) out[[nm]] <- x[[nm]]
        return(out)
    }
    phy <- if (inherits(x, "treedata")) x@phylo else x
    n <- ape::Nnode(phy, internal.only = FALSE)
    out <- tibble::tibble(node = seq_len(n))
    for (nm in nms) out[[nm]] <- .phylo_group_value(phy, nm)
    out
}

.drop_group_targets <- function(available, name) {
    if (is.null(name)) return(available)
    if (!is.character(name) || length(name) < 1L ||
        anyNA(name) || any(!nzchar(name))) {
        stop("`name` must be a non-empty character vector", call. = FALSE)
    }
    absent <- setdiff(name, available)
    if (length(absent) > 0L) {
        stop("group(s) not found: ", paste(absent, collapse = ", "),
             call. = FALSE)
    }
    unique(name)
}

#' Drop one or all grouping variables
#'
#' Removing a grouping variable does not remove user annotations. When `name`
#' is omitted or `NULL`, all recognised groups are dropped. Unmarked `tbl_tree`
#' columns are treated as user data, even if named `group` and a factor.
#'
#' @param x A `phylo`, `treedata`, or `tbl_tree` object.
#' @param name A grouping variable name, or `NULL` to drop all groups.
#' @return The input object with the selected grouping variables removed.
#' @export
drop_group <- function(x, name = NULL) {
    if (inherits(x, "treedata")) {
        x@phylo <- drop_group(x@phylo, name = name)
        return(x)
    }
    if (inherits(x, "phylo")) {
        available <- .phylo_group_names(x)
        targets <- .drop_group_targets(available, name)
        store <- attr(x, .tidytree_groups_attr, exact = TRUE)
        if (is.list(store)) {
            store <- store[setdiff(names(store), targets)]
            attr(x, .tidytree_groups_attr) <- store
            mirrors <- .group_mirror_names(x)
            for (nm in intersect(targets, mirrors)) attr(x, nm) <- NULL
            attr(x, .tidytree_group_mirrors_attr) <-
                intersect(setdiff(mirrors, targets), names(store))
            attr(x, ".tidytree_group_cols") <- names(store)
        } else {
            had_marker <- .has_group_marker(x)
            for (nm in targets) attr(x, nm) <- NULL
            attr(x, .tidytree_group_mirrors_attr) <-
                setdiff(.group_mirror_names(x), targets)
            marker <- setdiff(.group_marker_names(x), targets)
            if (length(marker) > 0L || had_marker) {
                attr(x, ".tidytree_group_cols") <- marker
            } else {
                attr(x, ".tidytree_group_cols") <- NULL
            }
        }
        return(x)
    }
    if (inherits(x, "tbl_tree")) {
        available <- .tbl_group_names(x)
        targets <- .drop_group_targets(available, name)
        had_marker <- .has_group_marker(x)
        for (nm in targets) x[[nm]] <- NULL
        marker <- intersect(setdiff(.group_marker_names(x), targets), colnames(x))
        if (length(marker) > 0L || had_marker) {
            attr(x, ".tidytree_group_cols") <- marker
        } else {
            attr(x, ".tidytree_group_cols") <- NULL
        }
        meta <- .tidytree_get_annotation_meta(x)
        if (nrow(meta) > 0L) {
            meta <- meta[meta$view %in% colnames(x), , drop = FALSE]
        }
        x <- .tidytree_set_annotation_meta(x, meta)
        return(x)
    }
    stop("unsupported object class: ", paste(class(x), collapse = "/"),
         call. = FALSE)
}
