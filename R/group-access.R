## Shared helpers for the grouping access API. The explicit marker is stored
## as `.tidytree_group_cols` on both phylo and tbl_tree objects: on a phylo
## object it records attribute names, and on a tbl_tree it records column
## names. Objects without a marker only recognise the legacy node-length
## factor named `group`.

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

.phylo_group_names <- function(phy) {
    n <- ape::Nnode(phy, internal.only = FALSE)
    if (.has_group_marker(phy)) {
        nm <- intersect(.group_marker_names(phy),
                        .group_attr_names(phy, n))
        return(nm[vapply(nm, function(nm_i) {
            is.factor(attr(phy, nm_i, exact = TRUE))
        }, logical(1))])
    }
    val <- attr(phy, "group", exact = TRUE)
    if (is.factor(val) && length(val) == n) "group" else character(0)
}

.tbl_group_names <- function(x) {
    if (!.has_group_marker(x)) return(character(0))
    nm <- setdiff(intersect(.group_marker_names(x), colnames(x)),
                  c("node", "parent", "label", "branch.length", "isTip"))
    nm[vapply(nm, function(col) is.factor(x[[col]]), logical(1))]
}

.object_group_names <- function(x) {
    if (inherits(x, "treedata")) return(.phylo_group_names(x@phylo))
    if (inherits(x, "phylo")) return(.phylo_group_names(x))
    if (inherits(x, "tbl_tree")) return(.tbl_group_names(x))
    stop("unsupported object class: ", paste(class(x), collapse = "/"),
         call. = FALSE)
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
        return(attr(x@phylo, name, exact = TRUE))
    }
    if (inherits(x, "phylo")) {
        return(attr(x, name, exact = TRUE))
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
    for (nm in nms) out[[nm]] <- attr(phy, nm, exact = TRUE)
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
        for (nm in targets) attr(x, nm) <- NULL
        if (.has_group_marker(x)) {
            x <- .set_group_marker(x, .phylo_group_names(x))
        }
        return(x)
    }
    if (inherits(x, "tbl_tree")) {
        available <- .tbl_group_names(x)
        targets <- .drop_group_targets(available, name)
        for (nm in targets) x[[nm]] <- NULL
        if (.has_group_marker(x)) {
            x <- .set_group_marker(x, .tbl_group_names(x))
        }
        return(x)
    }
    stop("unsupported object class: ", paste(class(x), collapse = "/"),
         call. = FALSE)
}
