#' @method groupOTU tbl_tree
#' @export
#' @importFrom methods is
groupOTU.tbl_tree <- function(.data, .node,
                              group_name = "group",
                              ...) {
    valid.tbl_tree(.data)
    .check_group_name(group_name)
    .data <- .prepare_tbl_group_col(.data, group_name)
    if ( is(.node, "list") ) {
        for (i in seq_along(.node)) {
            .data <- .groupOTU.tbl_tree_item(.data, .node[[i]],
                                            names(.node)[i],
                                            group_name = group_name,
                                            ...)
        }
    } else {
        .data <- .groupOTU.tbl_tree_item(.data, .node,
                                        group_name = group_name,
                                        ...)
    }

    if (is.null(.data[[group_name]])) {
        .data[[group_name]] <- rep(0, nrow(.data))
    }
    gv <- .data[[group_name]]
    gv[is.na(gv)] <- 0
    rn <- .rootnode_id.tbl_tree(.data)
    if (!is.na(rn)) {
        rpos <- match(rn, .data$node)
        if (sum(gv == gv[rpos]) == 1) {
            ## only root node is not classified as a group
            gv[rpos] <- NA
        }
    }
    .data[[group_name]] <- factor(gv)
    .record_tbl_group_col(.data, group_name)
}

## Root node ID for tbl_tree, including filtered/sparse tables whose root
## self-loop row has been removed.
.rootnode_id.tbl_tree <- function(.data) {
    rn <- rootnode(.data)$node
    if (length(rn) == 1L && !is.na(rn)) return(rn)
    ## Filtered/sparse table without the root self-loop row: the root is the
    ## node present in the table whose parent is not itself present.
    cand <- .data$node[!is.na(.data$parent) & !.data$parent %in% .data$node]
    if (length(cand) == 1L) return(cand)
    NA_integer_
}

#' @noRd
#' @importFrom dplyr group_by
#' @keywords internal 
.groupOTU.tbl_tree_item <- function(.data, .node,
                                   focus_label = NULL,
                                   group_name,
                                   overlap="overwrite",
                                   connect = FALSE) {

    ## see https://groups.google.com/d/msg/bioc-ggtree/Q4LnwoTf1DM/yEe95OFfCwAJ
    ## for connect parameter

    overlap <- match.arg(overlap, c("origin", "overwrite", "abandon"))

    focus <- .node
    if (is.character(focus)) {
        focus <- dplyr::filter(.data, .data$label %in% .node)$node
    }

    n <- nrow(.data)
    node_ids <- .data$node

    if (is.null(.data[[group_name]])) {
        foc <- rep(0, n)
    } else {
        foc <- .data[[group_name]]
    }

    g <- max(suppressWarnings(as.numeric(foc)), na.rm=TRUE) + 1
    if (is.null(focus_label)) {
        focus_label <- g
    }
    if (length(focus) == 0L) {
        .data[[group_name]] <- foc
        return(.data)
    }

    anc <- lapply(focus, function(.node) sort(ancestor(.data, .node)$node))
    ll <- min(sapply(anc, length))
    i <- 2L
    repeat {
        if ( i > ll) {
            break
        }

        x <- unique(unlist(lapply(anc, "[", i)))
        if (length(x) != 1)
            break
        i <- i + 1L
    }
    d <- -(1:(i - 1L))
    x <- unique(unlist(lapply(anc, function(x) x[d])))
    hit <- unique(c(anc[[1]][i-1L], x, focus))
    ## `foc` is row-aligned, while `hit` holds node IDs: translate once.
    hit_idx <- match(hit, node_ids)
    hit_idx <- hit_idx[!is.na(hit_idx)]

    if (overlap == "origin") {
        sn_idx <- hit_idx[is.na(foc[hit_idx]) | foc[hit_idx] == 0]
    } else if (overlap == "abandon") {
        idx <- !is.na(foc[hit_idx]) & foc[hit_idx] != 0
        foc[hit_idx[idx]] <- NA
        sn_idx <- hit_idx[!idx]
    } else {
        sn_idx <- hit_idx
    }

    if (length(sn_idx) > 0 && connect) {
        sn <- node_ids[sn_idx]
        y <- dplyr::filter(.data, .data$node %in% sn) %>%
             group_by(.data$parent) %>%
             summarize(degree = length(.data$node))
        if ( sum(y$degree > 1) == 1 ) {
            sn <- focus
            sn_idx <- match(sn, node_ids)
            sn_idx <- sn_idx[!is.na(sn_idx)]
        }
    }

    if (length(sn_idx)) {
        foc[sn_idx] <- focus_label
    }

    .data[[group_name]] <- foc
    return(.data)
}
