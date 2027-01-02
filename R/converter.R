
#' @method as.phylo treedata
#' @export
as.phylo.treedata <- function(x, ...) {
    return(x@phylo)
}


#' @importFrom dplyr mutate
#' @importFrom ape as.phylo
#' @method as.phylo tbl_tree
#' @export
## original contributed by Bradley Jones and modified by Guangchuang Yu
as.phylo.tbl_tree <- function(x, ...) {
    valid.tbl_tree(x)
    ## Read before mutate() below rebuilds the tibble (custom attributes are
    ## dropped). "hclust_height" means branch.length holds full height
    ## differences; ape::as.hclust.phylo() expects half edge lengths
    ## (height = 2 * branching.times).
    bl_scale <- attr(x, "bl_scale")
    group_cols <- .tbl_group_names(x)
    groups <- lapply(group_cols, function(nm) x[[nm]])
    names(groups) <- group_cols

    edge <- x[, c("parent", "node")]
    i <- which(edge[,1] != 0 & edge[,1] != edge[,2])
    edge <- edge[i, ]
    if (is.null(x[["branch.length"]])) {
        edge.length <- NULL
    } else {
        edge.length <- x$branch.length[i]
    }

    if (identical(bl_scale, "hclust_height") && !is.null(edge.length)) {
        edge.length <- edge.length / 2
    }

    x %<>% mutate(isTip = ! .data$node %in% .data$parent)
    tip.label <- as.character(x$label[x$isTip])

    phylo <- list(edge = as.matrix(edge),
                  edge.length = edge.length,
                  tip.label = tip.label)

    node.label <- as.character(x$label[!x$isTip])
    if (!all(is.na(node.label))) {
        phylo$node.label <- node.label
    }
    phylo$Nnode <- sum(!x[, "isTip"])
    class(phylo) <- "phylo"

    ## as_tibble.phylo() stores root.edge in the root row's branch.length;
    ## restore it so phylo -> as_tibble -> as.phylo round-trips faithfully.
    root_row <- which(x$parent == x$node)
    if (length(root_row) == 1L && !is.null(x[["branch.length"]]) &&
        !is.na(x$branch.length[root_row])) {
        root_edge <- x$branch.length[root_row]
        if (identical(bl_scale, "hclust_height")) {
            root_edge <- root_edge / 2
        }
        phylo$root.edge <- root_edge
    }
    if (length(groups) > 0L) {
        phylo <- .set_phylo_groups(phylo, groups)
    }
    return(phylo)
}


#' @importFrom methods new
#' @method as.treedata tbl_tree
#' @export
#' @rdname as.treedata
#' @examples
#' library(ape)
#' set.seed(2017)
#' tree <- rtree(4)
#' d <- tibble(label = paste0('t', 1:4),
#'            trait = rnorm(4))
#' x <- as_tibble(tree)
#' full_join(x, d, by = 'label') %>% as.treedata
as.treedata.tbl_tree <- function(tree, ...) {
    data <- tree
    group_cols <- .tbl_group_names(data)
    res <- new("treedata", phylo = as.phylo.tbl_tree(data))
    meta <- .tidytree_get_annotation_meta(data)
    excluded <- c("parent", "branch.length", "label", "isTip",
                  "x", "y", "branch", "angle", group_cols)
    node <- if ("node" %in% colnames(data)) as.integer(data$node) else
        seq_len(nrow(data))

    data_cols <- list()
    extra_cols <- list()
    used <- character(0)
    if (nrow(meta) > 0L) {
        for (i in seq_len(nrow(meta))) {
            v <- meta$view[i]
            if (!v %in% colnames(data)) next
            orig <- meta$original[i]
            slot <- meta$slot[i]
            if (is.na(slot) || !slot %in% c("data", "extraInfo")) {
                slot <- "data"
            }
            if (slot == "extraInfo") {
                extra_cols[[orig]] <- data[[v]]
            } else {
                data_cols[[orig]] <- data[[v]]
            }
            used <- c(used, v)
        }
    }
    unknown <- setdiff(colnames(data), c(excluded, used, "node"))
    for (nm in unknown) {
        if (!nm %in% names(data_cols)) data_cols[[nm]] <- data[[nm]]
    }

    res@data <- tibble::tibble(node = node)
    for (nm in names(data_cols)) res@data[[nm]] <- data_cols[[nm]]
    if (length(extra_cols) > 0L) {
        ex <- tibble::tibble(node = node)
        for (nm in names(extra_cols)) ex[[nm]] <- extra_cols[[nm]]
        res@extraInfo <- ex
    }
    return(res)
}
