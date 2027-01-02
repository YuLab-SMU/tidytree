
#' @importFrom ape which.edge
gfocus <- function(phy, focus, group_name, focus_label=NULL,
                   overlap="overwrite", connect = FALSE) {

    ## see https://goo.gl/VMMVhi for connect parameter

    overlap <- match.arg(overlap, c("origin", "overwrite", "abandon"))
    .check_group_name(group_name)

    if (is.factor(focus)) {
        focus <- as.character(focus)
    }

    if (is.character(focus)) {
        focus <- which(phy$tip.label %in% focus)
    }

    n <- getNodeNum(phy)
    foc <- .phylo_group_value(phy, group_name)
    if (is.null(foc)) {
        foc <- rep(0, n)
    } else if (is.factor(foc)) {
        foc <- as.character(foc)
    }
    i <- max(suppressWarnings(as.numeric(foc)), na.rm=TRUE) + 1
    if (is.null(focus_label)) {
        focus_label <- i
    }

    induced_edge <- phy$edge[which.edge(phy, focus),]

    hit <- unique(as.vector(induced_edge))
    if (overlap == "origin") {
        sn <- hit[is.na(foc[hit]) | foc[hit] == 0]
    } else if (overlap == "abandon") {
        idx <- !is.na(foc[hit]) & foc[hit] != 0
        foc[hit[idx]] <- NA
        sn <- hit[!idx]
    } else {
        sn <- hit
    }

    if (length(sn) > 0 && connect) {
        if (sum(table(induced_edge[,1]) > 1) == 1) {
            sn <- focus
        }
    }

    if (length(sn) > 0) {
        foc[sn] <- focus_label
    }

    .write_phylo_group(phy, group_name, foc, mirror = FALSE)
}

#' @method groupOTU phylo
#' @export
groupOTU.phylo <- function(.data, .node, group_name="group", ...) {
    phy <- .data
    focus <- .node
    existing_groups <- group_names(phy)
    if (group_name %in% existing_groups) {
        phy <- drop_group(phy, group_name)
    }
    if ( is(focus, "list") ) {
        for (i in seq_along(focus)) {
            phy <- gfocus(phy, focus[[i]], group_name, names(focus)[i], ...)
        }
    } else {
        phy <- gfocus(phy, focus, group_name, ...)
    }
    res <- .phylo_group_value(phy, group_name)
    if (is.null(res)) res <- rep(0, getNodeNum(phy))
    res[is.na(res)] <- 0
    .write_phylo_group(phy, group_name, factor(res), mirror = TRUE)
}

#' @method groupOTU treedata
#' @export
groupOTU.treedata <- function(.data, .node, group_name = "group", ...) {
    .data@phylo <- groupOTU(as.phylo(.data), .node, group_name, ...)
    return(.data)
}


#' calculate total number of nodes
#'
#'
#' @title getNodeNum
#' @param tree tree object
#' @return number
#' @export
#' @examples
#' getNodeNum(rtree(30))
#' @author Guangchuang Yu
getNodeNum <- function(tree) {
    Nnode(tree, internal.only=FALSE)
}
