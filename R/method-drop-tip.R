##' drop.tip and keep.tip methods
##'
##' `drop.tip()` and `keep.tip()` are re-exports of the `ape` generics
##' ([ape::drop.tip()], [ape::keep.tip()]); tidytree registers S3 methods for
##' `phylo` and `treedata` objects on those generics. Trees carrying tidytree
##' grouping variables keep them through the operation; ungrouped objects
##' delegate to the original ape methods unchanged. Following the `ape`
##' generic, the first argument is named `phy`; the old `object =` form used
##' by the former tidytree S4 generics is no longer supported.
##'
##' @title drop.tip and keep.tip methods
##' @rdname drop.tip-methods
##' @param phy A treedata or phylo object
##' @param tip a vector of mode numeric or character specifying the tips to
##'   delete (`drop.tip`) or to keep (`keep.tip`)
##' @param ... additional parameters passed to [ape::drop.tip()]
##' @return updated object
##' @author Casey Dunn <http://dunnlab.org>  and Guangchuang Yu <https://guangchuangyu.github.io>
##' @examples
##' library(tidytree)
##' set.seed(123)
##' tr <- ape::rtree(6)
##' da <- data.frame(id=tip.label(tr), value = letters[seq_len(6)])
##' trda <- tr %>% dplyr::left_join(da, by = c('label'='id'))
##' tr1 <- drop.tip(tr, c("t2", "t1"))
##' tr2 <- keep.tip(tr, c("t2", "t1"))
##' @method drop.tip treedata
##' @export
drop.tip.treedata <- function(phy, tip, ...){
    params <- list(...)
    if ("interactive" %in% names(params) && params$interactive){
        message("The interactive mode is not implemented for treedata object!")
        params$interactive <- FALSE
    }
    res <- build_new_labels(tree=phy)
    tree <- res$tree
    old_and_new <- res$node2old_new_lab
    if(is.character(tip)){
        tip <- old_and_new[old_and_new$old %in% tip, "new"] %>% unlist(use.names=FALSE)
    }
    ## No tips to drop: ape::drop.tip() returns its input unchanged. Return
    ## the treedata as-is instead of rebuilding it (which would renumber
    ## nodes, reorder edges and lose phylo attributes).
    if (length(tip) == 0L) return(phy)
    params$phy <- tree
    params$tip <- tip
    new_tree <- do.call(ape::drop.tip, params)

    if (is.null(new_tree)){
        return(new_tree)
    }
    
    trans_node_data <- old_new_node_mapping(tree, new_tree)
    phy@phylo <- build_new_tree(tree=new_tree, node2old_new_lab=old_and_new,
                                   template = phy@phylo,
                                   node_map = trans_node_data)

    update_data <- function(data, trans_node_data) {
        data <- data[match(trans_node_data$old, data$node),]
        data$node <- trans_node_data$new
        return(data)    
    }

    if (nrow(phy@data) > 0) {
        phy@data <- update_data(phy@data, trans_node_data)
    }

    if (nrow(phy@extraInfo) > 0) {
        phy@extraInfo <- update_data(phy@extraInfo, trans_node_data)
    }
    return (phy)
}

## drop.tip for a grouped phylo: rename labels positionally, prune with
## ape::drop.tip, restore labels, and remap node-length attributes (the
## `.tidytree_groups` store and its mirrors) onto the new node numbering.
## Mirrors drop.tip.treedata() minus the @data/@extraInfo updates.
.drop_tip_grouped_phylo <- function(object, tip, ...) {
    params <- list(...)
    if ("interactive" %in% names(params) && params$interactive){
        message("The interactive mode is not implemented for phylo object!")
        params$interactive <- FALSE
    }
    res <- build_new_labels(tree = object)
    tree <- res$tree
    old_and_new <- res$node2old_new_lab
    if(is.character(tip)){
        tip <- old_and_new[old_and_new$old %in% tip, "new"] %>% unlist(use.names=FALSE)
    }
    if (length(tip) == 0L) return(object)
    params$phy <- tree
    params$tip <- tip
    new_tree <- do.call(ape::drop.tip, params)

    if (is.null(new_tree)){
        return(new_tree)
    }

    trans_node_data <- old_new_node_mapping(tree, new_tree)
    build_new_tree(tree = new_tree, node2old_new_lab = old_and_new,
                   template = object, node_map = trans_node_data)
}

##' @method drop.tip phylo
##' @rdname drop.tip-methods
##' @export
drop.tip.phylo <- function(phy, tip, ...) {
    if (length(.phylo_group_names(phy)) == 0L) {
        return(.ape_drop_tip_phylo(phy, tip, ...))
    }
    .drop_tip_grouped_phylo(phy, tip, ...)
}

##' @method keep.tip treedata
##' @rdname drop.tip-methods
##' @export
keep.tip.treedata <- function(phy, tip, ...) {
    .internal.keep.tip(phy, tip, ...)
}

##' @method keep.tip phylo
##' @rdname drop.tip-methods
##' @export
keep.tip.phylo <- function(phy, tip, ...) {
    .internal.keep.tip(phy, tip, ...)
}

.internal.keep.tip <- function(object, tip, ...){
    if (inherits(object, 'treedata')){
       tip.label <- object@phylo$tip.label
    }
    if (inherits(object, 'phylo')){
       tip.label <- object$tip.label
    }
    Ntip <- length(tip.label)
    if (is.character(tip)) {
        idx <- match(tip, tip.label)
        if (anyNA(idx)) {
            cli::cli_abort(
              "unmatched {.var tip} label/labels was/were found in the {.class object} object.",
              "Considering remove the it/them: ",
              paste(tip[is.na(idx)], collapse = " ")
            )
        }
        tip <- idx
    }else{
        out.of.range <- tip > Ntip
        if (any(out.of.range)) {
            cli::cli_warn("some tip numbers were larger than the number of tips: they were ignored")
            tip <- tip[!out.of.range]
        }
    }
    toDrop <- setdiff(1:Ntip, tip)
    drop.tip(object, toDrop, ...)
}

##' ape's original `drop.tip.phylo` method, fetched by name so the ungrouped
##' path does not redispatch into `drop.tip.phylo()` itself (which would
##' recurse). The binding lives in ape's namespace and is unaffected by S3
##' method registration.
##' @noRd
.ape_drop_tip_phylo <- function(object, tip, ...) {
    get("drop.tip.phylo", envir = asNamespace("ape"), inherits = FALSE)(
        object, tip, ...)
}
