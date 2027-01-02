#' @rdname drop.tip-methods
#' @aliases drop.tip,treedata
#' @exportMethod drop.tip
#' @author Casey Dunn <http://dunnlab.org>  and Guangchuang Yu <https://guangchuangyu.github.io>
#' @examples
#' library(tidytree)
#' set.seed(123)
#' tr <- ape::rtree(6)
#' da <- data.frame(id=tip.label(tr), value = letters[seq_len(6)])
#' trda <- tr %>% dplyr::left_join(da, by = c('label'='id'))
#' tr1 <- drop.tip(tr, c("t2", "t1"))
#' tr2 <- keep.tip(tr, c("t2", "t1"))
setMethod("drop.tip", signature(object="treedata"),
          function(object, tip, ...) {
              drop.tip.treedata(object, tip, ...)
          })

drop.tip.treedata <- function(object, tip, ...){
    params <- list(...)
    if ("interactive" %in% names(params) && params$interactive){
        message("The interactive mode is not implemented for treedata object!")
        params$interactive <- FALSE
    }
    res <- build_new_labels(tree=object)
    tree <- res$tree
    old_and_new <- res$node2old_new_lab
    if(is.character(tip)){
        tip <- old_and_new[old_and_new$old %in% tip, "new"] %>% unlist(use.names=FALSE)
    }
    params$phy <- tree
    params$tip <- tip
    new_tree <- do.call(ape::drop.tip, params)

    if (is.null(new_tree)){
        return(new_tree)
    }
    
    trans_node_data <- old_new_node_mapping(tree, new_tree)
    object@phylo <- build_new_tree(tree=new_tree, node2old_new_lab=old_and_new,
                                   template = object@phylo,
                                   node_map = trans_node_data)

    update_data <- function(data, trans_node_data) {
        data <- data[match(trans_node_data$old, data$node),]
        data$node <- trans_node_data$new
        return(data)    
    }

    if (nrow(object@data) > 0) {
        object@data <- update_data(object@data, trans_node_data)
    }

    if (nrow(object@extraInfo) > 0) {
        object@extraInfo <- update_data(object@extraInfo, trans_node_data)
    }
    return (object)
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

#' @rdname drop.tip-methods
#' @exportMethod drop.tip
#' @aliases drop.tip,phylo
#' @source
#' drop.tip for phylo object is a wrapper method of ape::drop.tip
#' from the ape package. The documentation you should
#' read for the drop.tip function can be found here: [ape::drop.tip()]
#' @seealso
#' [ape::drop.tip()]
setMethod("drop.tip", signature(object="phylo"),
          function(object, tip, ...){
              if (length(.phylo_group_names(object)) == 0L) {
                  return(ape::drop.tip(object, tip, ...))
              }
              .drop_tip_grouped_phylo(object, tip, ...)
          })

#' @rdname drop.tip-methods
#' @export
setMethod("keep.tip", signature(object = 'treedata'),
          function(object, tip, ...){
     .internal.keep.tip(object, tip, ...)  
  }
)

#' @rdname drop.tip-methods 
#' @export
setMethod('keep.tip', signature(object = 'phylo'),
  function(object, tip, ...){
    .internal.keep.tip(object, tip, ...)
})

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
