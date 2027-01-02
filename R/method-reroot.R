old_new_node_mapping <- function(oldtree, newtree){
    treelab1 <- oldtree %>% 
                as_tibble() %>%
                dplyr::select(c("node", "label"))
    treelab2 <- newtree %>% 
                as_tibble() %>%
                dplyr::select(c("node", "label"))
    node_map <- dplyr::inner_join(treelab1, treelab2, by="label") %>%
                dplyr::select(c("node.x", "node.y")) %>%
                dplyr::rename(c(old="node.x", new="node.y"))
    return(node_map)
}

# #' re-root a tree
# #'
# #'
# #' @title root
# #' @rdname root-method
# #' @param phy tree object
# #' @param outgroup a vector of mode numeric or character specifying the new outgroup
# #' @param node node to reroot
# #' @param edgelabel a logical value specifying whether to treat node labels as 
# #' edge labels and thus eventually switching them so that they are associated 
# #' with the correct edges.
# #' @param ... additional parameters passed to ape::root.phylo
# #' @return rerooted tree
# #' @importFrom ape root
# #' @method root phylo
# #' @export
# #' @author Guangchuang Yu
# 
# root.phylo <- function(phy, outgroup, node = NULL, edgelabel = TRUE, ...){
#     tree <- ape::root.phylo(phy, outgroup = outgroup, node = node,
#                             edgelabel = edgelabel, ...)
# 
#     attr(tree, "reroot") <- TRUE
#     node_map <- reroot_node_mapping(phy, tree)
#     attr(tree, "node_map") <- node_map
#     return(tree)
# }


#' re-root a tree
#'
#' @title root
#' @rdname root-method
#' @param phy tree object
#' @param outgroup a vector of mode numeric or character specifying the new outgroup
#' @param node node to reroot
#' @param edgelabel a logical value specifying whether to treat node labels as
#' edge labels and thus eventually switching them so that they are associated
#' with the correct edges.
#' @param ... additional parameters passed to ape::root.phylo
#' @return rerooted treedata
#' @method root treedata
#' @export

root.treedata <- function(phy, outgroup, node = NULL, edgelabel = TRUE, ...){
    if (!missing(outgroup) && is.character(outgroup)){
        outgroup <- match(outgroup, phy@phylo$tip.label)
        if (anyNA(outgroup)) {
            stop("specified outgroup not in labels of the tree", call. = FALSE)
        }
    }
    if (!edgelabel){
    ## warning message
        message("The use of this method may cause some node data to become incorrect (e.g. bootstrap values) if 'edgelabel' is FALSE.")
    }
    #object <- phy
    # generate node old label and new label map table.
    res <- build_new_labels(tree=phy)
    tree <- res$tree
    node2oldnewlab <- res$node2old_new_lab
    # reroot tree; call ape::root.phylo directly so this does not dispatch
    # back into root.phylo() (which would repeat the label dance below)
    re_tree <- ape::root.phylo(tree, outgroup = outgroup, node = node,
                 edgelabel = edgelabel, ...)
    
    node_map <- old_new_node_mapping(tree, re_tree)
    n.tips <- Ntip(re_tree)
    
    # replace new label with old label; template must be the original phylo
    # (phy@phylo), not the scratch `tree` — build_new_labels() strips the
    # grouping attributes from the scratch copy, and they are restored here
    # by remapping them from the template.
    phy@phylo <- build_new_tree(tree=re_tree, node2old_new_lab=node2oldnewlab,
                                template = phy@phylo, node_map = node_map)

    # update data or extraInfo function
    update_data <- function(data, node_map) {
        cn <- colnames(data)
        cn <- cn[cn != "node"]
        data <- dplyr::inner_join(data, node_map, by=c("node"="old")) %>%
                dplyr::select(c("new", cn)) %>% 
                dplyr::rename(node=.data$new)

        # clear root data
        root <- data$node == (n.tips + 1)
        data[root,] <- NA
        data[root,'node'] <- n.tips + 1
        return(data)
    }
    if (nrow(phy@data) > 0) {
        phy@data <- update_data(phy@data, node_map)
    }    
    if (nrow(phy@extraInfo) > 0){
        phy@extraInfo <- update_data(phy@extraInfo, node_map)
    }

    return(phy)
}


#' re-root a phylo tree
#'
#' Grouped `phylo` objects keep their grouping variables: labels are renamed
#' positionally, the tree is rerooted, labels are restored, and node-length
#' attributes (including the `.tidytree_groups` store and its mirrors) are
#' remapped onto the new node numbering. Ungrouped trees delegate to
#' `ape::root.phylo()` unchanged.
#'
#' @title root
#' @rdname root-method
#' @param phy tree object
#' @param outgroup a vector of mode numeric or character specifying the new outgroup
#' @param node node to reroot
#' @param edgelabel a logical value specifying whether to treat node labels as
#' edge labels and thus eventually switching them so that they are associated
#' with the correct edges.
#' @param ... additional parameters passed to ape::root.phylo
#' @return rerooted phylo
#' @method root phylo
#' @export
root.phylo <- function(phy, outgroup, node = NULL, edgelabel = FALSE, ...) {
    if (length(.phylo_group_names(phy)) == 0L) {
        ## Delegate unchanged: `ape::root.phylo()` defaults to
        ## edgelabel = FALSE, so only pass it when the caller supplied it.
        if (missing(edgelabel)) {
            return(ape::root.phylo(phy, outgroup = outgroup, node = node, ...))
        }
        return(ape::root.phylo(phy, outgroup = outgroup, node = node,
                               edgelabel = edgelabel, ...))
    }
    ## The label dance below maps node labels back through edges, so grouped
    ## trees keep the historical edgelabel = TRUE default.
    edgelabel <- if (missing(edgelabel)) TRUE else edgelabel
    if (!missing(outgroup) && is.character(outgroup)) {
        outgroup <- match(outgroup, phy$tip.label)
        if (anyNA(outgroup)) {
            stop("specified outgroup not in labels of the tree", call. = FALSE)
        }
    }
    res <- build_new_labels(tree = phy)
    tree <- res$tree
    node2oldnewlab <- res$node2old_new_lab
    re_tree <- ape::root.phylo(tree, outgroup = outgroup, node = node,
                 edgelabel = edgelabel, ...)
    node_map <- old_new_node_mapping(tree, re_tree)
    build_new_tree(tree = re_tree, node2old_new_lab = node2oldnewlab,
                   template = phy, node_map = node_map)
}


## reroot_node_mapping <- function(tree, tree2) {
##     root <- rootnode(tree)
## 
## 
##     node_map <- data.frame(from=1:getNodeNum(tree), to=NA, visited=FALSE)
##     node_map[1:Ntip(tree), 2] <- match(tree$tip.label, tree2$tip.label)
##     node_map[1:Ntip(tree), 3] <- TRUE
## 
##     node_map[root, 2] <- root
##     node_map[root, 3] <- TRUE
## 
##     node <- rev(tree$edge[,2])
##     for (k in node) {
##         ##ip <- getParent(tree, k)
##         ip <- parent(tree, k)
##         if (node_map[ip, "visited"])
##             next
## 
##         ## cc <- getChild(tree, ip)
##         cc <- child(tree, ip)
##         node2 <- node_map[cc,2]
##         if (anyNA(node2)) {
##             node <- c(node, k)
##             next
##         }
## 
##         ## to <- unique(sapply(node2, getParent, tr=tree2))
##         to <- unique(sapply(node2, parent, .data=tree2))
##         to <- to[! to %in% node_map[,2]]
##         node_map[ip, 2] <- to
##         node_map[ip, 3] <- TRUE
##     }
##     node_map <- node_map[, -3]
##     return(node_map)
## }
## 
## 
## #' re-root a tree
## #'
## #' 
## #' @title root
## #' @rdname root-method
## #' @param phy tree object
## #' @param outgroup a vector of mode numeric or character specifying the new outgroup
## #' @param node node to reroot
## #' @param resolve.root a logical specifying whether to resolve the new root as a bifurcating node
## #' @param ... additional parameters passed to ape::root.phylo
## #' @return rerooted tree
## #' @importFrom ape root
## #' @method root phylo
## #' @export
## #' @author Guangchuang Yu
## root.phylo <- function(phy, outgroup, node = NULL, resolve.root = TRUE, ...) {
##     ## pos <- 0.5* object$edge.length[which(object$edge[,2] == node)]
##     
##     ## @importFrom phytools reroot
##     ## phytools <- "phytools"
##     ## require(phytools, character.only = TRUE, quietly = TRUE)
##     
##     ## phytools_reroot <- eval(parse(text="phytools::reroot"))
##     
##     ## tree <- phytools_reroot(object, node, pos)
## 
##     tree <- ape::root.phylo(phy, outgroup = outgroup,
##                             node = node, resolve.root = resolve.root, ...)
## 
##     #if (Nnode(tree) != Nnode(phy)) {
##     #    return(tree)
##     #}
## 
##     attr(tree, "reroot") <- TRUE
##     node_map <- reroot_node_mapping(phy, tree)
##     attr(tree, "node_map") <- node_map
##     return(tree)
## }
## 
## 
## #' @rdname root-method
## #' @method root treedata
## #' @export
## root.treedata <- function(phy, outgroup, node = NULL, resolve.root = TRUE, ...) {
##     ## warning message
##     message("The use of this method may cause some node data to become incorrect (e.g. bootstrap values).")
## 
##     object <- phy
##     newobject <- object
## 
##     ## ensure nodes/tips have a label to properly map @anc_seq/@tip_seq
##     tree <- object@phylo
##     if (is.null(tree$tip.label)) {
##         tree$tip.label <- as.character(1:Ntip(tree))
##     }
##     if (is.null(tree$node.label)) {
##         #tree$node.label <- as.character((1:tree$Nnode) + Ntip(tree))
##         tree$node.label <- paste0("node",1:Nnode(tree))
##     }
##     
##     ## reroot tree
##     tree <- root(tree, outgroup = outgroup, node = node,
##                  resolve.root = resolve.root, ...)
##     newobject@phylo <- tree
## 
##     ## update node numbers in data
##     n.tips <- Ntip(tree)
##     node_map<- attr(tree, "node_map")
##     if (is.null(node_map)) {
##         message("fail to assign associated data to rooted tree, only return tree structure (a phylo object)")
##         if (!resolve.root) {
##             message("maybe you can try again with `resolve.root = TRUE`")
##         }
##         return(tree)
##     }
## 
##     update_data <- function(data, node_map) {
##         newdata <- data
##         
##         indx <- match(node_map$from, data$node)
##         indx <- indx[!is.na(indx)]
##         
##         indy <- match(data$node, node_map$from)
##         indy <- indy[!is.na(indy)]
##         
##         newdata[indx, "node"] <- node_map[indy, "to"]
##         
##         # newdata[match(node_map$from, data$node), 'node'] <- node_map$to
## 
##         # clear root data
##         root <- newdata$node == (n.tips + 1)
##         newdata[root,] <- NA
##         newdata[root,'node'] <- n.tips + 1
##         
##         return(newdata)
##     }
##     
##     if (nrow(newobject@data) > 0) {
##         newobject@data <- update_data(object@data, node_map)
##     }
##     
##     if (nrow(object@extraInfo) > 0) {
##         newobject@extraInfo <- update_data(object@extraInfo, node_map)
##     }
##     
##     return(newobject)
## }

build_new_labels <- function(tree){
    ## Base column subsetting on a plain data.frame avoids dplyr::select.tbl_tree
    ## (which validates the tbl_tree and prints "invalid tbl_tree object" for
    ## this deliberately two-column scratch table).
    node2label_old <- as.data.frame(as_tibble(tree))[, c("node", "label")]
    if (inherits(tree, "treedata")){
        tree <- tree@phylo
    }
    ## The renamed tree is a scratch copy for ape::drop.tip/root.phylo; it
    ## must not carry the grouping model, or the generic drop.tip/root calls
    ## downstream would re-enter the grouped dance. Groups are restored from
    ## `template` by build_new_tree() afterwards.
    for (g in .phylo_group_names(tree)) {
        attr(tree, g) <- NULL
    }
    attr(tree, ".tidytree_groups") <- NULL
    attr(tree, ".tidytree_group_mirrors") <- NULL
    attr(tree, ".tidytree_group_cols") <- NULL
    tree$tip.label <- paste0("t", seq_len(Ntip(tree)))
    tree$node.label <- paste0("n", seq_len(Nnode(tree)))
    node2label_new <- as.data.frame(as_tibble(tree))[, c("node", "label")]
    old_and_new <- node2label_old %>% 
                   dplyr::inner_join(node2label_new, by="node") %>%
                   dplyr::rename(old="label.x", new="label.y") 
    return (list(tree=tree, node2old_new_lab=old_and_new))
}

build_new_tree <- function(tree, node2old_new_lab, template = NULL, node_map = NULL){
    # replace new label with old label. Base subsetting (not dplyr::filter)
    # preserves the tbl_tree class so as.phylo() always dispatches correctly.
    treeda <- tree %>% as_tibble()
    in_new <- treeda$label %in% node2old_new_lab$new
    treeda1 <- treeda[in_new, , drop = FALSE]
    treeda2 <- treeda[!in_new, , drop = FALSE]
    # original label
    treeda1$label <- as.character(node2old_new_lab$old[
        match(treeda1$label, node2old_new_lab$new)])
    treeda <- rbind(treeda1, treeda2)
    res <- treeda[order(treeda$node), ] %>% as.phylo()

    ## as.phylo() rebuilds the edge matrix in canonical row order and drops
    ## phylo components it does not know about. Restore ape's own edge order,
    ## structural attributes and extra components (e.g. edge.label,
    ## root.edge, order) from the pruned/rerooted tree so the grouped path
    ## behaves like the ungrouped ape path. Node numbering is unchanged by
    ## the label restoration above.
    if (!is.null(tree$edge) && nrow(res$edge) == nrow(tree$edge) &&
        identical(sort(unique(as.vector(res$edge))),
                  sort(unique(as.vector(tree$edge))))) {
        res$edge <- tree$edge
        res$edge.length <- tree$edge.length
    }
    for (nm in setdiff(names(tree), names(res))) {
        if (nm %in% c("tip.label", "node.label", "Nnode")) next
        res[[nm]] <- tree[[nm]]
    }
    for (a in setdiff(names(attributes(tree)), names(attributes(res)))) {
        attr(res, a) <- attr(tree, a)
    }

    # Preserve custom phylo attributes (e.g. groupOTU/groupClade factors),
    # remapped onto the new node numbering. Structural attributes such as
    # `order` are owned by ape and must not be copied. Keep an explicit group
    # marker only for groups whose attribute was actually remapped.
    if (!is.null(template) && !is.null(node_map)) {
        old_n <- ape::Nnode(template, internal.only = FALSE)
        new_n <- ape::Nnode(res, internal.only = FALSE)
        idx <- match(seq_len(new_n), node_map$new)
        old_idx <- node_map$old[idx]
        remap <- function(val) {
            ## subset with NA indices keeps the type and class of `val`
            ## (factor levels included); rep(NA, ...) would coerce factors
            ## to their integer codes and corrupt the group mirror.
            out <- val[rep(NA_integer_, new_n)]
            ok <- !is.na(idx)
            out[ok] <- val[old_idx[ok]]
            out
        }
        copied <- character(0)
        for (a in setdiff(names(attributes(template)), .tidytree_reserved_phylo_attrs)) {
            val <- attr(template, a)
            if (length(val) != old_n) next
            attr(res, a) <- remap(val)
            copied <- c(copied, a)
        }
        old_store <- attr(template, .tidytree_groups_attr, exact = TRUE)
        if (is.list(old_store)) {
            new_store <- lapply(old_store, function(val) {
                if (length(val) != old_n) return(val)
                out <- remap(val)
                if (is.factor(val)) {
                    factor(out, levels = levels(val))
                } else {
                    out
                }
            })
            attr(res, .tidytree_groups_attr) <- new_store
            attr(res, .tidytree_group_mirrors_attr) <-
                intersect(.group_mirror_names(template), names(new_store))
        }
        if (.has_group_marker(template)) {
            marker <- intersect(.group_marker_names(template), copied)
            if (is.list(old_store)) {
                marker <- intersect(marker, names(old_store))
            }
            res <- .set_group_marker(res, marker)
        }
    }
    return(res)
}
