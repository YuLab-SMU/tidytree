#' @method rename treedata
#' @importFrom tidyselect eval_select
#' @export
rename.treedata <- function(.data, ...){
    dat <- .data %>% .extract_annotda.treedata()
    
    cols <- eval_select(rlang::expr(c(...)), dat)

    loc <- check_names_from_phylo(x=dat, recol=cols)
    
    clnames <- colnames(dat)

    .data@data <- .update.td.rename(x=.data@data, loc=loc, clnames=clnames)

    .data@extraInfo <- .update.td.rename(x=.data@extraInfo, loc=loc, clnames=clnames)

    .data@phylo <- .update.phylo.rename(x=.data@phylo, loc = loc, clnames = clnames)

    return(.data)
}

#' @method rename tbl_tree
#' @export
rename.tbl_tree <- function(.data, ...){
    old_group <- .tidytree_tbl_group_cols(.data)
    old_meta <- .tidytree_get_annotation_meta(.data)
    old_names <- names(.data)
    x <- NextMethod()
    if (!valid.tbl_tree2(x)){
        x <- drop_class(x, 'tbl_tree')
        return(x)
    }
    map <- NULL
    if (length(names(x)) == length(old_names)) {
        map <- names(x)
        names(map) <- old_names
    }
    .restore_tbl_provenance(x, old_group, old_meta, map)
}


#' @param x the data before rename
#' @param recol the column will be renamed
#' @noRd
check_names_from_phylo <- function(x, recol){
    clnm <- colnames(x)
    renm <- clnm[recol]
    if (any(renm %in% c("node", "label", "isTip"))){
        warning("The 'node', 'label' and 'isTip' do not be renamed !")
        ind <- seq_len(length(recol))
        names(ind) <- renm
        ind <- ind[!names(ind) %in% c("node", "label", "isTip")]
        recol <- recol[unname(ind)]
    }
    return(recol)
}

#' @noRd
.update.td.rename <- function(x, loc, clnames){
    clnmda <- colnames(x)
    loc <- sort(loc) 
    ind.da1 <- which(clnames[loc] %in% clnmda)
    ind.da2 <- which(clnmda %in% clnames[loc])
    clnmda[ind.da2] <- names(loc)[ind.da1]

    colnames(x) <- clnmda
    return(x)
}

.update.phylo.rename <- function(x, loc, clnames){
    loc <- sort(loc)
    old_names <- clnames[unname(loc)]
    new_names <- names(loc)
    map <- new_names
    names(map) <- old_names

    all_aa <- names(attributes(x))
    group <- all_aa[!all_aa %in% .tidytree_reserved_phylo_attrs]
    if (length(group) > 0L) {
        ind.da1 <- which(clnames[loc] %in% group)
        ind.da2 <- which(group %in% clnames[loc])
        new_group <- group
        if (length(ind.da1) && length(ind.da2)) {
            new_group[ind.da2] <- names(loc)[ind.da1]
        }
        all_aa[!all_aa %in% .tidytree_reserved_phylo_attrs] <- new_group
        names(attributes(x)) <- all_aa
    }

    store <- attr(x, .tidytree_groups_attr, exact = TRUE)
    if (is.list(store)) {
        nms <- names(store)
        if (!is.null(nms)) {
            nms <- ifelse(nms %in% names(map), unname(map[nms]), nms)
            names(store) <- nms
            attr(x, .tidytree_groups_attr) <- store
        }
    }
    marker <- .group_marker_names(x)
    if (length(marker) > 0L) {
        marker <- ifelse(marker %in% names(map), unname(map[marker]), marker)
        attr(x, ".tidytree_group_cols") <- marker
    }
    mirrors <- .group_mirror_names(x)
    if (length(mirrors) > 0L) {
        mirrors <- ifelse(mirrors %in% names(map), unname(map[mirrors]), mirrors)
        attr(x, .tidytree_group_mirrors_attr) <- mirrors
    }
    return(x)
}
