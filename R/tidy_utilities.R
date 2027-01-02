.internal_add_isTip <- function(x){
    x %<>% mutate(isTip=ifelse(!.data$node %in% .data$parent, TRUE, FALSE))
    return(x)
}

.extract_annotda.treedata <- function(x){
    data_cols <- character(0)
    extra_cols <- character(0)
    if (inherits(x, "treedata")){
       data_cols <- if (nrow(x@data) > 0L) colnames(x@data) else character(0)
       extra_cols <- if (nrow(x@extraInfo) > 0L) colnames(x@extraInfo) else character(0)
       annotda <- get_tree_data(x)
       phy <- x@phylo
       x <- x@phylo
    }else{
       annotda <- NULL
       phy <- x
    }
    trdf <- x %>% 
            as_tibble() %>% 
            .internal_add_isTip() %>%
            drop_class(name="tbl_tree")

    if (!any(is.null(annotda) || nrow(annotda)==0)){
        ## In the annotation/tidy-verb view, user annotation columns win over
        ## an identically named grouping attribute column; otherwise a column
        ## in @data/@extraInfo would be shadowed by the grouping column.
        group <- .group_attr_names(phy, ape::Nnode(phy, internal.only = FALSE))
        conflict <- intersect(group, union(data_cols, extra_cols))
        if (length(conflict) > 0) {
            trdf <- trdf[, setdiff(colnames(trdf), conflict), drop = FALSE]
        }
        annotda <- trdf %>%
                   dplyr::left_join(annotda, by="node")
    }else{
        annotda <- trdf
    }
    annotda <- annotda[, !colnames(annotda) %in% c("parent", "branch.length")]
    return(annotda)
}

.update.treedata <- function(td, da, dat, type=NULL){
    if (inherits(td, "phylo")){
        td <- treedata(phylo=td)
    }
    group_cols <- .group_attr_names(td@phylo, ape::Nnode(td@phylo, internal.only = FALSE))
    data_group <- intersect(group_cols, colnames(td@data))
    extra_group <- intersect(group_cols, colnames(td@extraInfo))
    both_group <- intersect(data_group, extra_group)
    group_suffix <- if (length(both_group))
        as.vector(rbind(paste0(both_group, ".x"), paste0(both_group, ".y"))) else
        character(0)
    ## A grouping attribute with no annotation counterpart is view-only and
    ## must not be written back into @data/@extraInfo.
    pure_group <- setdiff(group_cols, union(data_group, extra_group))

    src <- if (!is.null(type) && type == "extra") da else dat
    src_data <- src
    src_extra <- src
    ## When both @data and @extraInfo hold the same name, get_tree_data()
    ## suffixes them as `.x` (data) and `.y` (extraInfo): map them back so
    ## edits to either slot persist.
    for (g in both_group) {
        if (paste0(g, ".x") %in% colnames(src))
            src_data[[g]] <- src[[paste0(g, ".x")]]
        if (paste0(g, ".y") %in% colnames(src))
            src_extra[[g]] <- src[[paste0(g, ".y")]]
    }
    ## Respect selections applied to `da` (e.g. select(-col)); map suffixed
    ## both-slot group columns back to their original names first.
    available <- function(nm, suffix, cols) {
        vapply(nm, function(x) {
            x %in% cols || (x %in% both_group && paste0(x, suffix) %in% cols)
        }, logical(1))
    }
    data.nm <- get.fields.data(td)
    extra.nm <- get.fields.extraInfo(td)
    data.nm <- data.nm[available(data.nm, ".x", colnames(da))]
    extra.nm <- extra.nm[available(extra.nm, ".y", colnames(da))]
    data.nm <- intersect(setdiff(data.nm, pure_group), colnames(src_data))
    if (!is.null(type) && type == "extra"){
        clnm <- colnames(da)[!colnames(da) %in%
                             c("node", "label", "isTip", data.nm, pure_group,
                               group_suffix)]
        extra.nm <- union(extra.nm, clnm)
    }
    extra.nm <- intersect(setdiff(extra.nm, pure_group), colnames(src_extra))
    if (length(data.nm)>0){
        td@data <- src_data[, unique(c("node", data.nm)), drop = FALSE]
    }else{
        td@data <- tibble()
    }
    if (length(extra.nm)>0){
        td@extraInfo <- src_extra[, unique(c("node", extra.nm)), drop = FALSE]
    }else{
        td@extraInfo <- tibble()
    }
    return(td)
}

#' remove the some class names from x object
#' @noRd
drop_class <- function(x, name) {
    class(x) <- class(x)[!class(x) %in% name]
    x
}

add_class <- function(x, name){
    xx <- setdiff(name, class(x))
    if (length(xx)>0){
        class(x) <- base::union(xx, class(x))
    }
    return (x)
}

nodeIds <- function(tree, internal.only=TRUE) {
    if (internal.only) {
        return(Ntip(tree) + 1:Nnode(tree, internal.only))
    }
    1:Nnode(tree, internal.only)
}

.internal_nest <- function(x, keepnm, ..., .names_sep = NULL){
    nest <- utils::getFromNamespace("nest", "tidyr")
    if (missing(...)){
        idx <- x %>% vapply(is.list, logical(1))
        clnm <- colnames(x)
        clnm <- clnm[!idx]
        clnm <- clnm[!clnm %in% keepnm]
        params <- c(list(x), lapply(clnm, function(x)x))
        names(params) <- c(".data", clnm)
    }else{
        res <- nest(.data=x, ..., .names_sep=.names_sep)
        return(res)
    }
    if (!is.null(.names_sep)){
        params <- c(params, .names_sep=.names_sep)
    }
    res <- do.call(nest, params)
    return(res)
}

tbl_df_returned_message <- "# A tbl_df is returned for independent data analysis."

if(getRversion() >= "2.15.1")  utils::globalVariables(c("."))

is_numeric <- function(x) !anyNA(suppressWarnings(as.numeric(as.character(x))))

filename <- function(file) {
    ## textConnection(text_string) will work just like a file
    ## in this case, just set the filename as ""
    file_name <- ""
    if (is.character(file)) {
        file_name <- file
    }
    return(file_name)
}
