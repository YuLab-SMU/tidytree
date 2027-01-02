#' @importFrom dplyr select
#' @method select ggtree
#' @export
select.ggtree <- function(.data, ...) {
    dots <- rlang::quos(...)
    dplyr::select(.data$data, !!!dots)
}

#' @method select treedata
#' @export
select.treedata <- function(.data, ..., keep.td=FALSE){
    dots <- rlang::quos(...)
    dat <- .extract_annotda.treedata(.data)
    da <- dplyr::select(dat, !!!dots)
    if (keep.td){
        .data <- .update.treedata(td=.data, da=da, dat=dat)
        return(.data)
    }
    return(da)
}

#' @method select tbl_tree
#' @export
select.tbl_tree <- function(.data, ...){
    old_group <- .tidytree_tbl_group_cols(.data)
    old_meta <- .tidytree_get_annotation_meta(.data)
    sel <- tryCatch(
        tidyselect::eval_select(rlang::expr(c(...)), .data),
        error = function(e) NULL
    )
    x <- NextMethod()
    if (!valid.tbl_tree2(x)){
        x <- drop_class(x, name = 'tbl_tree')
        return(x)
    }
    map <- NULL
    if (!is.null(sel)) {
        old_names <- names(.data)[unname(sel)]
        new_names <- names(sel)
        map <- new_names
        names(map) <- old_names
    }
    .restore_tbl_provenance(x, old_group, old_meta, map)
}
