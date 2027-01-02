#' @method unnest treedata
#' @export
unnest.treedata <- function(data, 
                            cols, ..., 
                            keep_empty = FALSE, 
                            ptype = NULL, 
                            names_sep = NULL, 
                            names_repair = "check_unique"){
    tbl_df_returned_message %>% 
      pillar::style_subtle() %>% 
      writeLines()
    cols <- rlang::enquo(cols)
    data <- .extract_annotda.treedata(data)
    data <- unnest(data, !!cols, ..., keep_empty=keep_empty,
                   ptype=ptype, names_sep=names_sep, names_repair=names_repair)
    return(data)
}

#' @method unnest tbl_tree
#' @export
unnest.tbl_tree <- function(data,
                            cols, ...,
                            keep_empty = FALSE,
                            ptype = NULL,
                            names_sep = NULL,
                            names_repair = "check_unique"){
    tbl_df_returned_message %>%
      pillar::style_subtle() %>%
      writeLines()
    cols <- rlang::enquo(cols)
    ## Drop tbl_tree before dispatching: flattening may duplicate node rows,
    ## so the result is an independent tbl_df rather than a valid tree.
    data <- drop_class(data, "tbl_tree")
    data <- unnest(data, !!cols, ..., keep_empty=keep_empty,
                   ptype=ptype, names_sep=names_sep, names_repair=names_repair)
    return(data)
}
