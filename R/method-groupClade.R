#' @method groupClade phylo
#' @export
groupClade.phylo <- function(.data, .node, group_name = "group",
                             overlap = "overwrite", ...) {
    overlap <- match.arg(overlap, c("origin", "overwrite", "abandon"))
    .check_group_name(group_name)
    n <- getNodeNum(.data)
    label_lookup <- function(lbl) {
        m <- nodeid(.data, lbl)
        m[!is.na(m)]
    }
    existing_groups <- group_names(.data)
    attr(.data, group_name) <- .group_clade_factor(
        parent = .data$edge[, 1L],
        node = .data$edge[, 2L],
        .node = .node,
        query_ids = seq_len(n),
        overlap = overlap,
        max_id = n,
        label_lookup = label_lookup
    )
    .data <- .set_group_marker(.data,
                               union(existing_groups, group_name))
    return(.data)
}

#' @method groupClade treedata
#' @export
groupClade.treedata <- function(.data, .node, group_name = "group",
                                overlap = "overwrite", ...) {
    overlap <- match.arg(overlap, c("origin", "overwrite", "abandon"))
    .data@phylo <- groupClade(as.phylo(.data), .node,
                              group_name = group_name,
                              overlap = overlap, ...)
    ## Keep @data / @extraInfo untouched: a column coincidentally named
    ## `group_name` is user annotation, not ours to delete. The group
    ## attribute produced above is authoritative for the tidy view;
    ## as_tibble.treedata() resolves the collision in favour of it.
    .data
}
