#' @method groupClade phylo
#' @export
groupClade.phylo <- function(.data, .node, group_name = "group",
                             overlap = "overwrite", ...) {
    overlap <- match.arg(overlap, c("origin", "overwrite", "abandon"))
    n <- getNodeNum(.data)
    label_lookup <- function(lbl) {
        m <- nodeid(.data, lbl)
        m[!is.na(m)]
    }
    attr(.data, group_name) <- .group_clade_factor(
        parent = .data$edge[, 1L],
        node = .data$edge[, 2L],
        .node = .node,
        query_ids = seq_len(n),
        overlap = overlap,
        max_id = n,
        label_lookup = label_lookup
    )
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

    ## Strip any pre-existing `group_name` column from @data / @extraInfo
    ## (e.g. from an earlier as.treedata() or mutate()) so as_tibble(.data)
    ## never collides into `<group_name>.x` and `<group_name>.y`.
    if (nrow(.data@data) > 0L && group_name %in% colnames(.data@data)) {
        keep_cols <- setdiff(colnames(.data@data), group_name)
        .data@data <- if (length(keep_cols) <= 1L && identical(keep_cols, "node")) {
            tibble()
        } else {
            .data@data[, keep_cols, drop = FALSE]
        }
    }
    if (nrow(.data@extraInfo) > 0L && group_name %in% colnames(.data@extraInfo)) {
        keep_cols <- setdiff(colnames(.data@extraInfo), group_name)
        .data@extraInfo <- if (length(keep_cols) <= 1L && identical(keep_cols, "node")) {
            tibble()
        } else {
            .data@extraInfo[, keep_cols, drop = FALSE]
        }
    }
    .data
}
