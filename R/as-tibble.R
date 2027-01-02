#' @method as_tibble phylo
#' @export
#' @importFrom dplyr full_join
#' @importFrom ape Ntip
#' @importFrom ape Nnode
as_tibble.phylo <- function(x, ...) {
    phylo <- x
    ntip <- Ntip(phylo)
    N <- Nnode(phylo, internal.only=FALSE)

    tip.label <- phylo[["tip.label"]]
    edge <- phylo[["edge"]]
    colnames(edge) <- c("parent", "node")
    res <- as_tibble(edge)
    if (!is.null(phylo$edge.length))
        res$branch.length <- phylo$edge.length

    label <- rep(NA, N)
    label[1:ntip] <- tip.label
    if ( !is.null(phylo$node.label) ) {
        label[(ntip+1):N] <- phylo$node.label
    }
    ## isTip <- rep(FALSE, N)
    ## isTip[1:ntip] <- TRUE

    label.df <- tibble(node=1:N, label=label) #, isTip = isTip)
    res <- full_join(res, label.df, by='node')

    idx <- is.na(res$parent)
    res$parent[idx] <- res$node[idx]

    if (!is.null(phylo$edge.length) && !is.null(phylo$root.edge))
        res$branch.length[res$parent == res$node] = phylo$root.edge

    res <- res[order(res$node),]
    attrs <- .group_attr_names(phylo, nrow(res))
    for (a in attrs) {
        ## Export all node-length attributes as readable columns. Only
        ## explicitly recorded groups (or the legacy `group` factor) are
        ## marked as grouping columns.
        res[[a]] <- attr(phylo, a)
    }
    group <- .phylo_group_names(phylo)
    if (.has_group_marker(phylo) || length(group) > 0) {
        attr(res, ".tidytree_group_cols") <- group
    }
    #class(res) <- c("tbl_tree", class(res))
    res <- add_class(res, 'tbl_tree')
    return(res)
}

## Structural attributes of a phylo object are not grouping columns.
.tidytree_reserved_phylo_attrs <- c("names", "class", "order", "reroot", "node_map",
                                    ".tidytree_group_cols")
.tidytree_structural_cols <- c("node", "parent", "label", "branch.length", "isTip")

## Fail fast when a user-supplied group_name would overwrite structural metadata.
.check_group_name <- function(group_name) {
    if (!is.character(group_name) || length(group_name) != 1L ||
        is.na(group_name) || !nzchar(group_name)) {
        stop("group_name must be a single non-empty character string",
             call. = FALSE)
    }
    if (group_name %in% c(.tidytree_reserved_phylo_attrs,
                          .tidytree_structural_cols)) {
        stop("group_name '", group_name, "' is reserved for tree structure metadata",
             call. = FALSE)
    }
    invisible(TRUE)
}

## Only full-length attributes are exported as grouping columns by
## as_tibble.phylo(); scalar/metadata attributes must never be mistaken for
## grouping columns when resolving collisions with annotation columns.
.group_attr_names <- function(phylo, n_nodes) {
    aa <- setdiff(names(attributes(phylo)), .tidytree_reserved_phylo_attrs)
    aa[vapply(aa, function(a) length(attr(phylo, a)) == n_nodes, logical(1))]
}

.tidytree_tbl_group_cols <- function(x) {
    cols <- attr(x, ".tidytree_group_cols", exact = TRUE)
    if (is.null(cols)) character(0) else as.character(cols)
}

.record_tbl_group_col <- function(x, group_name) {
    attr(x, ".tidytree_group_cols") <-
        unique(c(.tidytree_tbl_group_cols(x), group_name))
    x
}

.prepare_tbl_group_col <- function(x, group_name) {
    cols <- .tidytree_tbl_group_cols(x)
    cols <- intersect(cols, colnames(x))
    if (group_name %in% colnames(x)) {
        if (group_name %in% cols) {
            x[[group_name]] <- NULL
        } else {
            candidate <- paste0(group_name, ".anno")
            if (candidate %in% colnames(x)) {
                i <- 1L
                while (paste0(group_name, ".anno", i) %in% colnames(x)) {
                    i <- i + 1L
                }
                candidate <- paste0(group_name, ".anno", i)
            }
            names(x)[match(group_name, names(x))] <- candidate
        }
    }
    attr(x, ".tidytree_group_cols") <- cols
    x
}

## Resolve a collision between a grouping attribute and user annotation columns
## before joining get_tree_data() onto the tidy view. Only columns that can be
## produced from the actual @data/@extraInfo slots are treated as collisions;
## independent columns such as group.x, group.y or group.anno are preserved.
.resolve_group_annotation_conflict <- function(phylo, annotda, by = "node",
                                               data_cols = character(0),
                                               extra_cols = character(0)) {
    if (is.null(annotda) || nrow(annotda) == 0L) return(annotda)
    group <- .phylo_group_names(phylo)
    cn <- colnames(annotda)
    data_cols <- setdiff(data_cols, by)
    extra_cols <- setdiff(extra_cols, by)
    present <- union(data_cols, extra_cols)
    plain <- intersect(group, present)
    both <- if (length(data_cols) && length(extra_cols)) {
        intersect(group, intersect(data_cols, extra_cols))
    } else character(0)
    suffixed <- if (length(both)) {
        as.vector(rbind(paste0(both, ".x"), paste0(both, ".y")))
    } else character(0)
    conflict <- unique(c(intersect(plain, cn), intersect(suffixed, cn)))
    if (length(conflict) > 0) {
        rlang::inform(
            c("Grouping column(s) in the tidy view come from the tree attribute:",
              paste0("  ", paste(conflict, collapse = ", ")),
              "The identically named column(s) in @data/@extraInfo are kept;",
              "access them with get.data()."),
            .frequency = "once",
            .frequency_id = paste0("tidytree-group-conflict-",
                                   paste(conflict, collapse = "-"))
        )
        annotda <- annotda[, setdiff(cn, conflict), drop = FALSE]
    }
    annotda
}


#' @method as_tibble treedata
#' @importFrom tibble as_tibble
#' @export
as_tibble.treedata <- function(x, ...) {
    res <- as_tibble(x@phylo)
    group_cols <- .tidytree_tbl_group_cols(res)
    has_group_marker <- .has_group_marker(res)
    tree_anno <- as_tibble(get_tree_data(x))
    if (nrow(tree_anno) > 0) {
        by <- "node"
        tree_anno$node <- as.integer(tree_anno$node)
        ## `parent` is a structural column of the tree view: joining on it
        ## creates ghost rows when annotations store NA for internal/root nodes.
        ## Keep the annotation under a distinct name instead.
        if ("parent" %in% colnames(tree_anno)) {
            new_nm <- "parent.anno"
            while (new_nm %in% colnames(tree_anno)) new_nm <- paste0(new_nm, "1")
            colnames(tree_anno)[colnames(tree_anno) == "parent"] <- new_nm
        }
        ## A group attribute (from groupOTU/groupClade) takes precedence over
        ## an identically named column in @data/@extraInfo.
        data_cols <- if (nrow(x@data) > 0L) colnames(x@data) else character(0)
        extra_cols <- if (nrow(x@extraInfo) > 0L) colnames(x@extraInfo) else character(0)
        tree_anno <- .resolve_group_annotation_conflict(
            x@phylo, tree_anno, by = by,
            data_cols = data_cols, extra_cols = extra_cols)
        res <- full_join(res, tree_anno, by = by,
                         suffix = c("", ".anno"))
    }
    if (has_group_marker || length(group_cols) > 0) {
        attr(res, ".tidytree_group_cols") <-
            intersect(group_cols, colnames(res))
    }
    return(res)
}


#' get associated data stored in treedata object
#'
#'
#' @title get_tree_data
#' @param tree_object a `treedata` object
#' @return tbl_df
#' @export
#' @author guangchuang yu
get_tree_data <- function(tree_object) {
    tree_anno <- tree_object@data
    extraInfo <- tree_object@extraInfo

    if (nrow(tree_anno)==0 && nrow(extraInfo)==0){
        return(NULL)
    }

    if (nrow(tree_anno) == 0) {
        extraInfo$node <- as.integer(extraInfo$node)
        return(extraInfo)
    }
    if (nrow(extraInfo) == 0) {
        tree_anno$node <- as.integer(tree_anno$node)
        return(tree_anno)
    }

    tree_anno$node <- as.integer(tree_anno$node)
    extraInfo$node <- as.integer(extraInfo$node)

    full_join(tree_anno, extraInfo, by = "node")
}


valid.tbl_tree <- function(object, cols = c("parent", "node", "label")) {
    cc <- cols[!cols %in% colnames(object)]
    if (length(cc) > 0) {
        msg <- paste0("invalid tbl_tree object.\n  missing column:\n    ", paste(cc, collapse=","), ".")
        stop(msg, call. = FALSE)
    }
    invisible(TRUE)
}

#' @importFrom pillar style_subtle
valid.tbl_tree2 <- function(object, cols = c("parent", "node", "label")) {
    cc <- cols[!cols %in% colnames(object)]
    if (length(cc) > 0) {
        msg <- paste0("invalid tbl_tree object. Missing column: ", paste(cc, collapse=","), ".")
        msg <- strwrap(style_subtle(msg))
        flag <- getOption(x="check.tbl_tree.verbose", default=TRUE)
        if (flag){
           cli::cli_alert_info(msg)
        }
        return(FALSE)
    }
    if (valid.edge(object)){
        return(TRUE)
    }else{
        return(FALSE)
    }
}

valid.edge <- function(x){
    x <- as.matrix(x[,c(1, 2)])
    tip.num  <- sum(!(x[,2] %in% x[,1]))
    root.num <- sum(x[,1] == x[,2])
    node.index <- nrow(x) >=2 && min(x[,2])==1 && all(diff(x[,2])==1)
    if (root.num==1 && tip.num > 1 && !any(duplicated(x[,2])) && node.index){
        return(TRUE)
    }else{
        flag <- getOption(x="check.tbl_tree.verbose", default=TRUE)
        if (flag){
            cli::cli_alert_warning("# Invaild edge matrix for {.cls phylo}. A {.cls tbl_df} is returned.")
        }
        return(FALSE)
    }
}
