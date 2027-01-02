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
    group <- .phylo_group_names(phylo)
    for (a in setdiff(attrs, group)) {
        ## Export all node-length attributes as readable columns. Only
        ## explicitly recorded groups (or the legacy `group` factor) are
        ## marked as grouping columns.
        res[[a]] <- attr(phylo, a)
    }
    for (a in group) {
        res[[a]] <- .phylo_group_value(phylo, a)
    }
    if (.has_group_marker(phylo) || length(group) > 0) {
        attr(res, ".tidytree_group_cols") <- group
    }
    #class(res) <- c("tbl_tree", class(res))
    res <- add_class(res, 'tbl_tree')
    return(res)
}

## Structural attributes of a phylo object are not grouping columns.
.tidytree_reserved_phylo_attrs <- c("names", "class", "order", "reroot", "node_map",
                                    ".tidytree_group_cols",
                                    ".tidytree_groups",
                                    ".tidytree_group_mirrors",
                                    ".tidytree_annotation_meta")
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
    meta <- .tidytree_get_annotation_meta(x)
    if (group_name %in% colnames(x)) {
        if (group_name %in% cols) {
            x[[group_name]] <- NULL
            if (nrow(meta) > 0L) {
                meta <- meta[meta$view != group_name, , drop = FALSE]
            }
        } else {
            candidate <- paste0(group_name, ".anno")
            if (candidate %in% colnames(x)) {
                i <- 1L
                while (paste0(group_name, ".anno", i) %in% colnames(x)) {
                    i <- i + 1L
                }
                candidate <- paste0(group_name, ".anno", i)
            }
            idx <- match(group_name, meta$view)
            if (!is.na(idx)) {
                meta$view[idx] <- candidate
            } else {
                meta <- rbind(meta, tibble::tibble(
                    view = candidate, original = group_name, slot = "data"
                ))
            }
            names(x)[match(group_name, names(x))] <- candidate
        }
    }
    attr(x, ".tidytree_group_cols") <- cols
    .tidytree_set_annotation_meta(x, meta)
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
    view <- .build_annotation_view(x, colnames(res))
    if (!is.null(view$anno)) {
        res <- dplyr::full_join(res, view$anno, by = "node")
    }
    if (has_group_marker || length(group_cols) > 0) {
        attr(res, ".tidytree_group_cols") <-
            intersect(group_cols, colnames(res))
    }
    res <- .tidytree_set_annotation_meta(res, view$meta)
    return(res)
}

## Annotation tables (@data/@extraInfo) are keyed by `node`. Tables built by
## hand may instead carry a `label` column matching tip.label/node.label;
## resolve those to node ids so the tidy view can still join them. Tables
## with neither column get a readable error instead of a vctrs recycle
## failure. Returns the table with an integer `node` column.
.tidytree_key_annotation <- function(x, d, slot = "data") {
    if (!is.data.frame(d) || nrow(d) == 0L) return(d)
    if ("node" %in% colnames(d)) {
        d$node <- as.integer(d$node)
        return(d)
    }
    phy <- if (inherits(x, "treedata")) x@phylo else x
    if (is.null(phy) || !("label" %in% colnames(d))) {
        stop("the `", slot, "` table has no `node` column and no `label` ",
             "column to match nodes by; add a `node` column", call. = FALSE)
    }
    n <- ape::Nnode(phy, internal.only = FALSE)
    ntip <- ape::Ntip(phy)
    labs <- rep(NA_character_, n)
    labs[seq_len(ntip)] <- as.character(phy$tip.label)
    nl <- phy$node.label
    if (length(nl) > 0L) {
        internal <- seq.int(ntip + 1L, n)
        k <- seq_len(min(length(nl), length(internal)))
        labs[internal[k]] <- as.character(nl[k])
    }
    ids <- match(as.character(d$label), labs)
    if (all(is.na(ids))) {
        stop("none of the `label` values in the `", slot, "` table match ",
             "tree nodes; add a `node` column instead", call. = FALSE)
    }
    if (any(is.na(ids))) {
        rlang::warn(paste0("some `label` values in the `", slot,
                    "` table did not match tree nodes and were dropped"),
                    .frequency = "once",
                    .frequency_id = paste0("tidytree-annotation-label-unmatched-",
                                           slot))
    }
    keep <- !is.na(ids)
    d <- d[keep, , drop = FALSE]
    d$node <- ids[keep]
    d
}

.build_annotation_view <- function(x, occupied) {
    d <- x@data
    e <- x@extraInfo
    empty_meta <- .tidytree_empty_annotation_meta()
    d <- .tidytree_key_annotation(x, d, "data")
    e <- .tidytree_key_annotation(x, e, "extraInfo")
    d_has <- is.data.frame(d) && nrow(d) > 0L
    e_has <- is.data.frame(e) && nrow(e) > 0L
    if (!d_has && !e_has) {
        return(list(anno = NULL, meta = empty_meta))
    }
    d0 <- d
    e0 <- e
    dn <- if (d_has) setdiff(colnames(d0), "node") else character(0)
    en <- if (e_has) setdiff(colnames(e0), "node") else character(0)

    entries <- list()
    if (d_has && e_has) {
        sfx <- c(".__tidytree_data", ".__tidytree_extra")
        while (any(paste0(c(dn, en), sfx[1]) %in% c(dn, en)) ||
               any(paste0(c(dn, en), sfx[2]) %in% c(dn, en))) {
            sfx <- paste0(sfx, "_")
        }
        joined <- dplyr::full_join(d0, e0, by = "node", suffix = sfx)
        for (nm in dn) {
            entries[[length(entries) + 1L]] <- list(
                orig = nm, slot = "data",
                src = if (nm %in% en) paste0(nm, sfx[1]) else nm
            )
        }
        for (nm in en) {
            entries[[length(entries) + 1L]] <- list(
                orig = nm, slot = "extraInfo",
                src = if (nm %in% dn) paste0(nm, sfx[2]) else nm
            )
        }
    } else if (d_has) {
        joined <- d0
        for (nm in dn) {
            entries[[length(entries) + 1L]] <- list(
                orig = nm, slot = "data", src = nm
            )
        }
    } else {
        joined <- e0
        for (nm in en) {
            entries[[length(entries) + 1L]] <- list(
                orig = nm, slot = "extraInfo", src = nm
            )
        }
    }

    origs <- vapply(entries, function(z) z$orig, character(1))
    reserved_orig <- unique(origs[!origs %in% occupied])
    used_view <- occupied
    assigned <- character(0)
    tree_anno <- tibble::tibble(node = joined$node)
    meta_rows <- vector("list", length(entries))

    for (i in seq_along(entries)) {
        z <- entries[[i]]
        orig <- z$orig
        cand <- orig
        if (cand %in% used_view || cand %in% assigned) {
            base <- paste0(orig, ".anno")
            cand <- base
            if (cand %in% used_view || cand %in% assigned ||
                cand %in% reserved_orig) {
                j <- 1L
                repeat {
                    cand <- paste0(base, j)
                    if (!(cand %in% used_view || cand %in% assigned ||
                          cand %in% reserved_orig)) break
                    j <- j + 1L
                }
            }
        }
        used_view <- c(used_view, cand)
        assigned <- c(assigned, cand)
        tree_anno[[cand]] <- joined[[z$src]]
        meta_rows[[i]] <- tibble::tibble(
            view = cand, original = orig, slot = z$slot
        )
    }
    meta <- if (length(meta_rows)) dplyr::bind_rows(meta_rows) else empty_meta
    renamed <- meta[meta$view != meta$original, , drop = FALSE]
    if (nrow(renamed) > 0L) {
        rlang::inform(
            c("Column collision in the tidy tree view:",
              paste0("  ", paste0(renamed$original, " -> ", renamed$view),
                     collapse = ", "),
              "The original annotation columns are available with get.data()."),
            .frequency = "once",
            .frequency_id = paste0("tidytree-view-collision-",
                                   paste(renamed$view, collapse = "-"))
        )
    }
    list(anno = tree_anno, meta = meta)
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
    tree_anno <- .tidytree_key_annotation(tree_object, tree_object@data, "data")
    extraInfo <- .tidytree_key_annotation(tree_object, tree_object@extraInfo,
                                          "extraInfo")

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
