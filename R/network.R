## A tidy representation of phylogenetic networks.
##
## Two network types share one container:
## - explicit: rooted, directed; hybrid nodes have more than one parent edge
## - split:    unrooted, undirected; edges belong to splits

#' Construct a tidynetwork object
#'
#' A `tidynetwork` stores a phylogenetic network as a node table and an edge
#' table. Two network types are supported:
#'
#' * `"explicit"`: a rooted, directed network with reticulation (hybrid) nodes.
#'   Each hybrid node has more than one incoming edge; one is the major
#'   (backbone) edge and the others are minor (reticulation) edges.
#' * `"split"`: an unrooted, undirected split network. Edges carry weights and
#'   can refer to splits through a `split_id` column.
#'
#' @param nodes a data frame or tibble with a `node` column and optionally
#'   `label`, `isTip` and `is_hybrid` columns. Additional columns are kept.
#' @param edges a data frame or tibble with `from` and `to` columns, and
#'   optionally `length`, `gamma`, `edge_type` and `split_id` columns.
#'   Additional columns are kept.
#' @param type network type, either `"explicit"` or `"split"`.
#' @param rooted logical; defaults to `TRUE` for explicit networks and `FALSE`
#'   for split networks.
#' @param directed logical; defaults to `TRUE` for explicit networks and
#'   `FALSE` for split networks.
#' @param splits for split networks, a list of integer vectors giving the tip
#'   node ids on one side of each split.
#' @return a `tidynetwork` object.
#' @export
tidynetwork <- function(nodes, edges, type = c("explicit", "split"),
                        rooted = NULL, directed = NULL, splits = NULL) {
    type <- match.arg(type)

    nodes <- tibble::as_tibble(nodes)
    edges <- tibble::as_tibble(edges)

    if (!"node" %in% names(nodes))
        stop("`nodes` must contain a `node` column", call. = FALSE)
    if (!all(c("from", "to") %in% names(edges)))
        stop("`edges` must contain `from` and `to` columns", call. = FALSE)

    nodes$node <- .as_network_node_id(nodes$node, "node")
    edges$from <- .as_network_node_id(edges$from, "from")
    edges$to   <- .as_network_node_id(edges$to, "to")

    if (!"label" %in% names(nodes)) nodes$label <- NA_character_
    nodes$label <- as.character(nodes$label)

    if (!"isTip" %in% names(nodes)) {
        if (type == "explicit") {
            nodes$isTip <- !nodes$node %in% edges$from
        } else {
            adj <- c(edges$from, edges$to)
            deg <- vapply(nodes$node, function(v) sum(adj == v),
                          integer(1), USE.NAMES = FALSE)
            nodes$isTip <- deg == 1L
        }
    }
    nodes$isTip <- as.logical(nodes$isTip)

    if (!"is_hybrid" %in% names(nodes)) {
        if (type == "explicit") {
            indeg <- vapply(nodes$node, function(v) sum(edges$to == v),
                            integer(1), USE.NAMES = FALSE)
            nodes$is_hybrid <- indeg > 1L
        } else {
            nodes$is_hybrid <- rep(FALSE, nrow(nodes))
        }
    }
    nodes$is_hybrid <- as.logical(nodes$is_hybrid)

    nodes <- nodes[, c("node", "label", "isTip", "is_hybrid",
                       setdiff(names(nodes),
                               c("node", "label", "isTip", "is_hybrid"))),
                   drop = FALSE]

    if (!"length" %in% names(edges)) edges$length <- NA_real_
    edges$length <- as.numeric(edges$length)
    if (!"gamma" %in% names(edges)) edges$gamma <- NA_real_
    edges$gamma <- as.numeric(edges$gamma)
    if (!"edge_type" %in% names(edges)) edges$edge_type <- NA_character_
    edges$edge_type <- as.character(edges$edge_type)

    if (type == "split") {
        edges$edge_type[is.na(edges$edge_type)] <- "split"
    } else {
        is_hybrid_node <- nodes$node[nodes$is_hybrid]
        tail_hybrid <- edges$to %in% is_hybrid_node

        ## non-hybrid targets are backbone edges
        edges$edge_type[is.na(edges$edge_type) & !tail_hybrid] <- "tree"

        ## For hybrid targets, derive missing edge_type from gamma: the
        ## incoming edge with the largest gamma is the major one. Ties (e.g.
        ## equal-probability 0.5/0.5 reticulation) pick the first edge as
        ## major instead of rejecting a valid network.
        for (v in unique(edges$to[tail_hybrid])) {
            inc <- which(edges$to == v)
            if (all(!is.na(edges$edge_type[inc]))) next
            major <- inc[!is.na(edges$edge_type[inc]) &
                         edges$edge_type[inc] == "hybrid_major"]
            if (length(major) == 0L) {
                miss <- inc[is.na(edges$edge_type[inc])]
                g <- edges$gamma[miss]
                if (any(!is.na(g))) {
                    major <- miss[which.max(g)]
                    edges$edge_type[major] <- "hybrid_major"
                }
            }
            still_na <- inc[is.na(edges$edge_type[inc])]
            edges$edge_type[still_na] <- "hybrid_minor"
        }
    }

    edges <- edges[, c("from", "to", "length", "gamma", "edge_type",
                       setdiff(names(edges),
                               c("from", "to", "length", "gamma", "edge_type"))),
                   drop = FALSE]

    if (is.null(rooted)) rooted <- type == "explicit"
    if (is.null(directed)) directed <- type == "explicit"

    x <- list(nodes = nodes,
              edges = edges,
              type = type,
              rooted = as.logical(rooted),
              directed = as.logical(directed),
              splits = splits)
    class(x) <- "tidynetwork"

    .validate_tidynetwork(x)
    x
}

#' @export
print.tidynetwork <- function(x, ...) {
    cat("tidynetwork (", x$type, ")\n", sep = "")
    cat("  nodes: ", nrow(x$nodes),
        " (tips: ", sum(x$nodes$isTip),
        ", hybrid: ", sum(x$nodes$is_hybrid), ")\n", sep = "")
    cat("  edges: ", nrow(x$edges), "\n", sep = "")
    cat("  rooted: ", x$rooted, ", directed: ", x$directed, "\n", sep = "")
    invisible(x)
}

#' @export
#' @method Ntip tidynetwork
Ntip.tidynetwork <- function(phy) {
    sum(phy$nodes$isTip)
}

#' @export
#' @method Nnode tidynetwork
Nnode.tidynetwork <- function(phy, internal.only = TRUE, ...) {
    if (!internal.only) {
        return(nrow(phy$nodes))
    }
    sum(!phy$nodes$isTip)
}

#' convert an object to a tidynetwork object
#'
#' @param network a network object
#' @param ... additional parameters
#' @return a `tidynetwork` object
#' @export
as.tidynetwork <- function(network, ...) {
    UseMethod("as.tidynetwork")
}

#' @export
#' @method as.tidynetwork tidynetwork
as.tidynetwork.tidynetwork <- function(network, ...) {
    network
}

#' @export
#' @method as.tidynetwork phylo
as.tidynetwork.phylo <- function(network, type = c("explicit", "split"), ...) {
    type <- match.arg(type)
    tb <- as_tibble(network)
    keep <- tb$parent != 0 & tb$parent != tb$node
    nodes <- tibble::tibble(node = tb$node, label = tb$label)
    edges <- tibble::tibble(from = tb$parent[keep], to = tb$node[keep])
    if ("branch.length" %in% names(tb)) {
        edges$length <- tb$branch.length[keep]
    }
    tidynetwork(nodes, edges, type = type)
}

#' @export
#' @method as.tidynetwork tbl_tree
as.tidynetwork.tbl_tree <- function(network, type = c("explicit", "split"), ...) {
    as.tidynetwork(as.phylo(network), type = type)
}

#' @export
#' @method as.tidynetwork treedata
as.tidynetwork.treedata <- function(network, type = c("explicit", "split"), ...) {
    as.tidynetwork(as.phylo(network), type = type)
}

#' @noRd
.as_network_node_id <- function(x, what) {
    if (is.factor(x)) {
        stop("`", what, "` must be integer-valued, not a factor", call. = FALSE)
    }
    if (!is.numeric(x)) {
        stop("`", what, "` must be integer-valued", call. = FALSE)
    }
    if (any(!is.na(x) & x != floor(x))) {
        stop("`", what, "` must be integer-valued", call. = FALSE)
    }
    as.integer(x)
}

.validate_tidynetwork <- function(x) {
    if (!inherits(x, "tidynetwork"))
        stop("not a tidynetwork object", call. = FALSE)
    if (!is.character(x$type) || length(x$type) != 1L ||
        !x$type %in% c("explicit", "split"))
        stop("`type` must be 'explicit' or 'split'", call. = FALSE)
    if (!is.logical(x$rooted) || length(x$rooted) != 1L || is.na(x$rooted))
        stop("`rooted` must be TRUE or FALSE", call. = FALSE)
    if (!is.logical(x$directed) || length(x$directed) != 1L || is.na(x$directed))
        stop("`directed` must be TRUE or FALSE", call. = FALSE)

    nodes <- x$nodes
    edges <- x$edges
    if (!is.data.frame(nodes) || !is.data.frame(edges))
        stop("`nodes` and `edges` must be data frames", call. = FALSE)
    if (nrow(nodes) == 0L)
        stop("`nodes` must have at least one row", call. = FALSE)
    if (anyNA(nodes$node))
        stop("`node` cannot contain missing values", call. = FALSE)
    if (anyDuplicated(nodes$node))
        stop("`node` must be unique", call. = FALSE)
    if (anyNA(edges$from) || anyNA(edges$to))
        stop("`from` and `to` cannot contain missing values", call. = FALSE)

    unknown <- setdiff(c(edges$from, edges$to), nodes$node)
    if (length(unknown))
        stop("edges refer to unknown node(s): ",
             paste(unique(unknown), collapse = ", "), call. = FALSE)
    if (any(edges$from == edges$to))
        stop("self-loop edge(s) found", call. = FALSE)

    if (x$type == "split") {
        from <- pmin(edges$from, edges$to)
        to <- pmax(edges$from, edges$to)
    } else {
        from <- edges$from
        to <- edges$to
    }
    if (anyDuplicated(data.frame(from = from, to = to)))
        stop("duplicated edge(s) found", call. = FALSE)

    if (x$type == "explicit") {
        if (!is.null(x$splits))
            stop("`splits` is only valid for split networks", call. = FALSE)
        if ("split_id" %in% names(edges))
            stop("`split_id` is only valid for split networks", call. = FALSE)
        .validate_explicit_network(x)
    } else {
        .validate_split_network(x)
    }
    invisible(TRUE)
}

.validate_explicit_network <- function(x) {
    if (!x$rooted || !x$directed)
        stop("an explicit network must be rooted and directed", call. = FALSE)

    nodes <- x$nodes
    edges <- x$edges
    if (!all(edges$edge_type %in%
             c("tree", "hybrid_major", "hybrid_minor")))
        stop("`edge_type` must be one of 'tree', 'hybrid_major' and 'hybrid_minor'",
             call. = FALSE)
    if (any(!is.na(edges$gamma) &
            (edges$gamma < 0 | edges$gamma > 1)))
        stop("`gamma` must be in [0, 1]", call. = FALSE)

    indeg <- vapply(nodes$node, function(v) sum(edges$to == v),
                    integer(1), USE.NAMES = FALSE)
    outdeg <- vapply(nodes$node, function(v) sum(edges$from == v),
                     integer(1), USE.NAMES = FALSE)

    expected_hybrid <- indeg > 1L
    if (!identical(nodes$is_hybrid, expected_hybrid))
        stop("`is_hybrid` is inconsistent with edge in-degrees", call. = FALSE)
    if (!identical(nodes$isTip, outdeg == 0L))
        stop("`isTip` is inconsistent with edge out-degrees", call. = FALSE)

    root <- nodes$node[indeg == 0L]
    if (length(root) != 1L)
        stop("an explicit network must have exactly one root node",
             call. = FALSE)

    if (.has_directed_cycle(nodes, edges))
        stop("an explicit network must be acyclic", call. = FALSE)

    for (v in nodes$node[expected_hybrid]) {
        inc <- edges[edges$to == v, , drop = FALSE]
        et <- inc$edge_type
        if (sum(et == "hybrid_major") != 1L ||
            !all(et %in% c("hybrid_major", "hybrid_minor")))
            stop("hybrid node ", v,
                 " must have exactly one 'hybrid_major' and one or more ",
                 "'hybrid_minor' incoming edges", call. = FALSE)

        g <- inc$gamma
        if (all(is.na(g)))
            next
        if (anyNA(g))
            stop("`gamma` must be provided for all incoming edges of hybrid node ",
                 v, call. = FALSE)
        if (abs(sum(g) - 1) > 1e-6)
            stop("`gamma` of the incoming edges of hybrid node ", v,
                 " must sum to 1", call. = FALSE)
        major_g <- g[et == "hybrid_major"]
        minor_g <- g[et == "hybrid_minor"]
        if (length(minor_g) > 0L && any(major_g < minor_g))
            stop("`gamma` of the hybrid_major edge of hybrid node ", v,
                 " must be >= the gamma of its hybrid_minor edges",
                 call. = FALSE)
    }

    for (v in nodes$node[!expected_hybrid & indeg > 0L]) {
        et <- edges$edge_type[edges$to == v]
        if (length(et) != 1L || et != "tree")
            stop("non-hybrid node ", v,
                 " must have one incoming 'tree' edge", call. = FALSE)
    }

    invisible(TRUE)
}

.validate_split_network <- function(x) {
    if (x$rooted || x$directed)
        stop("a split network must be unrooted and undirected", call. = FALSE)

    nodes <- x$nodes
    edges <- x$edges
    if (!all(edges$edge_type == "split"))
        stop("`edge_type` of a split network must be 'split'", call. = FALSE)
    if (anyNA(nodes$isTip))
        stop("`isTip` cannot contain missing values", call. = FALSE)
    deg <- vapply(nodes$node, function(v) sum(edges$from == v | edges$to == v),
                  integer(1), USE.NAMES = FALSE)
    if (!identical(nodes$isTip, deg == 1L))
        stop("`isTip` is inconsistent with node degrees", call. = FALSE)
    if (anyNA(nodes$is_hybrid))
        stop("`is_hybrid` cannot contain missing values", call. = FALSE)
    if (any(nodes$is_hybrid))
        stop("a split network cannot contain hybrid nodes", call. = FALSE)
    if (any(!is.na(edges$gamma)))
        stop("a split network cannot contain `gamma` values", call. = FALSE)
    if (!.is_connected(nodes$node, edges$from, edges$to))
        stop("a split network must be connected", call. = FALSE)

    splits <- x$splits
    if (!is.null(splits)) {
        if (!is.list(splits))
            stop("`splits` must be a list", call. = FALSE)
        tips <- nodes$node[nodes$isTip]
        for (i in seq_along(splits)) {
            s <- splits[[i]]
            if (!length(s))
                stop("split ", i, " is empty", call. = FALSE)
            if (!is.numeric(s) && !is.integer(s))
                stop("split ", i, " must be an integer vector", call. = FALSE)
            s <- as.integer(s)
            if (anyNA(s))
                stop("split ", i, " contains missing values", call. = FALSE)
            if (any(!s %in% tips))
                stop("split ", i, " contains non-tip node ids", call. = FALSE)
        }
    }
    if ("split_id" %in% names(edges)) {
        if (is.null(splits))
            stop("`split_id` requires `splits`", call. = FALSE)
        sid <- edges$split_id
        if (is.factor(sid) || !is.numeric(sid))
            stop("`split_id` must be an integer vector", call. = FALSE)
        if (any(!is.na(sid) & sid != floor(sid)))
            stop("`split_id` must be an integer vector", call. = FALSE)
        if (anyNA(sid) || any(sid < 1L | sid > length(splits)))
            stop("`split_id` must index into `splits`", call. = FALSE)
    }

    invisible(TRUE)
}

.has_directed_cycle <- function(nodes, edges) {
    ids <- nodes$node
    indeg <- vapply(ids, function(v) sum(edges$to == v),
                    integer(1), USE.NAMES = FALSE)
    queue <- ids[indeg == 0L]
    seen <- 0L
    while (length(queue)) {
        v <- queue[1L]
        queue <- queue[-1L]
        seen <- seen + 1L
        kids <- edges$to[edges$from == v]
        for (u in kids) {
            idx <- match(u, ids)
            indeg[idx] <- indeg[idx] - 1L
            if (indeg[idx] == 0L)
                queue <- c(queue, u)
        }
    }
    seen < length(ids)
}

.is_connected <- function(ids, from, to) {
    if (!length(ids))
        return(TRUE)
    if (!length(from))
        return(length(ids) == 1L)

    adj <- split(c(to, from), c(from, to))
    visited <- ids[1L]
    queue <- ids[1L]
    while (length(queue)) {
        v <- queue[1L]
        queue <- queue[-1L]
        nb <- adj[[as.character(v)]]
        nb <- nb[!nb %in% visited]
        if (length(nb)) {
            visited <- c(visited, nb)
            queue <- c(queue, nb)
        }
    }
    length(visited) == length(ids)
}
