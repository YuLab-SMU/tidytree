#!/usr/bin/env Rscript
## Validate the grouping data model against installed downstream packages in an
## isolated R library. The script is a development check; it is not loaded by
## the package at runtime.
##
## Usage:
##   Rscript .dev/validate-group-compat.R [--report FILE]

args <- commandArgs(trailingOnly = TRUE)
all_args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", all_args, value = TRUE)
script_path <- if (length(file_arg)) {
    normalizePath(sub("^--file=", "", file_arg[1]))
} else {
    normalizePath(".dev/validate-group-compat.R")
}
pkg_dir <- dirname(dirname(script_path))

get_arg <- function(flag, default = NULL) {
    i <- match(flag, args)
    if (is.na(i) || i == length(args)) return(default)
    args[i + 1L]
}

run_checks <- function(lib) {
    .libPaths(c(lib, .libPaths()))
    installed <- normalizePath(system.file(package = "tidytree"))
    expected <- normalizePath(file.path(lib, "tidytree"))
    if (!identical(installed, expected)) {
        stop("candidate tidytree was not loaded from the isolated library: ",
             installed, " != ", expected)
    }
    suppressPackageStartupMessages(library(tidytree))

    results <- list()
    record <- function(name, pkg, status, detail) {
        ver <- if (requireNamespace(pkg, quietly = TRUE)) {
            as.character(packageVersion(pkg))
        } else {
            NA_character_
        }
        results[[length(results) + 1L]] <<- list(
            check = name, package = pkg, version = ver,
            status = status, detail = as.character(detail)
        )
        cat(sprintf("[%s] %s (%s %s): %s\n", toupper(status), name, pkg,
                    ifelse(is.na(ver), "missing", ver), detail))
    }
    check <- function(name, pkg, expr) {
        if (!requireNamespace(pkg, quietly = TRUE)) {
            record(name, pkg, "skipped", "package not installed")
            return(invisible(FALSE))
        }
        tryCatch({
            detail <- force(expr)
            record(name, pkg, "ok", detail)
            TRUE
        }, error = function(e) {
            record(name, pkg, "failed", conditionMessage(e))
            FALSE
        })
    }

    tr <- ape::read.tree(text = "((A,B),(C,D));")
    tr <- groupClade(tr, .node = 6, group_name = "group")
    expected_group <- as.character(get_group(tr, "group"))
    n_nodes <- ape::Nnode(tr, internal.only = FALSE)
    ok <- TRUE
    ok <- check("tidytree fixed store and mirror", "tidytree", {
        stopifnot(is.list(attr(tr, ".tidytree_groups")))
        stopifnot(identical(group_names(tr), "group"))
        stopifnot(!is.null(attr(tr, "group")))
        stopifnot(identical(as.character(attr(tr, "group")), expected_group))
        "fixed store present; legacy mirror retained"
    }) && ok

    ok <- check("treeio read.newick then grouping", "treeio", {
        f <- tempfile(fileext = ".nwk")
        writeLines("((A,B),(C,D));", f)
        x <- treeio::read.newick(f)
        x <- groupClade(x, .node = 6, group_name = "group")
        v <- as_tibble(x)
        stopifnot("group" %in% names(v))
        stopifnot(identical(as.character(v$group),
                            as.character(get_group(x, "group"))))
        "read tree; grouping and tidy view preserved"
    }) && ok

    ok <- check("treelayout coordinate table", "treelayout", {
        tl <- treelayout::tree_layout(tr)
        stopifnot(all(c("node", "group") %in% names(tl)))
        stopifnot(identical(
            as.character(tl$group[match(seq_len(n_nodes), tl$node)]),
            expected_group
        ))
        "coordinates retain node-aligned group column"
    }) && ok

    ok <- check("ggtree aesthetic mapping", "ggtree", {
        p <- ggtree::ggtree(tr, ggplot2::aes(color = group))
        stopifnot("group" %in% names(p$data))
        idx <- match(p$data$node, seq_len(n_nodes))
        stopifnot(identical(as.character(p$data$group), expected_group[idx]))
        stopifnot(grepl("group", rlang::as_label(p$mapping$colour)))
        invisible(ggplot2::ggplot_build(p))
        "plot data and colour mapping retain group"
    }) && ok

    ok <- check("ggtreeExtra geom_fruit", "ggtreeExtra", {
        suppressPackageStartupMessages(library(ggplot2))
        p <- ggtree::ggtree(tr, ggplot2::aes(color = group))
        p2 <- p + ggtreeExtra::geom_fruit(
            data = data.frame(id = tr$tip.label, value = seq_along(tr$tip.label)),
            geom = geom_col,
            mapping = ggplot2::aes(y = id, x = value),
            orientation = "y", stat = "identity"
        )
        b <- ggplot2::ggplot_build(p2)
        stopifnot(length(b$data) >= 2L)
        stopifnot(identical(as.character(p$data$group),
                            expected_group[match(p$data$node, seq_len(n_nodes))]))
        "fruit layer builds and keeps grouped tree data"
    }) && ok

    ok <- check("MicrobiotaProcess taxatree workflow", "MicrobiotaProcess", {
        td <- treedata(phylo = tr)
        mat <- matrix(seq_len(8), nrow = 4,
                      dimnames = list(tr$tip.label, c("S1", "S2")))
        mp <- MicrobiotaProcess::MPSE(
            assays = list(Abundance = mat), taxatree = td
        )
        out <- MicrobiotaProcess::mp_extract_taxatree(mp)
        stopifnot(inherits(out, "treedata"))
        stopifnot(identical(group_names(out), "group"))
        stopifnot(identical(as.character(get_group(out, "group")),
                            expected_group))
        "MPSE taxatree retains grouping"
    }) && ok

    ok <- check("legacy phylo grouping fallback", "tidytree", {
        legacy <- ape::rtree(4)
        n <- ape::Nnode(legacy, internal.only = FALSE)
        attr(legacy, "group") <- factor(rep(c("a", "b"), length.out = n))
        stopifnot(identical(group_names(legacy), "group"))
        stopifnot(identical(as.character(get_group(legacy, "group")),
                            as.character(attr(legacy, "group"))))
        v <- as_tibble(legacy)
        stopifnot("group" %in% names(v))
        dropped <- drop_group(legacy)
        stopifnot(identical(group_names(dropped), character(0)))
        "legacy attr readable and removable"
    }) && ok

    report <- list(
        tidytree_version = as.character(packageVersion("tidytree")),
        tidytree_path = installed,
        results = results,
        all_ok = ok
    )
    report_path <- get_arg("--report")
    if (!is.null(report_path)) {
        if (requireNamespace("jsonlite", quietly = TRUE)) {
            jsonlite::write_json(report, report_path, pretty = TRUE,
                                 auto_unbox = TRUE)
        } else {
            dput(report, file = report_path)
        }
    }
    if (!ok) quit(status = 1L)
    invisible(report)
}

if ("--child" %in% args) {
    lib <- get_arg("--lib")
    if (is.null(lib)) stop("--lib is required in child mode")
    run_checks(lib)
} else {
    lib <- tempfile("tidytree-compat-lib-")
    dir.create(lib)
    rbin <- file.path(R.home("bin"), "R")
    install_out <- system2(
        rbin,
        c("CMD", "INSTALL", "--no-multiarch", "--no-test-load",
          "-l", shQuote(lib), shQuote(pkg_dir)),
        stdout = TRUE, stderr = TRUE
    )
    status <- attr(install_out, "status")
    if (!is.null(status) && status != 0L) {
        cat(paste(install_out, collapse = "\n"), "\n")
        quit(status = status)
    }
    old_libs <- Sys.getenv("R_LIBS_USER")
    Sys.setenv(R_LIBS_USER = paste(c(lib, old_libs),
                                   collapse = .Platform$path.sep))
    child_args <- c("--vanilla", shQuote(script_path), "--child",
                    "--lib", shQuote(lib))
    report_path <- get_arg("--report")
    if (!is.null(report_path)) {
        child_args <- c(child_args, "--report", shQuote(report_path))
    }
    st <- system2(file.path(R.home("bin"), "Rscript"), child_args)
    if (st != 0L) quit(status = st)
}
