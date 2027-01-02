# tidytree 0.5.0.012

+ `root()` on ungrouped `phylo` objects again delegates to `ape::root.phylo()` with ape's `edgelabel = FALSE` default; grouped trees keep the label-dance default, and an outgroup label not present in the tree now reports the same readable error as ape (2027-01-03, Sun)
+ resolve annotation tables keyed by `label` without erroring once and silently dropping unmatched rows afterwards: the `rlang::warn()` for unmatched labels now passes a single message (2027-01-03, Sun)
+ grouped `drop.tip()`/`keep.tip()`/`root()` now preserve `edge.label`, `root.edge` and ape's `order` attribute, keep ape's edge row order, and dropping no tips is a true no-op; `object =` is no longer a valid first argument (now `phy`, matching the ape generic) (2027-01-03, Sun)

+ `drop.tip()`/`keep.tip()` are now re-exports of the `ape` generics with S3 methods for `phylo`/`treedata` instead of tidytree-specific S4 generics, so grouped trees keep their grouping variables regardless of whether `ape` is attached after `tidytree`; `ape::drop.tip()`/`ape::keep.tip()` and `multiPhylo` inputs now dispatch correctly as well (2027-01-02, Sat)
+ `drop.tip()`/`keep.tip()` on grouped `phylo` objects and `root()` on grouped `phylo`/`treedata` objects now preserve grouping variables: node-length attributes (the `.tidytree_groups` store and its mirrors) are remapped onto the new node numbering instead of being dropped or left at stale positions (2027-01-02, Sat)
+ `as_tibble.treedata()`/`get_tree_data()` resolve annotation tables that carry `label` but no `node` column against `tip.label`/`node.label`, and report a readable error when neither key is present (2027-01-02, Sat)
+ `select.ggtree()`/`filter.ggtree()` moved to ggtree, which owns the `ggtree` class; tidytree no longer registers methods for a class it does not define (2027-01-02, Sat)
+ add `unnest.tbl_tree()` to flatten list-columns into a `tbl_df` for independent analysis (2027-01-02, Sat)

# tidytree 0.5.0.009

+ add an isolated-library compatibility check for grouping across treeio, treelayout, ggtree, ggtreeExtra and MicrobiotaProcess (2027-01-02, Sat)

+ store grouping results in `.tidytree_groups` with safe legacy attribute mirrors, and keep grouping and annotation provenance through `tbl_tree` conversions and tidy verbs (2027-01-02, Sat)

+ add `group_names()`, `get_group()`, `get_groups()` and `drop_group()` for trees and tidy tables (2027-01-02, Sat)

+ preserve node groups after pruning and rerooting, protect tree columns, and retain colliding annotations (2027-01-02, Sat)

+ document how tree grouping and user annotations interact during conversion and pruning (2027-01-02, Sat)

+ fix grouping/annotation column collision handling across `as_tibble()`, `get_tree_data()`, tidy verbs and `print()`; annotation verbs see user columns while `as_tibble()` keeps grouping attribute precedence, and reserved structural attribute names are rejected as `group_name` (2027-01-02, Sat)
+ preserve `root.edge` in `as.phylo(as_tibble())`, keep `tbl_tree` class and custom attributes when rebuilding trees in `root.treedata()` and `drop.tip.treedata()`, and avoid ghost rows for annotation columns named `parent` (2027-01-02, Sat)
+ make `offspring()`, `ancestor()`, `MRCA()` and `groupOTU.tbl_tree()` work on filtered/sparse `tbl_tree` objects, unify ancestor ordering across classes, and support `connect = TRUE`, `overlap = "abandon"` and empty inputs (2027-01-02, Sat)
+ `tidynetwork`: add `as.tidynetwork()` methods and `isTip.tidynetwork()`, honour `Nnode(internal.only = FALSE)`, accept equal-probability reticulations, validate gamma/edge_type consistency, split `isTip`/`is_hybrid` and `split_id`, and reject non-integer node ids or explicit-network split metadata (2027-01-02, Sat)

+ `groupClade()` now defines clades directly on parent/node edges (`Clade(v) = {v} + descendants`), fixing single-child (unary) branches and unifying `phylo`, `treedata` and `tbl_tree` behaviour; `phylo`/`treedata` methods now honour `overlap` (2026-12-28, Sun, #51, PR #53)
+ `groupClade.treedata()` no longer removes user annotation columns that share the group name; `as_tibble.treedata()` resolves the collision in favour of the grouping attribute (with a one-time message) while `get.data()` keeps the original column (2026-12-28, Sun)
+ `offspring_bulk()` gains `treedata` support, correct `tips_only` on filtered `tbl_tree`/sparse node ids, and O(n)-memory iterative Euler-tour slicing (2026-12-28, Sun)

# tidytree 0.5.0.001

+ `tidynetwork()` represents explicit and split phylogenetic networks as node and edge tibbles with validation (`isTip`, `is_hybrid`, `edge_type`, `gamma`), plus `print()`, `Ntip()` and `Nnode()` methods (2026-12-19, Sat)
+ add the `as.tidynetwork()` generic to convert network objects from other packages to `tidynetwork` (2026-12-19, Sat)

# tidytree 0.5.0

+ `as.phylo.tbl_tree()` now halves edge lengths when `attr(x, "bl_scale")` is `"hclust_height"`, so a `tbl_tree` from an hclust-based ggtree plot restores the original hclust heights via `as.hclust()` (2026-12-01, Tue)

# tidytree 0.4.9

+ add `offspring_bulk()`, which returns the descendants of many nodes in a
  single post-order pass, instead of calling `offspring()` once per node
  (2026-10-26, Mon)
+ optimize `offspring()`: cache the children index and root node, and stop
  growing the result vector with `c()`; multi-node calls now run in a single
  pass, removing the O(n^2) cost of walking each subtree separately
  (2026-10-26, Mon)
+ `groupClade()` now uses `offspring_bulk()` (2026-10-26, Mon)

# tidytree 0.4.8

+ improve `tree_subset()` error handling for unmatched nodes and pass
  `root_edge` consistently in the `treedata` method (2026-07-02, Thu)
+ make malformed `tbl_tree` objects fail with a clear validation error when
  converted by `as.phylo()` (2026-07-02, Thu)
+ optimize `offspring()` for 'phylo' objects and `as.ultrametric()` for large
  trees by avoiding repeated edge scans and vector growth in traversal loops
  (2026-07-02, Thu)
+ update package citation and documentation links (2026-07-02, Thu)
+ remove duplicated rows in `y` before `left_join()` and `full_join()` to avoid
  duplicated annotation records after joining tables (2026-07-01, Wed, #52)

# tidytree 0.4.7

+ `rootnode()` method for 'treedata' object (2026-01-07, Thu)
+ optimize `ancestor()` and `offspring()` (2026-01-04, Sun)
+ `full_join()` method for `simmap` object (2026-01-04, Sun)
+ deprecate `random_ref()` and use `yulab.utils::yulab_msg()` (2024-07-26, Fri)
+ `Ntip()` method for 'treedataList' object (2024-04-08, Mon)

# tidytree 0.4.6

+ import `methods::setClassUnion()` to fix R check (2023-12-12, Tue)
+ check before `setOldClass()`, which suppose to fix the #47 issue (2023-11-29, Wed)

# tidytree 0.4.5

+ mv tree operation functions (e.g., `parent()`, `child()`, `tree_subset()`, etc.) from the 'treeio' package (2023-08-03, Thu, #44)
+ update `valid.edge()` to avoid warning (2023-7-18, Tue)

# tidytree 0.4.4

+ update old-style 'CITATION' from `citEntry()` to `bibentry()` (2023-07-14, Fri, #38)
+ update dplyr-verb for 'tbl_tree' object to print information to avoid confusion (2023-07-13, Thu, #37, #39)
+ add accessor function of node label for 'tbl_tree', 'phylo' and 'treedata' object (2023-07-13, Thu, #37)

# tidytree 0.4.3

+ add `print()` method for 'tbl_tree' object to avoid confusion with `tbl_df` (2023-07-12, Wed)

# tidytree 0.4.2

+ fixed the `dots` issue of `left_join` (2022-12-16, Fri, #30, #31)

# tidytree 0.4.1

+ update citation with the ggtree imeta paper (2022-08-13, Sat)

# tidytree 0.4.0

+ update citation with the tree data book (2022-08-13, Sat)

# tidytree 0.3.9

+ update package startup message (2022-03-04, Fri)

# tidytree 0.3.8

+ add the CRC book in startup message (2022-02-17, Thu)

# tidytree 0.3.7

+ update startup message to randomly print two citation items of the ggtree package suite (2022-01-10, Mon)

# tidytree 0.3.6

+ use `yulab.utils::str_wrap` to print tree (2021-10-09, Sat)

# tidytree 0.3.5

+ add `select`, `filter`, `mutate`, `left_join`, `unnest`, `pull` and `rename` verbs for `treedata` object (2021-08-22, Sun; @xiangpin, #19)
+ update `print` and `show` methods for `treedata`
  - with `options(show_data_for_treedata=TRUE)` to control whether show associated data (2021-08-20, Fri; @xiangpin, #18)

# tidytree 0.3.4

+ implement `merge` method for `tbl_tree` object (2020-07-03, Fri)
  - <https://github.com/YuLab-SMU/treeio/issues/36>
+ remove mutate_, filter_ and group_by_ according to the change of dplyr (v=1.0.0) (2020-04-09, Thu)

# tidytree 0.3.3

+ remove `data_frame` according to the change of tibble (v=3.0.0)

# tidytree 0.3.2

+ use `tibble` instead of `data_frame` as it was deprecated in tibble (v=3.0.0) (2020-04-02, Thu)
+ compatible with dplyr v=1.0.0 (2020-03-12, Thu)
  - <https://github.com/YuLab-SMU/tidytree/pull/12>
  - <https://github.com/YuLab-SMU/tidytree/issues/13>

# tidytree 0.3.1

+ `groupOTU`: set group from 0 to NA if only root node is in group of 0 (2019-11-25, Mon)

# tidytree 0.3.0

+ `offspring` supports a vector of node ids (2019-11-21, Thu)
+ bug fixed of `nodelab` 
+ `filter` and `select` methods for `ggtree` object (2019-10-31, Thu)

# tidytree 0.2.9

+ `offsprint(tip, self_include=TRUE)` will return the input tip (2019-10-06, Sun)

# tidytree 0.2.8

+ update `offspring` to compatible with missing nodes, e.g. for tree after `ggtree::collapse` (2019-09-16, Mon)

# tidytree 0.2.7

+ allow calling `MRCA` with only one node and will return the node itself (2019-08-30, Fri)

# tidytree 0.2.6

+ `nodeid` and `nodelab` methods for converting from label to node number and vice versa (2019-08-09, Fri)
+ allow determine MRCA of a vector of tips (2019-08-08, Thu)

# tidytree 0.2.5

+ convert elements of roxygen documentation to markdown (2019-05-05, Thu)

# tidytree 0.2.4

+ call `child.tbl_tree` instead of `child` in `offspring`, (2019-02-26, Tue)
  so that it works more robust for `data.frame`.

# tidytree 0.2.3

+ more parameter for `offspring` (2019-01-28, Mon)

# tidytree 0.2.2

+ mv vignette to [treedata-book](https://yulab-smu.top/treedata-book/) (2019-01-10, Thu)

# tidytree 0.2.1

+ `mutate.tbl_tree` method (2018-12-19, Wed)
  - <https://github.com/YuLab-SMU/tidytree/issues/7>
+ bug fixed in `child` 
  - <https://github.com/YuLab-SMU/tidytree/pull/8>

# tidytree 0.2.0

+ compatible with `tibble` v = 2.0.0 (2018-11-29, Thu)
  - change `as_data_frame` method to `as_tibble` since `as_data_frame` was deprecated in `tibble` and not exported as generics
  
# tidytree 0.1.9

+ `as_data_frame.phylo` works with `phylo$root.edge` (2018-06-13, Wed)

# tidytree 0.1.8

+ force `get_tree_data(treedata)$node` to be integer (2018-04-19, Thu)

# tidytree 0.1.7

+ `get.data`, `[` and `[[` methods (2018-02-26, Mon)
