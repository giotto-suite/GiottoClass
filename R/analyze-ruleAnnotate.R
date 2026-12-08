#' @include classes-utils.R
#' @include generics.R
NULL

# ============================================================================
# ruleAnnotateParam + analyzeData + annotateByRules().
#
# Cell labels from marker positivity by an ordered, hierarchical rule table
# (a gating tree). The rules are data, not code: a new panel is a new table.
#
#   analyzeData(allMatrix (binary, features x cells), ruleAnnotateParam)
#       -> data.table: cell_ID + one label column per hierarchy level
#   annotateByRules(gobject, rules, ...)
#       reads the binarized expression, calls the verb, writes the label
#       columns to the cell metadata (shared writer with annotateGiotto())
#
# The positivity calls come from Giotto's
# processExpression(thresholdParam("binarize", ...)); cluster labels keep
# going through annotateGiotto().
# ============================================================================


# class ####

#' @name ruleAnnotateParam-class
#' @title Rule-based annotation parameter
#' @description
#' Parameter class for [analyzeData()]: label cells from the positivity of
#' their markers by an ordered, hierarchical rule table. See
#' [ruleAnnotateParam()] and [annotateByRules()].
#' @exportClass ruleAnnotateParam
setClass("ruleAnnotateParam", contains = "analyzeParam")


# constructor ####

#' @name ruleAnnotateParam
#' @title Rule table for rule-based annotation
#' @description
#' Build a [ruleAnnotateParam-class] from a table of rules, one per row:
#' a cell gets a row's `label` when all its `pos` markers are positive and
#' all its `neg` markers negative. Within one parent the rows are tried in
#' order and the first match wins, so a later row implies that the earlier
#' ones did not match ("else"); two rows with the same label make an "or".
#' A row with a `parent` refines cells already labelled `parent` at the
#' level above, which makes a hierarchy (e.g. immune cells into T cells,
#' B cells, ...).
#' @param rules `data.frame` with columns `label` (character), `pos` and
#'   optionally `neg` and `parent`. `pos` / `neg` are marker names, as a
#'   comma-separated string (`"CD3, CD8"`) or a list column; empty or `NA`
#'   means none (a row with no markers matches every remaining cell, a
#'   catch-all). `parent`: `NA` or empty for the top level, else a `label`
#'   of the level above. A CSV file with these columns works too
#'   (`data.table::fread()`).
#' @param default character. Label of a cell no row matches, at a level
#'   where its parent has rules (default `NA`). Cells whose label has no
#'   child rules get `NA` at the deeper levels.
#' @returns a `ruleAnnotateParam`
#' @examples
#' rules <- data.frame(
#'     label = c("Immune", "Stromal", "Tumor", "Tumor", "T cell", "B cell"),
#'     parent = c(NA, NA, NA, NA, "Immune", "Immune"),
#'     pos = c("CD45", "aSMA", "CK", "CD56", "CD3", "CD20")
#' )
#' p <- ruleAnnotateParam(rules, default = "undefined")
#' m <- rbind(CD45 = c(1, 1, 0, 0), aSMA = c(0, 0, 1, 0),
#'     CK = c(0, 0, 0, 1), CD56 = c(0, 0, 0, 0),
#'     CD3 = c(1, 0, 0, 0), CD20 = c(0, 1, 0, 0))
#' colnames(m) <- paste0("cell", 1:4)
#' analyzeData(m, p)
#' @export
ruleAnnotateParam <- function(rules, default = NA_character_) {
    checkmate::assert_string(default, na.ok = TRUE)
    new("ruleAnnotateParam", param = list(rules = .rules_table(rules),
        default = default))
}

# rules as a data.table: label, parent, pos (list), neg (list), level
.rules_table <- function(rules) {
    if (is.character(rules) && length(rules) == 1L) {
        rules <- data.table::fread(rules)
    }
    checkmate::assert_data_frame(rules, min.rows = 1L)
    rules <- data.table::as.data.table(rules)
    if (!all(c("label", "pos") %in% names(rules))) {
        stop("[ruleAnnotateParam] `rules` needs the columns label and pos.",
            call. = FALSE)
    }
    as_set <- function(v) {
        if (is.list(v)) {
            return(lapply(v, function(e) {
                e <- as.character(e)
                e[!is.na(e) & nzchar(e)]
            }))
        }
        lapply(as.character(v), function(e) {
            if (is.na(e) || !nzchar(trimws(e))) return(character(0L))
            trimws(strsplit(e, ",", fixed = TRUE)[[1L]])
        })
    }
    label <- as.character(rules$label)
    if (anyNA(label) || any(!nzchar(label))) {
        stop("[ruleAnnotateParam] every rule needs a label.", call. = FALSE)
    }
    parent <- if ("parent" %in% names(rules)) {
        as.character(rules$parent)
    } else {
        rep(NA_character_, length(label))
    }
    parent[!is.na(parent) & !nzchar(trimws(parent))] <- NA_character_
    out <- data.table::data.table(label = label, parent = parent,
        pos = as_set(rules$pos),
        neg = if ("neg" %in% names(rules)) as_set(rules$neg) else
            rep(list(character(0L)), length(label)))
    data.table::set(out, j = "level", value = .rules_levels(label, parent))
    out[]
}

# hierarchy level of each rule: 1 at the top, its parent's level + 1 below
.rules_levels <- function(label, parent) {
    lvl <- rep(NA_integer_, length(label))
    lvl[is.na(parent)] <- 1L
    if (all(is.na(lvl))) {
        stop("[ruleAnnotateParam] no top-level rule (parent NA).",
            call. = FALSE)
    }
    repeat {
        known <- unique(label[!is.na(lvl)])
        todo <- which(is.na(lvl) & parent %in% known)
        if (!length(todo)) break
        for (i in todo) {
            lvl[i] <- max(lvl[label == parent[i]], na.rm = TRUE) + 1L
        }
    }
    if (anyNA(lvl)) {
        stop("[ruleAnnotateParam] parents not found as labels (or a cycle): ",
            paste(unique(parent[is.na(lvl)]), collapse = ", "), call. = FALSE)
    }
    lvl
}


# analyzeData ####

#' @rdname ruleAnnotateParam
#' @param x binary (0/1 or logical) matrix, features x cells, e.g. the
#'   `"binarized"` expression from `processExpression(thresholdParam(
#'   "binarize"))`; values above 0 are positive.
#' @param param a `ruleAnnotateParam`
#' @param ... ignored
#' @returns `analyzeData()`: a `data.table` with `cell_ID` and one label
#'   column per hierarchy level (`level_1`, `level_2`, ...).
#' @export
setMethod("analyzeData",
    signature(x = "allMatrix", param = "ruleAnnotateParam"),
    function(x, param, ...) {
        rules <- param$rules
        markers <- unique(unlist(c(rules$pos, rules$neg)))
        miss <- setdiff(markers, rownames(x))
        if (length(miss)) {
            stop("[annotateByRules] markers not in the data: ",
                paste(miss, collapse = ", "), call. = FALSE)
        }
        pos <- lapply(stats::setNames(markers, markers), function(m) {
            as.numeric(as.matrix(x[m, , drop = FALSE])) > 0
        })
        n <- ncol(x)
        out <- data.table::data.table(cell_ID = colnames(x))
        prev <- rep(NA_character_, n)
        for (lv in sort(unique(rules$level))) {
            r <- rules[rules$level == lv]
            lab <- rep(NA_character_, n)
            open <- if (lv == 1L) rep(TRUE, n) else prev %in% r$parent
            for (i in seq_len(nrow(r))) {
                hit <- open & is.na(lab)
                if (lv > 1L) hit <- hit & prev == r$parent[[i]]
                hit[is.na(hit)] <- FALSE
                for (m in r$pos[[i]]) hit <- hit & pos[[m]]
                for (m in r$neg[[i]]) hit <- hit & !pos[[m]]
                lab[hit] <- r$label[[i]]
            }
            lab[open & is.na(lab)] <- param$default
            data.table::set(out, j = paste0("level_", lv), value = lab)
            prev <- lab
        }
        out[]
    }
)


# wrapper ####

#' @title Annotate cells by marker rules
#' @name annotateByRules
#' @description
#' Label every cell from the positivity of its markers with an ordered,
#' hierarchical rule table (a gating tree), and write the labels to the cell
#' metadata: one column per level, `name` for the top level and
#' `<name>_L2`, `<name>_L3`, ... below. The supervised counterpart of
#' clustering followed by [annotateGiotto()].
#'
#' Positivity comes from a binarized expression, typically
#' `processExpression(g, thresholdParam("binarize", threshold = "peak"),
#' name = "binarized")` in Giotto. The rules are data, so a new marker
#' panel needs a new table, not new code (see [ruleAnnotateParam()]).
#' @param gobject `giotto` object
#' @param rules rule table (`data.frame` or CSV path; see
#'   [ruleAnnotateParam()]), or a `ruleAnnotateParam`
#' @param spat_unit spatial unit
#' @param feat_type feature type
#' @param expression_values expression values holding the positivity calls
#'   (default `"binarized"`)
#' @param name name of the top-level label column (default `"cell_types"`)
#' @param default label of cells that match no rule at a level where their
#'   parent has rules (default `NA`); ignored when `rules` is a param
#' @param replace logical. See [annotateGiotto()]: `FALSE` keeps existing
#'   values where the new labels are `NA`.
#' @param return_gobject logical. Return the giotto object (default) or the
#'   labels as a `data.table`.
#' @returns `giotto` object, or a `data.table` of labels
#' @examples
#' rules <- data.frame(
#'     label = c("Immune", "Stromal", "T cell", "other immune"),
#'     parent = c(NA, NA, "Immune", "Immune"),
#'     pos = c("CD45", "aSMA", "CD3", "")
#' )
#' m <- rbind(CD45 = c(1, 1, 0, 0), aSMA = c(0, 0, 1, 0), CD3 = c(1, 0, 0, 0))
#' colnames(m) <- paste0("cell", 1:4)
#' g <- createGiottoObject(expression = list(binarized = m))
#' g <- annotateByRules(g, rules, expression_values = "binarized",
#'     default = "undefined")
#' pDataDT(g)
#' @seealso [ruleAnnotateParam()], [annotateGiotto()]
#' @export
annotateByRules <- function(gobject,
    rules,
    spat_unit = NULL,
    feat_type = NULL,
    expression_values = "binarized",
    name = "cell_types",
    default = NA_character_,
    replace = TRUE,
    return_gobject = TRUE) {
    checkmate::assert_string(name)
    checkmate::assert_flag(replace)
    checkmate::assert_flag(return_gobject)
    param <- if (methods::is(rules, "ruleAnnotateParam")) {
        rules
    } else {
        ruleAnnotateParam(rules, default = default)
    }
    spat_unit <- set_default_spat_unit(gobject = gobject,
        spat_unit = spat_unit)
    feat_type <- set_default_feat_type(gobject = gobject,
        spat_unit = spat_unit, feat_type = feat_type)
    x <- getExpression(gobject, spat_unit = spat_unit, feat_type = feat_type,
        values = expression_values, output = "matrix")
    res <- analyzeData(x, param)
    lv <- setdiff(names(res), "cell_ID")
    cols <- ifelse(lv == "level_1", name, sub("^level_", paste0(name, "_L"),
        lv))
    data.table::setnames(res, lv, cols)
    if (!isTRUE(return_gobject)) return(res)

    cell_metadata <- getCellMetadata(gobject, spat_unit = spat_unit,
        feat_type = feat_type, output = "cellMetaObj", copy_obj = TRUE)
    idx <- match(cell_metadata[]$cell_ID, res$cell_ID)
    for (cn in cols) {
        cell_metadata <- .annotate_write(cell_metadata, cn, res[[cn]][idx],
            replace)
    }
    gobject <- setGiotto(gobject, cell_metadata, verbose = FALSE,
        initialize = FALSE)
    update_giotto_params(gobject, description = "_annotate_rules",
        attachments = list(param = param))
}
