# ruleAnnotateParam / analyzeData / annotateByRules: labels from marker
# positivity by an ordered, hierarchical rule table.

.rules_file <- function() {
    f <- system.file("extdata", "gating_immune_broad.csv",
        package = "GiottoClass")
    if (!nzchar(f)) f <- testthat::test_path("..", "..", "inst", "extdata",
        "gating_immune_broad.csv")
    f
}

.rand_pos <- function(n = 3000L, seed = 7L) {
    mk <- c("CD45", "aSMA", "CK", "CD56", "CD3", "CD8", "CD4", "FOXP3",
        "CD68", "CD11c", "CD20")
    set.seed(seed)
    matrix(stats::rbinom(length(mk) * n, 1, 0.35), nrow = length(mk),
        dimnames = list(mk, paste0("c", seq_len(n))))
}

test_that("the example table reproduces mifr's immune_broad_subtyping trees", {
    m <- .rand_pos()
    p <- function(k) m[k, ] == 1
    # mifr gate_main_immune_broad_subtyping()
    main <- data.table::fcase(
        p("CD45"), "Immune",
        !p("CD45") & p("aSMA"), "Stromal",
        !p("CD45") & !p("aSMA") & (p("CK") | p("CD56")), "Tumor/epithelial",
        default = "undefined")
    # mifr gate_immune_immune_broad_subtyping(), "N/A" outside Immune
    imm <- main == "Immune"
    t <- imm & p("CD3")
    nt <- imm & !p("CD3")
    sub <- rep(NA_character_, ncol(m))
    sub[t & p("CD8")] <- "CD8+ T-cell"
    sub[t & !p("CD8") & p("CD4") & p("FOXP3")] <- "T-reg"
    sub[t & !p("CD8") & p("CD4") & !p("FOXP3")] <- "Helper T-cell"
    sub[t & !p("CD8") & !p("CD4")] <- "other/undefined T-cell"
    sub[nt & p("CD68")] <- "macrophage"
    sub[nt & !p("CD68") & p("CD11c")] <- "dendritic"
    sub[nt & !p("CD68") & !p("CD11c") & p("CD20")] <- "B-cell"
    sub[nt & !p("CD68") & !p("CD11c") & !p("CD20") & p("CD56")] <- "NK cell"
    sub[nt & !p("CD68") & !p("CD11c") & !p("CD20") & !p("CD56")] <-
        "other/undefined Leukocyte"

    res <- analyzeData(m, ruleAnnotateParam(.rules_file(),
        default = "undefined"))
    expect_identical(res$cell_ID, colnames(m))
    expect_identical(res$level_1, main)
    expect_identical(res$level_2, sub)
})

test_that("order, or-rows, neg markers, catch-all and default", {
    m <- rbind(A = c(1, 1, 0, 0, 0), B = c(1, 0, 1, 0, 0),
        C = c(0, 0, 0, 1, 0))
    colnames(m) <- paste0("c", 1:5)
    rules <- data.frame(
        label = c("AB", "Aonly", "X", "X"),
        pos = c("A, B", "A", "B", "C"),
        neg = c(NA, "B", NA, NA))
    res <- analyzeData(m, ruleAnnotateParam(rules))
    expect_identical(res$level_1, c("AB", "Aonly", "X", "X", NA))
    res <- analyzeData(m, ruleAnnotateParam(rules, default = "none"))
    expect_identical(res$level_1[5], "none")
    # list columns work too
    rules_l <- data.frame(label = "AB")
    rules_l$pos <- list(c("A", "B"))
    expect_identical(analyzeData(m, ruleAnnotateParam(rules_l))$level_1,
        c("AB", NA, NA, NA, NA))
})

test_that("bad rule tables are errors", {
    m <- rbind(A = c(1, 0))
    colnames(m) <- c("c1", "c2")
    expect_error(ruleAnnotateParam(data.frame(x = 1)), "label and pos")
    expect_error(ruleAnnotateParam(data.frame(label = "a", pos = "A",
        parent = "nope")), "no top-level|not found")
    expect_error(ruleAnnotateParam(data.frame(label = c("a", "b"),
        pos = c("A", "A"), parent = c(NA, "zz"))), "not found")
    expect_error(analyzeData(m, ruleAnnotateParam(data.frame(label = "a",
        pos = "CD99"))), "markers not in the data: CD99")
})

test_that("annotateByRules writes one column per level", {
    m <- .rand_pos(200L)
    g <- createGiottoObject(expression = list(binarized = m), verbose = FALSE)
    g <- annotateByRules(g, .rules_file(), default = "undefined")
    meta <- getCellMetadata(g, output = "data.table")
    ref <- analyzeData(m, ruleAnnotateParam(.rules_file(),
        default = "undefined"))
    expect_identical(meta$cell_types[match(ref$cell_ID, meta$cell_ID)],
        ref$level_1)
    expect_identical(meta$cell_types_L2[match(ref$cell_ID, meta$cell_ID)],
        ref$level_2)
    lab <- annotateByRules(g, .rules_file(), name = "ph",
        return_gobject = FALSE)
    expect_identical(names(lab), c("cell_ID", "ph", "ph_L2"))
    # replace = FALSE keeps existing values where the new labels are NA
    rules2 <- data.frame(label = "CD8 only", pos = "CD8", parent = NA)
    g2 <- annotateByRules(g, rules2, name = "cell_types", replace = FALSE)
    meta2 <- getCellMetadata(g2, output = "data.table")
    cd8 <- m["CD8", meta2$cell_ID] == 1
    expect_true(all(meta2$cell_types[cd8] == "CD8 only"))
    expect_identical(meta2$cell_types[!cd8], meta$cell_types[!cd8])
})
