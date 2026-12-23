# Tests for the giottoMulti class, its construction path, and the id_map
# identity registry.
#
# Scope matches R/gmulti.R: class, gAny dispatch, constructor, @source
# resolution, id_map + @id_sig caching, the @cell_ID / @feat_ID narrowing
# contract, and (stage 3) the @mapping federation API + access layer. The
# view/space recipes arrive later with their own tests.

.mk_minimal <- function(ncell, nfeat) {
    m <- matrix(0, nrow = nfeat, ncol = ncell)
    rownames(m) <- paste0("f", seq_len(nfeat))
    colnames(m) <- paste0("c", seq_len(ncell))
    createGiottoObject(expression = m, verbose = FALSE)
}


# class + gAny dispatch ####

test_that("empty giottoMulti constructs", {
    mg <- new("giottoMulti")
    expect_s4_class(mg, "giottoMulti")
    expect_true(is(mg, "gAny"))
    expect_length(mg, 0L)
    expect_null(mg@id_map$cells)
    expect_identical(spatIDs(mg), character())
    expect_identical(featIDs(mg), character())
})

test_that("giottoMulti declares the full slot set up front", {
    nms <- slotNames("giottoMulti")
    # populated from stage 1
    expect_true(all(c("objects", "id_map", "id_sig", "source") %in% nms))
    # declared now, populated by later stages — see R/gmulti.R header
    expect_true(all(c("mapping", "cell_ID", "feat_ID", "view", "spaces") %in% nms))
})

test_that("empty giottoMulti seeds @mapping with all three axes and joins", {
    mg <- new("giottoMulti")
    expect_named(mg@mapping, c("spat_unit", "feat_type", "values", "join"),
        ignore.order = TRUE)
    expect_length(mg@mapping$spat_unit, 0L)
    expect_length(mg@mapping$feat_type, 0L)
    expect_length(mg@mapping$values, 0L)
})

test_that("giottoMulti is a gAny but deliberately not a giotto", {
    mg <- new("giottoMulti")
    expect_true(is(mg, "gAny"))
    # not contains="giotto": spatial methods must fail loudly rather than
    # read absent slots
    expect_false(is(mg, "giotto"))
})

test_that("gAny inheritance does not change giotto dispatch", {
    g <- .mk_minimal(5, 4)
    expect_true(is(g, "giotto"))
    expect_true(is(g, "gAny"))
    # spatIDs("giotto", ...) still wins
    expect_identical(spatIDs(g), c("c1", "c2", "c3", "c4", "c5"))
})

test_that("populated giottoMulti exposes children", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    mg <- createGiottoMulti(list(a = g1, b = g2))

    expect_s4_class(mg, "giottoMulti")
    expect_identical(names(mg), c("a", "b"))
    expect_length(mg, 2L)
    expect_s4_class(mg[["a"]], "giotto")
    expect_identical(mg[[1]], mg[["a"]])
})

test_that("`[[` on a giottoMulti selects a child, not a slot", {
    g1 <- .mk_minimal(5, 4)
    mg <- createGiottoMulti(list(a = g1))
    # contrast with `[[` on a giotto, which returns slot contents
    expect_s4_class(mg[["a"]], "giotto")
    expect_null(mg[["expression"]])
    expect_type(g1[["expression"]], "list")
})


# constructor validation ####

test_that("createGiottoMulti requires a uniquely named list of giotto", {
    g1 <- .mk_minimal(5, 4)
    expect_error(createGiottoMulti(list(g1)), "names")
    expect_error(createGiottoMulti(list(a = g1, a = g1)), "names")
    expect_error(createGiottoMulti(list(a = "not a giotto")), "giotto")
})

test_that("createGiottoMulti populates instructions", {
    g1 <- .mk_minimal(5, 4)
    mg <- createGiottoMulti(list(a = g1))
    expect_false(is.null(mg@instructions))
})


# id_map identity registry, read via spatIDs / featIDs ####

test_that("id_map namespaces cells globally and leaves feats passthrough", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    mg <- createGiottoMulti(list(a = g1, b = g2))

    # one entry per spat_unit handle: locals by sample, globals in order
    cells <- mg@id_map$cells$cell
    expect_length(cells$global, 8L)
    expect_identical(names(cells$local), c("a", "b"))
    expect_identical(cells$offsets, c(a = 0, b = 5))
    expect_true(all(grepl("^[ab]::c[0-9]+$", cells$global)))

    # one entry per feat_type handle: each sample's own features, which
    # carry no namespace
    feats <- mg@id_map$feats$rna
    expect_identical(names(feats$local), c("a", "b"))
    expect_identical(feats$local$a, paste0("f", 1:4))
})

test_that("featIDs reads the named feat_type", {
    g <- .mk_minimal(5, 4)
    m <- matrix(0, 2, 5, dimnames = list(c("p1", "p2"), paste0("c", 1:5)))
    g <- setExpression(g, createExprObj(m, spat_unit = "cell",
        feat_type = "protein", name = "raw"), verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = .mk_minimal(3, 4)))
    expect_identical(featIDs(mg), paste0("f", 1:4))
    expect_identical(featIDs(mg, feat_type = "protein"), c("p1", "p2"))
    expect_error(featIDs(mg, feat_type = "nope"), "not declared")
})

test_that("a renamed child feature rebuilds the feature map", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg@objects$a <- remapIDs(mg@objects$a, ids = "feat",
        rename = c(f1 = "F1"))
    mg <- initialize(mg)
    expect_identical(featIDs(mg, samples = "a"), c("F1", paste0("f", 2:4)))
    expect_identical(featIDs(mg), c("F1", paste0("f", 2:4), "f1"))
})

test_that("spatIDs on a giottoMulti returns global ids, local on request", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    mg <- createGiottoMulti(list(a = g1, b = g2))

    expect_identical(spatIDs(mg),
        c(paste0("a::c", 1:5), paste0("b::c", 1:3)))
    expect_identical(spatIDs(mg, local = TRUE),
        c(paste0("c", 1:5), paste0("c", 1:3)))
})

test_that("spatIDs honors samples= to restrict to children", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_identical(spatIDs(mg, samples = "b"), paste0("b::c", 1:3))
    expect_length(spatIDs(mg, samples = c("a", "b")), 8L)
    expect_error(spatIDs(mg, samples = "nope"), "unknown sample")
})

test_that("featIDs uniques by default, long form on request", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    # features are a shared vocabulary: 4 uniques across both children
    expect_identical(featIDs(mg), paste0("f", 1:4))
    expect_length(featIDs(mg, uniques = FALSE), 8L)
    expect_identical(featIDs(mg, samples = "a"), paste0("f", 1:4))
})

test_that("spatIDs on giotto is unaffected by the giottoMulti method", {
    g <- .mk_minimal(5, 4)
    expect_identical(spatIDs(g), paste0("c", 1:5))
    expect_identical(featIDs(g), paste0("f", 1:4))
})


# id_map caching: fast-path initialize ####

test_that("constructor populates id_sig alongside id_map", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    mg <- createGiottoMulti(list(a = g1, b = g2))

    # id_sig is a per-child list of cell/feat lengths
    expect_identical(names(mg@id_sig), c("a", "b"))
    expect_identical(mg@id_sig$a$cell, lengths(g1@cell_ID))
    expect_identical(mg@id_sig$a$feat, lengths(g1@feat_ID))
    expect_identical(mg@id_sig$b$cell, lengths(g2@cell_ID))
})

test_that("initialize fast-path: id_map unchanged when children unchanged", {
    g1 <- .mk_minimal(5, 4)
    mg <- createGiottoMulti(list(a = g1))
    before <- mg@id_map

    # mutate id_map to detect whether a rebuild fired
    mg@id_map$cells$cell$global <- "sentinel"
    mg2 <- initialize(mg)
    # children and mapping unchanged, so the mutated id_map is kept
    expect_identical(mg2@id_map$cells$cell$global, "sentinel")
})

test_that("initialize rebuilds id_map when child length signature changes", {
    g1 <- .mk_minimal(5, 4)
    mg <- createGiottoMulti(list(a = g1))
    expect_length(mg@id_map$cells$cell$global, 5L)

    # swap in a child with a different cell count — simulates direct mutation
    g1_smaller <- .mk_minimal(2, 4)
    mg@objects$a <- g1_smaller

    mg2 <- initialize(mg)
    # signature changed -> full rebuild
    expect_length(mg2@id_map$cells$cell$global, 2L)
    expect_identical(mg2@id_sig$a$cell, lengths(g1_smaller@cell_ID))
})

test_that("clearing @id_sig forces a rebuild even when length matches", {
    g1 <- .mk_minimal(5, 4)
    mg <- createGiottoMulti(list(a = g1))

    # mutate id_map manually
    mg@id_map$cells$cell$global <- "sentinel"
    # signatures still match children's actual lengths, so initialize fast-paths
    expect_identical(initialize(mg)@id_map$cells$cell$global, "sentinel")
    # clearing @id_sig before initialize forces a full rebuild
    mg@id_sig <- list()
    expect_length(initialize(mg)@id_map$cells$cell$global, 5L)
})

test_that("a same-length rename of a child's IDs rebuilds id_map", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg@objects$a <- remapIDs(mg@objects$a, rename = c(c1 = "z1"))
    mg <- initialize(mg)
    expect_identical(spatIDs(mg)[1:2], c("a::z1", "a::c2"))
    expect_identical(mg@id_map$cells$cell$local$a[[1L]], "z1")
})

test_that("a mapping edit rebuilds id_map for its handles", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "spat_unit", "only_b") <- c(a = NA, b = "cell")
    expect_identical(spatIDs(mg, spat_unit = "only_b"), paste0("b::c", 1:3))
    gmultiMapping(mg, "spat_unit", "only_b") <- NULL
    expect_null(mg@id_map$cells$only_b)
})

test_that("reads through the multi take the cached globals", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    # IDs identical to a sample's cached ones come back from the cache
    mg@id_map$cells$cell$global <- toupper(mg@id_map$cells$cell$global)
    expect_identical(colnames(getExpression(mg)[]),
        c(paste0("A::C", 1:5), paste0("B::C", 1:3)))
    # reordered or narrowed IDs the sample holds are looked up in it
    expect_identical(.gm_with_id_map(mg, remapIDs(c("c2", "c1"),
        namespace = "a")), c("A::C2", "A::C1"))
    # IDs it does not hold are namespaced as usual
    expect_identical(.gm_with_id_map(mg, remapIDs(c("c2", "zz"),
        namespace = "a")), c("a::c2", "a::zz"))
    # and so are queries too small for a lookup to pay
    big <- createGiottoMulti(list(a = .mk_minimal(100, 4)))
    big@id_map$cells$cell$global <- toupper(big@id_map$cells$cell$global)
    expect_identical(.gm_with_id_map(big, remapIDs(c("c9", "c3"),
        namespace = "a")), c("a::c9", "a::c3"))
    expect_identical(.gm_with_id_map(big, remapIDs(paste0("c", 10:1),
        namespace = "a")), paste0("A::C", 10:1))
    # outside a read, nothing is cached
    expect_identical(remapIDs(mg@objects$a@cell_ID$cell, namespace = "a"),
        paste0("a::c", 1:5))
})

test_that("bare re-init does not require re-supplying children", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4)))
    mg2 <- initialize(mg)
    expect_identical(names(mg2), "a")
    expect_length(mg2, 1L)
})


# @source slot + acquisition + validation ####

test_that("giottoMulti has @source slot defaulting to NULL", {
    g <- .mk_minimal(5, 4)
    mg <- createGiottoMulti(list(a = g))
    expect_true("source" %in% slotNames("giottoMulti"))
    expect_null(mg@source)
})

test_that("multi inherits source from first sourced child", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    fake <- structure(list(tag = "src1"), class = "fakeSource")
    g1@source <- fake

    mg <- createGiottoMulti(list(a = g1, b = g2))
    expect_identical(mg@source, fake)
})

test_that("createGiottoMulti accepts explicit source arg", {
    g <- .mk_minimal(5, 4)
    fake <- structure(list(tag = "explicit"), class = "fakeSource")
    mg <- createGiottoMulti(list(a = g), source = fake)
    expect_identical(mg@source, fake)
})

test_that("mixed-class child sources error at construction", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    g1@source <- structure(list(), class = "srcA")
    g2@source <- structure(list(), class = "srcB")
    expect_error(
        createGiottoMulti(list(a = g1, b = g2)),
        "different classes"
    )
})

test_that("explicit source class mismatch with children errors", {
    g <- .mk_minimal(5, 4)
    g@source <- structure(list(), class = "srcA")
    expect_error(
        createGiottoMulti(list(a = g),
            source = structure(list(), class = "srcB")),
        "does not match"
    )
})

test_that("explicit source is accepted when no child carries one", {
    g <- .mk_minimal(5, 4)
    fake <- structure(list(), class = "srcB")
    mg <- createGiottoMulti(list(a = g), source = fake)
    expect_identical(mg@source, fake)
})


# @mapping auto-discovery ####
# Discovery is here (not with the rest of the federation API) because the
# narrowing contract below depends on it: .gm_narrowing_keys() treats
# @mapping as the authoritative key universe.

test_that("construction auto-discovers the symmetric trivial mapping", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    m <- mg@mapping
    expect_identical(names(m$spat_unit), "cell")
    expect_identical(names(m$feat_type), "rna")
    # every sample is keyed; participating samples map handle -> their own
    # child-level name
    expect_identical(m$spat_unit$cell, c(a = "cell", b = "cell"))
    expect_identical(m$feat_type$rna, c(a = "rna", b = "rna"))
    # values axis is seeded to the ingest convention
    expect_identical(m$values$raw, c(a = "raw", b = "raw"))
})

test_that("discovery keys every sample; non-carriers get the NA sentinel", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    # give g1 an extra spat_unit g2 doesn't have
    e_extra <- g1@expression$cell$rna$raw
    spatUnit(e_extra) <- "extra"
    g1@expression$extra <- list(rna = list(raw = e_extra))
    g1@cell_ID$extra <- g1@cell_ID$cell
    g1 <- initialize(g1)

    mg <- createGiottoMulti(list(a = g1, b = g2))
    m <- mg@mapping
    # the shared handle keys both; the a-only handle keys both, with b as
    # a declared skip rather than simply absent
    expect_identical(m$spat_unit$cell, c(a = "cell", b = "cell"))
    expect_identical(m$spat_unit$extra, c(a = "extra", b = NA_character_))
})

test_that("a user-set mapping survives bare re-init", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4)))
    mg@mapping$spat_unit <- list(custom = c(a = "cell"))
    expect_identical(names(initialize(mg)@mapping$spat_unit), "custom")
})


# @cell_ID / @feat_ID narrowing contract ####

test_that("subset narrows @cell_ID and is non-destructive on the parent", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    keep <- c("a::c1", "a::c2", "b::c1")

    mg2 <- subset(mg, cells = keep)
    expect_identical(spatIDs(mg2), keep)
    expect_identical(names(mg2@cell_ID), "cell")
    # value semantics: the original is the widen-back handle
    expect_length(spatIDs(mg), 8L)
})

test_that("subset narrows @feat_ID", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg2 <- subset(mg, features = c("f1", "f2"))
    expect_identical(featIDs(mg2), c("f1", "f2"))
    expect_identical(names(mg2@feat_ID), "rna")
})

test_that("the identity registry is never narrowed by subset", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg2 <- subset(mg, cells = c("a::c1"))
    # @id_map still covers every child ID; only the read path narrows
    expect_length(mg2@id_map$cells$cell$global, 8L)
    expect_identical(spatIDs(mg2), "a::c1")
})

test_that("narrowing keys come from @mapping, not the empty joint slots", {
    # Regression guard: deriving keys from the lazily-populated joint slots
    # alone makes a default-scoped subset() record nothing and silently
    # no-op, since those slots are empty on a fresh multi.
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4)))
    expect_length(mg@expression, 0L) # joint cache genuinely empty
    expect_identical(.gm_narrowing_keys(mg, "spat_unit"), "cell")

    mg_nomap <- mg
    mg_nomap@mapping <- list(spat_unit = list(), feat_type = list())
    expect_length(.gm_narrowing_keys(mg_nomap, "spat_unit"), 0L)
})

test_that("subset composes additively across calls", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg2 <- subset(mg, cells = c("a::c1", "a::c2", "b::c1"))
    mg3 <- subset(mg2, cells = c("a::c2", "b::c1", "b::c2"))
    # intersection of the two narrowings, not replacement
    expect_identical(spatIDs(mg3), c("a::c2", "b::c1"))
})

test_that("subset silently ignores globals absent from the registry", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4)))
    mg2 <- subset(mg, cells = c("a::c1", "nope::c9"))
    expect_identical(spatIDs(mg2), "a::c1")
})

test_that("spatIDs narrowing respects samples= and local=", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg2 <- subset(mg, cells = c("a::c1", "a::c2", "b::c1"))
    expect_identical(spatIDs(mg2, samples = "a"), c("a::c1", "a::c2"))
    expect_identical(spatIDs(mg2, samples = "b"), "b::c1")
    expect_identical(spatIDs(mg2, local = TRUE), c("c1", "c2", "c1"))
})

test_that("a population change resets narrowing", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4)))
    mg2 <- subset(mg, cells = "a::c1")
    expect_identical(spatIDs(mg2), "a::c1")

    # replacing a child with a different cell count changes @id_sig, which
    # invalidates a narrowing recorded against the old population
    mg2@objects$a <- .mk_minimal(3, 4)
    mg3 <- initialize(mg2)
    expect_null(mg3@cell_ID)
    expect_length(spatIDs(mg3), 3L)
})

test_that("children are never mutated by a subset on the parent", {
    g1 <- .mk_minimal(5, 4)
    mg <- createGiottoMulti(list(a = g1, b = .mk_minimal(3, 4)))
    mg2 <- subset(mg, cells = "a::c1")
    expect_identical(spatIDs(mg2@objects$a), paste0("c", 1:5))
    expect_identical(spatIDs(mg2@objects$b), paste0("c", 1:3))
})

.mk_grouped_multi <- function() {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    addCellMetadata(mg,
        new_metadata = data.frame(cell_ID = spatIDs(mg),
            grp = c(1, 1, 2, 2, 2, 2, 2, 2)),
        by_column = TRUE, column_cell_ID = "cell_ID")
}

test_that("an eager predicate subset is evaluated once into frozen IDs", {
    mg <- .mk_grouped_multi()
    mg2 <- suppressMessages(subset(mg, grp == 1))
    expect_identical(mg2@cell_ID$cell, c("a::c1", "a::c2"))
    # no view is recorded: the narrowing is the ID set, not a rule
    expect_length(giottoViews(mg2), 0L)
    # composes with `cells =` and `negate`
    mg3 <- subset(mg, grp == 1, negate = TRUE,
        cells = c("a::c1", "a::c3", "b::c1"))
    expect_identical(spatIDs(mg3), c("a::c3", "b::c1"))
})

test_that("subset names the samples it empties, and keeps them", {
    mg <- .mk_grouped_multi()
    expect_message(mg2 <- subset(mg, grp == 1), "sample\\(s\\) b")
    expect_identical(names(mg2), c("a", "b"))
    expect_output(show(mg2), "b: 0 / 3 cells")
    # a sample's locations are still read by name; the emptied one has none
    expect_length(getSpatialLocations(mg2, samples = "a")[]$cell_ID, 2L)
    expect_error(getSpatialLocations(mg2, samples = "b"), "no spatial locations in scope")
    # on a subset multi, only a sample that still had cells is reported
    expect_no_message(subset(mg2, cells = spatIDs(mg2)))
    mg3 <- suppressMessages(subset(mg, cells = c("a::c1", "b::c1")))
    expect_message(subset(mg3, cells = "a::c1"), "sample\\(s\\) b")
})

test_that("`[[` returns the child as stored; the multi's reads carry the subset", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg2 <- suppressMessages(subset(mg, cells = c("a::c1", "a::c3")))
    expect_identical(spatIDs(mg2[["a"]]), paste0("c", 1:5))
    # an emptied child is still the whole child
    expect_identical(spatIDs(mg2[["b"]]), paste0("c", 1:3))
    expect_identical(spatIDs(mg2), c("a::c1", "a::c3"))
})

test_that("`[[<-` edits children until the multi holds results", {
    mk <- function() {
        createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    }
    # views and spaces are resolved on read, so they do not block an edit
    mg <- subset(mk(), leiden_clus == 1, view = "v")
    mg[["a"]] <- .mk_minimal(4, 4)
    expect_identical(spatIDs(mg[["a"]]), paste0("c", 1:4))
    mg[["c"]] <- .mk_minimal(2, 4)
    expect_identical(names(mg), c("a", "b", "c"))

    # a joint result was built over the current children
    mg <- mk()
    mg <- setExpression(mg, getExpression(mg), name = "raw", verbose = FALSE)
    expect_error(mg[["a"]] <- .mk_minimal(4, 4), "expression")
    expect_error(mg[["c"]] <- .mk_minimal(2, 4), "cannot add or replace")

    # so was the frozen subset, which an edit would otherwise silently clear
    mg <- suppressMessages(subset(mk(), cells = "a::c1"))
    expect_error(mg[["a"]] <- .mk_minimal(4, 4), "subset")
    expect_identical(mg@cell_ID$cell, "a::c1")
})

test_that("`[` keeps the narrowing of the children it keeps", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg2 <- subset(mg, cells = c("a::c1", "b::c2"))
    sub <- mg2["a"]
    expect_identical(sub@cell_ID$cell, "a::c1")
    expect_identical(spatIDs(sub), "a::c1")
})

test_that("a cell subset narrows only its own spat_unit", {
    g <- .mk_minimal(5, 4)
    m <- matrix(0, 4, 3, dimnames = list(paste0("f", 1:4), paste0("n", 1:3)))
    g <- setExpression(g, createExprObj(m, spat_unit = "nuc",
        feat_type = "rna", name = "raw"), verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = .mk_minimal(3, 4)))

    # default unit: `nuc`, whose IDs differ, is left alone
    x <- suppressMessages(subset(mg, cells = "a::c1"))
    expect_identical(names(x@cell_ID), "cell")
    # another unit starts from that unit's own IDs, read from the children
    y <- subset(mg, cells = c("a::n1", "a::c1"), spat_unit = "nuc")
    expect_identical(y@cell_ID$nuc, "a::n1")
    expect_identical(spatIDs(y, spat_unit = "cell"),
        c(paste0("a::c", 1:5), paste0("b::c", 1:3)))
    # spatIDs reads the named unit, not the registry's default one
    expect_identical(spatIDs(mg, spat_unit = "nuc"), paste0("a::n", 1:3))
    expect_identical(spatIDs(y, spat_unit = "nuc"), "a::n1")
})


# narrowing applies on read through the gAny accessors ####

test_that("a joint expression matrix is filtered on read by @cell_ID", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    # write a joint matrix spanning both children
    ids <- spatIDs(mg)
    m <- matrix(1, nrow = 4, ncol = length(ids),
        dimnames = list(paste0("f", 1:4), ids))
    mg <- setExpression(mg, createExprObj(m, spat_unit = "cell",
        feat_type = "rna", name = "raw"), verbose = FALSE)
    expect_identical(ncol(getExpression(mg, output = "matrix")), 8L)

    mg2 <- subset(mg, cells = c("a::c1", "b::c1"))
    got <- getExpression(mg2, output = "matrix")
    expect_identical(colnames(got), c("a::c1", "b::c1"))
})

test_that(".gm_apply_view is a no-op on a plain giotto", {
    g <- .mk_minimal(5, 4)
    e <- getExpression(g, output = "exprObj")
    expect_identical(.gm_apply_view(e, g), e)
})


# ============================================================================
# stage 3 — @mapping federation API + access layer
# ============================================================================

# gmultiMapping accessor ####

test_that("gmultiMapping returns the full mapping or one axis", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_identical(gmultiMapping(mg), mg@mapping)
    expect_identical(gmultiMapping(mg, "spat_unit"), mg@mapping$spat_unit)
    expect_identical(gmultiMapping(mg, "values"), mg@mapping$values)
})

test_that("gmultiMapping returns one handle's entry, or says it is undeclared", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "spat_unit", "only_b") <- c(a = NA, b = "cell")
    # as declared, skips included
    expect_identical(gmultiMapping(mg, "spat_unit", "only_b"),
        c(a = NA, b = "cell"))
    expect_identical(gmultiMapping(mg, "join", "rna"), "inner")
    expect_error(gmultiMapping(mg, "spat_unit", "nope"),
        "spat_unit 'nope' is not declared in @mapping \\(declared: ")
    expect_error(gmultiMapping(mg, "join", "nope"),
        "feat_type 'nope' is not declared")
})

test_that("gmultiMapping<- full replacement validates and assigns", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    m <- gmultiMapping(mg)
    names(m$spat_unit) <- "unified"
    gmultiMapping(mg) <- m
    expect_identical(names(gmultiMapping(mg, "spat_unit")), "unified")
})

test_that("gmultiMapping<- NULL triggers fresh auto-discovery", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    m <- gmultiMapping(mg)
    names(m$spat_unit) <- "unified"
    gmultiMapping(mg) <- m
    gmultiMapping(mg) <- NULL
    expect_identical(names(gmultiMapping(mg, "spat_unit")), "cell")
    expect_identical(names(gmultiMapping(mg, "values")), "raw")
})

test_that("axis-scoped setter replaces just one axis", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "spat_unit") <-
        list(unified = c(a = "cell", b = "cell"))
    expect_identical(names(gmultiMapping(mg, "spat_unit")), "unified")
    # other axes untouched
    expect_identical(names(gmultiMapping(mg, "feat_type")), "rna")
    expect_identical(names(gmultiMapping(mg, "values")), "raw")
})

test_that("entry-scoped setter replaces one handle's per-sample vector", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "values", "raw") <- c(a = "raw", b = NA)
    expect_identical(gmultiMapping(mg, "values")$raw,
        c(a = "raw", b = NA_character_))
})

test_that("entry-scoped setter with NULL drops that entry", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "values", "raw") <- NULL
    expect_length(gmultiMapping(mg, "values"), 0L)
})

# validation ####

test_that("gmultiMapping<- rejects unknown sample names", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_error(
        gmultiMapping(mg, "spat_unit", "cell") <-
            c(a = "cell", b = "cell", nope = "cell"),
        "unknown sample")
})

test_that("gmultiMapping<- enforces the every-entry-keys-every-sample rule", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_error(
        gmultiMapping(mg, "spat_unit", "cell") <- c(a = "cell"),
        "does not key sample")
})

test_that("gmultiMapping<- rejects child names that don't exist", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_error(
        gmultiMapping(mg, "spat_unit", "cell") <-
            c(a = "cell", b = "nucleus"),
        "not present")
})

test_that("NA sentinel passes validation (deliberate skip)", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_no_error(
        gmultiMapping(mg, "spat_unit", "cell") <- c(a = "cell", b = NA))
})

test_that("declaring a 'scaled' values federation warns on cbind validity", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    for (g in c("g1", "g2")) {
        gg <- get(g)
        e <- gg@expression$cell$rna$raw
        objName(e) <- "scaled"
        gg@expression$cell$rna$scaled <- e
        assign(g, gg)
    }
    mg <- createGiottoMulti(list(a = g1, b = g2))
    expect_warning(
        gmultiMapping(mg, "values", "zsc") <- c(a = "scaled", b = "scaled"),
        "not.*comparable|comparable")
})

# invalidation + block-on-expansion ####

test_that("mapping edit invalidates only the affected universe", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    e <- getExpression(mg)
    mg <- setExpression(mg, e, name = "raw", verbose = FALSE)
    expect_length(.list_expression_names(mg,
        spat_unit = "cell", feat_type = "rna"), 1L)

    # editing an unrelated (new, unmaterialized) handle leaves it alone
    gmultiMapping(mg, "spat_unit", "other") <- c(a = NA_character_,
        b = NA_character_)
    expect_length(.list_expression_names(mg,
        spat_unit = "cell", feat_type = "rna"), 1L)

    # editing the materialized universe's own entry (non-expansion: a
    # shrink) drops the joint content for it
    gmultiMapping(mg, "spat_unit", "cell") <- c(a = "cell", b = NA)
    expect_length(mg@expression, 0L)
})

test_that("participation expansion is blocked once a universe materializes", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "values", "raw") <- c(a = "raw", b = NA)
    e <- getExpression(mg)
    mg <- setExpression(mg, e, name = "raw", verbose = FALSE)

    expect_error(
        gmultiMapping(mg, "values", "raw") <- c(a = "raw", b = "raw"),
        "cannot expand participation")

    # dropping the joint content unblocks the re-declaration
    mg@expression <- NULL
    expect_no_error(
        gmultiMapping(mg, "values", "raw") <- c(a = "raw", b = "raw"))
})

test_that("expanding an unmaterialized universe is fine", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "values", "raw") <- c(a = "raw", b = NA)
    expect_no_error(
        gmultiMapping(mg, "values", "raw") <- c(a = "raw", b = "raw"))
})

# child-add auto-seeding (plan Q1) ####

test_that("[[<- auto-seeds the new sample on every axis", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg[["c"]] <- .mk_minimal(2, 4)
    m <- gmultiMapping(mg)
    expect_identical(m$spat_unit$cell,
        c(a = "cell", b = "cell", c = "cell"))
    expect_identical(m$values$raw, c(a = "raw", b = "raw", c = "raw"))
})

test_that("[[<- seeds NA for a handle the new child lacks", {
    g1 <- .mk_minimal(5, 4)
    e_extra <- g1@expression$cell$rna$raw
    spatUnit(e_extra) <- "extra"
    g1@expression$extra <- list(rna = list(raw = e_extra))
    g1@cell_ID$extra <- g1@cell_ID$cell
    g1 <- initialize(g1)
    mg <- createGiottoMulti(list(a = g1))

    mg[["b"]] <- .mk_minimal(3, 4)
    m <- gmultiMapping(mg)
    expect_identical(m$spat_unit$extra, c(a = "extra", b = NA_character_))
    expect_identical(m$spat_unit$cell, c(a = "cell", b = "cell"))
})

test_that("re-init seeds NA into a materialized universe (expansion blocked)", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    e <- getExpression(mg)
    mg <- setExpression(mg, e, name = "raw", verbose = FALSE)

    # `[[<-` refuses once joint results exist, so add the child directly
    mg@objects[["c"]] <- .mk_minimal(2, 4)
    mg <- initialize(mg)
    m <- gmultiMapping(mg)
    # materialized universes get the NA skip; opting in = drop + re-declare
    expect_identical(unname(m$values$raw["c"]), NA_character_)
    expect_identical(unname(m$spat_unit$cell["c"]), NA_character_)
})

test_that("a user-removed handle is not re-added by bare re-init", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "values", "raw") <- NULL
    mg2 <- initialize(mg)
    expect_length(gmultiMapping(mg2, "values"), 0L)
})

# assembly — identity tags, participation stamp, error paths ####

test_that("assembled joint expression carries the federation handles", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    # unify under parent-namespace handles that differ from child names
    gmultiMapping(mg, "spat_unit") <- list(joint_cell = c(a = "cell", b = "cell"))
    gmultiMapping(mg, "feat_type") <- list(joint_rna = c(a = "rna", b = "rna"))

    e <- getExpression(mg)
    # Q5c: tags describe the federation, not whichever child sorted first
    expect_identical(spatUnit(e), "joint_cell")
    expect_identical(featType(e), "joint_rna")
    expect_identical(objName(e), "raw")
    expect_identical(prov(e), "joint_cell")
})

test_that("assembled joint expression stamps the participation set", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    e <- getExpression(mg)
    stamp <- e@misc$gmulti
    expect_identical(stamp$participation, c("a", "b"))
    expect_identical(stamp$resolved$a,
        list(su = "cell", ft = "rna", values = "raw"))
})

test_that("assembled joint cell metadata carries handles and list_ID", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "spat_unit") <- list(joint_cell = c(a = "cell", b = "cell"))
    cm <- getCellMetadata(mg)
    expect_identical(spatUnit(cm), "joint_cell")
    dt <- cm[]
    expect_identical(unique(dt$list_ID), c("a", "b"))
    expect_identical(nrow(dt), 8L)
})

test_that("NA sentinel: a declared skip is excluded without error", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "values", "raw") <- c(a = "raw", b = NA)
    e <- getExpression(mg)
    expect_identical(ncol(e[]), 5L)
    expect_identical(e@misc$gmulti$participation, "a")
})

test_that("a keyed child missing the values entry errors loudly by default", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    names(g2@expression$cell$rna) <- "counts"
    mg <- createGiottoMulti(list(a = g1, b = g2))
    # discovery keys b at "raw" even though its matrix is named "counts" —
    # the first read must fail loudly naming the sample, not silently drop
    expect_error(getExpression(mg), "unsatisfiable.*b|b.*unsatisfiable")
})

test_that("the unsatisfiable-child remedy of re-pointing the entry works", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    names(g2@expression$cell$rna) <- "counts"
    mg <- createGiottoMulti(list(a = g1, b = g2))
    gmultiMapping(mg, "values", "raw") <- c(a = "raw", b = "counts")
    e <- getExpression(mg)
    expect_identical(ncol(e[]), 8L)
    expect_identical(e@misc$gmulti$resolved$b$values, "counts")
})

# Samples with a second spatial unit that has polygons but no expression, as
# nuclei usually do.
.mk_with_nuclei <- function(ncell, nfeat) {
    g <- .mk_minimal(ncell, nfeat)
    sq <- data.table::rbindlist(lapply(seq_len(ncell), function(i) {
        data.table::data.table(poly_ID = paste0("c", i),
            x = i + c(0, 0.5, 0.5, 0), y = c(0, 0, 0.5, 0.5))
    }))
    gp <- createGiottoPolygon(sq, name = "nucleus", verbose = FALSE)
    setPolygonInfo(g, gp, verbose = FALSE, initialize = TRUE)
}

test_that("expression no sample holds is not listed or visited", {
    mg <- suppressMessages(createGiottoMulti(list(a = .mk_with_nuclei(5, 4),
        b = .mk_with_nuclei(3, 4))))
    ex <- objManifest(mg, slots = "expression", output = "data.table")
    expect_identical(ex$spat_unit, "cell")
    # filterGiotto() subsets every spat_unit and feat_type this way
    s <- subsetGiotto(mg, spat_unit = "cell", feat_type = "rna",
        cell_ids = c("a::c1", "a::c2", "b::c1"), feat_ids = c("f1", "f2"),
        spat_unit_fsub = ":all:", feat_type_ssub = ":all:", verbose = FALSE)
    expect_setequal(spatIDs(s), c("a::c1", "a::c2", "b::c1"))
})

# joins + the panel profile (adr/0010) ####

.mk_panels <- function() {
    g1 <- .mk_minimal(5, 4)
    m2 <- matrix(1, nrow = 3, ncol = 3)
    rownames(m2) <- paste0("f", 1:3)
    colnames(m2) <- paste0("c", 1:3)
    g2 <- createGiottoObject(expression = m2, verbose = FALSE)
    list(a = g1, b = g2)
}

test_that("construction seeds an inner join and reports differing panels", {
    expect_message(mg <- createGiottoMulti(.mk_panels()),
        "panels differ.*3 shared of 4")
    expect_identical(gmultiMapping(mg, "join"), c(rna = "inner"))
    # identical panels say nothing
    expect_no_message(createGiottoMulti(list(a = .mk_minimal(5, 4),
        b = .mk_minimal(3, 4))))
})

test_that("panels sharing under half their features warn", {
    g1 <- .mk_minimal(5, 4)
    m2 <- matrix(1, nrow = 4, ncol = 3,
        dimnames = list(c("f1", "x2", "x3", "x4"), paste0("c", 1:3)))
    g2 <- createGiottoObject(expression = m2, verbose = FALSE)
    expect_warning(expect_message(createGiottoMulti(list(a = g1, b = g2)),
        "1 shared of 7"), "under half")
})

test_that("reads stay silent and follow the recorded join", {
    mg <- suppressMessages(createGiottoMulti(.mk_panels()))
    expect_no_message(e <- getExpression(mg))
    expect_identical(rownames(e[]), paste0("f", 1:3))
    expect_identical(ncol(e[]), 8L)
    expect_identical(e@misc$gmulti$join, "inner")
    # the same read returns the same shape every time
    expect_identical(getExpression(mg)[], e[])
    # an inner join adds no measured columns
    fm <- getFeatureMetadata(mg, output = "data.table")
    expect_identical(fm$feat_ID, paste0("f", 1:3))
    expect_false(any(startsWith(names(fm), "measured_")))
})

test_that("an outer join keeps every feature and records what was measured", {
    mg <- suppressMessages(createGiottoMulti(.mk_panels()))
    expect_message(gmultiMapping(mg, "join", "rna") <- "outer",
        "outer join keeps all 4")
    e <- getExpression(mg)
    expect_identical(nrow(e[]), 4L)
    # b lacks f4 — a 0, told apart from a measured 0 by feature metadata
    expect_true(all(e[]["f4", startsWith(colnames(e[]), "b::")] == 0))
    fm <- getFeatureMetadata(mg, output = "data.table")
    expect_identical(fm$feat_ID, paste0("f", 1:4))
    expect_identical(fm$measured_a, rep(TRUE, 4L))
    expect_identical(fm$measured_b, c(TRUE, TRUE, TRUE, FALSE))
})

test_that("feature metadata carries only the columns its samples agree on", {
    ann <- function(g, col, v) {
        addFeatMetadata(g, new_metadata = stats::setNames(v,
            paste0("f", seq_along(v))), vector_name = col)
    }
    p <- .mk_panels()
    # an annotation that describes each feature the same way everywhere
    p$a <- ann(p$a, "biotype", c("x", "y", "z", "w"))
    p$b <- ann(p$b, "biotype", c("x", "y", "z"))
    # a per-sample result, which differs on shared features
    p$a <- ann(p$a, "hvf", c("yes", "no", "yes", "no"))
    p$b <- ann(p$b, "hvf", c("no", "no", "yes"))
    # a column only one sample has
    p$a <- ann(p$a, "note", c("n1", "n2", "n3", "n4"))
    mg <- suppressMessages(createGiottoMulti(p))

    fm <- getFeatureMetadata(mg, output = "data.table")
    expect_identical(names(fm), c("feat_ID", "biotype"))
    expect_identical(fm$biotype, c("x", "y", "z"))

    # an outer join takes a feature only one sample measured from that sample
    suppressMessages(gmultiMapping(mg, "join", "rna") <- "outer")
    fm <- getFeatureMetadata(mg, output = "data.table")
    expect_identical(fm$biotype, c("x", "y", "z", "w"))
    expect_false(any(c("hvf", "note") %in% names(fm)))
})

test_that("changing a join drops that feature type's joint content", {
    mg <- suppressMessages(createGiottoMulti(.mk_panels()))
    mg <- setExpression(mg, getExpression(mg), name = "raw", verbose = FALSE)
    expect_length(mg@expression, 1L)
    suppressMessages(gmultiMapping(mg, "join", "rna") <- "outer")
    expect_length(mg@expression$cell$rna, 0L)
})

test_that("join edits are validated", {
    mg <- suppressMessages(createGiottoMulti(.mk_panels()))
    expect_error(gmultiMapping(mg, "join", "rna") <- "left",
        "inner.*outer")
    expect_error(gmultiMapping(mg, "join", "protein") <- "outer",
        "not declared")
    # dropping a recorded join reseeds the default
    suppressMessages(gmultiMapping(mg, "join", "rna") <- "outer")
    suppressMessages(gmultiMapping(mg, "join", "rna") <- NULL)
    expect_identical(gmultiMapping(mg, "join"), c(rna = "inner"))
})

test_that("a feature type added to the mapping is seeded an inner join", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "feat_type") <- list(rna = c(a = "rna", b = "rna"),
        alias = c(a = "rna", b = NA_character_))
    expect_identical(gmultiMapping(mg, "join"),
        c(rna = "inner", alias = "inner"))
    gmultiMapping(mg, "feat_type", "alias") <- NULL
    expect_identical(gmultiMapping(mg, "join"), c(rna = "inner"))
})

test_that("an inner join over disjoint panels errors, naming the remedy", {
    g1 <- .mk_minimal(5, 4)
    m2 <- matrix(1, nrow = 2, ncol = 3,
        dimnames = list(c("x1", "x2"), paste0("c", 1:3)))
    g2 <- createGiottoObject(expression = m2, verbose = FALSE)
    mg <- suppressWarnings(suppressMessages(
        createGiottoMulti(list(a = g1, b = g2))))
    expect_error(getExpression(mg), "share no features.*outer")
})

test_that("joint cell metadata unions the samples' columns with NA", {
    g1 <- .mk_minimal(5, 4)
    g1 <- addCellMetadata(g1, new_metadata = data.frame(cell_ID = spatIDs(g1),
        only_a = 1:5), by_column = TRUE, column_cell_ID = "cell_ID")
    mg <- createGiottoMulti(list(a = g1, b = .mk_minimal(3, 4)))
    cm <- getCellMetadata(mg, output = "data.table")
    expect_identical(nrow(cm), 8L)
    expect_identical(cm[list_ID == "b"]$only_a, rep(NA_integer_, 3L))
})

# the mapping is the only federation path (adr/0010) ####

test_that("an undeclared handle errors on every axis, even when a child has it", {
    g1 <- .mk_minimal(5, 4)
    g2 <- .mk_minimal(3, 4)
    for (nm in c("g1", "g2")) {
        g <- get(nm)
        e <- g@expression$cell$rna$raw
        objName(e) <- "normalized"
        g@expression$cell$rna$normalized <- e
        assign(nm, g)
    }
    mg <- createGiottoMulti(list(a = g1, b = g2))
    # child normalized matrices are not seeded, and not scanned for
    expect_identical(names(gmultiMapping(mg, "values")), "raw")
    expect_error(getExpression(mg, values = "normalized"),
        "values 'normalized' is not declared")
    expect_error(getCellMetadata(mg, spat_unit = "nucleus"),
        "spat_unit 'nucleus' is not declared")
    expect_error(getExpression(mg, feat_type = "protein"),
        "feat_type 'protein' is not declared")
})

test_that("stored joint content is read under a handle the mapping lacks", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    e <- getExpression(mg)
    objName(e) <- "corrected"
    mg <- setExpression(mg, e, name = "corrected", verbose = FALSE)
    expect_identical(ncol(getExpression(mg, values = "corrected")[]), 8L)
})

test_that("mapping entries must be character, said directly", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_error(gmultiMapping(mg, "values", "raw") <- c(a = NA, b = NA),
        "must be a character vector.*not logical")
    expect_error(gmultiMapping(mg, "values", "raw") <- list(a = "raw",
        b = "raw"), "must be a character vector.*not list")
})

test_that("no name + no raw handle + several declared handles errors", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "values") <- list(
        one = c(a = "raw", b = "raw"),
        two = c(a = "raw", b = "raw"))
    expect_error(getExpression(mg), "several values handles")
})

# sample addressing ####

test_that(".parse_sample_qualified_name handles bare + prefixed names", {
    expect_identical(.parse_sample_qualified_name("raw"),
        list(sample = NULL, name = "raw"))
    p <- .parse_sample_qualified_name("B191::raw")
    expect_identical(p$sample, "B191")
    expect_identical(p$name, "raw")
    # split at FIRST :: only
    p2 <- .parse_sample_qualified_name("B191::raw_x::y")
    expect_identical(p2$sample, "B191")
    expect_identical(p2$name, "raw_x::y")
})

test_that("getExpression(samples = ) slices joint matrix columns", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    e <- getExpression(mg, samples = "a")
    expect_identical(ncol(e[]), 5L)
    expect_true(all(startsWith(colnames(e[]), "a::")))
})

test_that("getExpression(name = 'sample::name') parses the prefix", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    e <- getExpression(mg, name = "a::raw")
    expect_identical(ncol(e[]), 5L)
    # conflicting sample selections error; matching ones are fine
    expect_error(getExpression(mg, name = "a::raw", samples = "b"),
        "conflicting sample selection")
    expect_no_error(getExpression(mg, name = "a::raw", samples = "a"))
})

test_that("samples = errors on unknown and non-participating samples", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_error(getExpression(mg, samples = "nope"), "not in @objects")

    gmultiMapping(mg, "values", "raw") <- c(a = "raw", b = NA)
    expect_error(getExpression(mg, samples = "b"),
        "do not participate")
})

test_that("getCellMetadata(samples = ) slices joint cmeta to one sample", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    cm <- getCellMetadata(mg, output = "data.table", samples = "b")
    expect_identical(nrow(cm), 3L)
    expect_true(all(startsWith(cm$cell_ID, "b::")))
})

test_that("getFeatureMetadata(samples = ) validates but is a no-op", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    fm_all <- getFeatureMetadata(mg, output = "data.table")
    fm_a <- getFeatureMetadata(mg, output = "data.table", samples = "a")
    expect_identical(fm_all, fm_a)
    expect_error(getFeatureMetadata(mg, samples = "nope"), "not in @objects")
})

# the shorthand on every multi getter (adr/0008) ####

# A multi carrying joint content in every joint-result slot.
.mk_joint <- function() {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    ids <- spatIDs(mg)
    coords <- matrix(seq_len(2L * length(ids)), ncol = 2L,
        dimnames = list(ids, c("Dim.1", "Dim.2")))
    mg@dimension_reduction$cells$cell$rna$pca$pca <- createDimObj(coords,
        name = "pca", method = "pca")
    pairs <- t(utils::combn(ids, 2L))
    mg@nn_network$cell$rna$sNN$sNN.pca <- createNearestNetObj(
        name = "sNN.pca", nn_type = "sNN",
        network = data.table::data.table(from = pairs[, 1L],
            to = pairs[, 2L], distance = 1, weight = 0.5))
    mg@spatial_enrichment$cell$rna$enr <- createSpatEnrObj(
        data.table::data.table(cell_ID = ids, t1 = seq_along(ids)),
        name = "enr", verbose = FALSE)
    mg@spatial_network$cell$atlas <- createSpatNetObj(
        igraph::graph_from_data_frame(data.table::data.table(
            from = ids[1:7], to = ids[2:8], distance = 1, weight = 1),
            directed = FALSE),
        name = "atlas")
    mg
}

test_that("samples = narrows the joint dim reduction, NN network and enrichment", {
    mg <- .mk_joint()
    d <- getDimReduction(mg, samples = "a")
    expect_identical(rownames(d@coordinates), paste0("a::c", 1:5))
    expect_identical(nrow(getDimReduction(mg, samples = "b",
        output = "matrix")), 3L)
    nn <- getNearestNetwork(mg, samples = "b")
    expect_identical(sort(names(igraph::V(nn@network))), paste0("b::c", 1:3))
    expect_s3_class(getNearestNetwork(mg, samples = "b",
        output = "data.table"), "data.table")
    enr <- getSpatialEnrichment(mg, name = "enr", samples = "a",
        output = "data.table")
    expect_identical(enr$cell_ID, paste0("a::c", 1:5))
    # no selection returns every cell
    expect_identical(nrow(getDimReduction(mg, output = "matrix")), 8L)
})

test_that("a joint spatial network is narrowed by samples =, not bypassed", {
    mg <- .mk_joint()
    sn <- getSpatialNetwork(mg, name = "atlas", samples = "b")
    expect_s4_class(sn, "spatialNetworkObj")
    expect_true(all(startsWith(names(igraph::V(sn@network)), "b::")))
})

test_that("sample::name is samples = on every multi getter with a name", {
    mg <- .mk_joint()
    expect_identical(getDimReduction(mg, name = "a::pca"),
        getDimReduction(mg, name = "pca", samples = "a"))
    expect_identical(
        getNearestNetwork(mg, name = "b::sNN.pca", output = "data.table"),
        getNearestNetwork(mg, name = "sNN.pca", samples = "b",
            output = "data.table"))
    expect_identical(getSpatialEnrichment(mg, name = "a::enr"),
        getSpatialEnrichment(mg, name = "enr", samples = "a"))
    expect_identical(
        igraph::as_data_frame(getSpatialNetwork(mg, name = "b::atlas")@network),
        igraph::as_data_frame(getSpatialNetwork(mg, name = "atlas",
            samples = "b")@network))
    expect_true(all(startsWith(
        getSpatialLocations(mg, name = "a::raw")[]$cell_ID, "a::")))
    expect_identical(getExpression(mg, name = "b::raw")[],
        getExpression(mg, name = "raw", samples = "b")[])
})

test_that("the shorthand takes a group prefix and several samples", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4),
        c = .mk_minimal(2, 4)))
    gmultiGroup(mg, "pair") <- c("a", "b")
    expect_identical(ncol(getExpression(mg, name = "pair::raw")[]), 8L)
    expect_identical(ncol(getExpression(mg, name = c("a::raw", "c::raw"))[]),
        7L)
    # a group prefix agrees with the samples it names
    expect_no_error(getExpression(mg, name = "pair::raw",
        samples = c("a", "b")))
})

test_that("mixed or unknown shorthand errors", {
    mg <- .mk_joint()
    expect_error(getExpression(mg, name = c("a::raw", "b::counts")),
        "must share one name.*values")
    expect_error(getExpression(mg, name = c("a::raw", "raw")),
        "mixes sample-qualified and plain")
    expect_error(getDimReduction(mg, name = "nope::pca"),
        "no sample or group named 'nope'")
    expect_error(getDimReduction(mg, name = "a::pca", samples = "b"),
        "conflicting sample selection")
})

test_that("`::` is reserved in names on a multi", {
    mg <- .mk_joint()
    mg <- setExpression(mg, getExpression(mg), name = "raw", verbose = FALSE)
    d <- getDimReduction(mg)
    expect_error(setDimReduction(mg, d, name = "a::pca"), "reserved")
    e <- getExpression(mg)
    expect_error(setExpression(mg, e, name = "x::y", verbose = FALSE),
        "reserved")
    expect_error(gmultiMapping(mg, "values", "a::raw") <- c(a = "raw",
        b = "raw"), "reserved")
    expect_error(gmultiGroup(mg, "g::1") <- c("a", "b"), "reserved")
})

# spatial-domain per-child dispatch ####

test_that("getSpatialLocations on giottoMulti: one sample's frame, global IDs", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    # native frames are per sample, so a read names one (adr/0014)
    expect_error(getSpatialLocations(mg), "one sample at a time.*Samples: a, b")
    expect_error(getSpatialLocations(mg, samples = c("a", "b")),
        "combinedSpace")
    out <- getSpatialLocations(mg, samples = "a")
    expect_s4_class(out, "spatLocsObj")
    expect_identical(nrow(out[]), 5L)
    # IDs are always the joint vocabulary from the multi tier
    expect_true(all(startsWith(out[]$cell_ID, "a::")))
    expect_identical(getSpatialLocations(mg, name = "b::raw")[]$cell_ID,
        paste0("b::c", 1:3))
    dt <- getSpatialLocations(mg, samples = "b", output = "data.table")
    expect_s3_class(dt, "data.table")
    # a multi of one sample needs no `samples =`
    one <- createGiottoMulti(list(a = .mk_minimal(5, 4)))
    expect_s4_class(getSpatialLocations(one), "spatLocsObj")
    # a sample's own object, with local IDs, is still one `[[` away
    expect_false(any(grepl("::", getSpatialLocations(mg[["a"]])[]$cell_ID)))
})

test_that("per_sample = TRUE returns each sample's content as a named list", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    out <- getSpatialLocations(mg, per_sample = TRUE)
    expect_named(out, c("a", "b"))
    expect_s4_class(out$b, "spatLocsObj")
    expect_true(all(startsWith(out$b[]$cell_ID, "b::")))
    # the shape follows the argument, not how many samples match
    expect_named(getSpatialLocations(mg, samples = "b", per_sample = TRUE),
        "b")
    dt <- getSpatialLocations(mg, per_sample = TRUE, output = "data.table")
    expect_s3_class(dt$a, "data.table")
    # a sample the subset emptied is left out, so one sample remains
    mg2 <- suppressMessages(subset(mg, cells = c("a::c1", "a::c2")))
    expect_named(getSpatialLocations(mg2, per_sample = TRUE), "a")
    expect_identical(nrow(getSpatialLocations(mg2)[]), 2L)
})

test_that("a sample holding no locations is skipped rather than read", {
    h <- .mk_minimal(3, 4)
    h@spatial_locs <- NULL
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = h))
    # b carries the spatial unit, so the mapping alone would read it; the
    # manifest's records say it holds no locations
    expect_identical(gmultiMapping(mg, "spat_unit")$cell,
        c(a = "cell", b = "cell"))
    expect_identical(nrow(getSpatialLocations(mg)[]), 5L)
    expect_named(getSpatialLocations(mg, per_sample = TRUE), "a")
    expect_error(getSpatialLocations(mg, samples = "b"),
        "'b' hold no spatial locations")
})

test_that("getSpatialLocations honors samples= / object= (and their conflict)", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    out <- getSpatialLocations(mg, samples = "b")
    expect_true(all(startsWith(out[]$cell_ID, "b::")))
    # `object =` was an alias for `samples =` on the per-child getters and
    # is gone. The setters keep theirs -- there it is a write target, and
    # never had a `samples` spelling to be an alias of.
    expect_error(getSpatialLocations(mg, samples = "b", object = "b"),
        "unused argument")
})

test_that("sample-scoped getSpatialLocations composes with view narrowing", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg2 <- subset(mg, cells = c("a::c1", "a::c3", "b::c1"))

    sl_a <- getSpatialLocations(mg2, samples = "a")
    expect_identical(sort(sl_a[]$cell_ID), c("a::c1", "a::c3"))
    sl_b <- getSpatialLocations(mg2, samples = "b")
    expect_identical(sort(sl_b[]$cell_ID), "b::c1")

    # children themselves untouched
    expect_length(spatIDs(mg2@objects$a), 5L)
})

test_that("per-sample spatial setters refuse a write with no sample", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    sl <- getSpatialLocations(mg@objects$b)

    # @spatial_network is the ONLY multi-level spatial slot: locations /
    # polygons / points / images each belong to exactly one sample, which
    # `sample =` names (adr/0009)
    expect_error(setSpatialLocations(mg, x = sl),
        "belong to one sample each")
    # the refusal names the way through rather than just saying no
    expect_error(setSpatialLocations(mg, x = sl), "sample = ")
    # the old `object =` write target is gone; reaching for it hits the same
    # refusal rather than being swallowed by `...`
    expect_error(setSpatialLocations(mg, x = sl, object = "b"),
        "belong to one sample each")
    expect_error(setPolygonInfo(mg, x = sl), "polygons belong")
    expect_error(setFeatureInfo(mg, x = sl), "feature points belong")
    expect_error(setGiottoImage(mg, x = sl), "images belong")
    # one sample, not a group
    gmultiGroup(mg, "both") <- c("a", "b")
    expect_error(setSpatialLocations(mg, x = sl, sample = "both"),
        "group is not accepted")

    # nothing was written anywhere on the way to refusing
    expect_null(mg@spatial_network)
})

# per-sample spatial writes (adr/0009) ####

.mk_polys <- function(ids, dx = 0) {
    sv <- do.call(rbind, lapply(seq_along(ids), function(i) {
        x0 <- i * 10 + dx
        terra::vect(sprintf("POLYGON ((%d 0, %d 0, %d 5, %d 5, %d 0))",
            x0, x0 + 5, x0 + 5, x0, x0))
    }))
    sv$poly_ID <- ids
    createGiottoPolygon(sv, name = "nucleus", verbose = FALSE)
}

test_that("locations read through the multi are written back with sample =", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    sl <- getSpatialLocations(mg, samples = "b")
    expect_true(all(startsWith(sl[]$cell_ID, "b::")))
    sl <- spatShift(sl, dx = 100)
    mg <- setSpatialLocations(mg, sl, sample = "b")
    # the child holds its own IDs; the multi reads the shifted coordinates
    expect_identical(mg@objects$b@spatial_locs$cell$raw[]$cell_ID,
        paste0("c", 1:3))
    expect_identical(getSpatialLocations(mg, samples = "b")[]$sdimx,
        sl[]$sdimx)
    # the write is in the multi's history, with its sample
    step <- attr(utils::tail(mg@parameters, 1L)[[1L]], "step")
    expect_identical(step$fn, "setSpatialLocations")
    expect_identical(step$params$sample, "b")
})

test_that("local IDs are accepted, and another sample's prefix is refused", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    local_sl <- getSpatialLocations(mg@objects$b)
    expect_no_error(setSpatialLocations(mg, local_sl, sample = "b"))
    sl_a <- getSpatialLocations(mg, samples = "a")
    expect_error(setSpatialLocations(mg, sl_a, sample = "b"),
        "another sample's prefix \\('a::'\\)")
})

test_that("a write may add content but not change a spatial unit's cells", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    sl <- getSpatialLocations(mg, samples = "b")
    fewer <- sl
    fewer[] <- sl[][1:2]
    expect_error(setSpatialLocations(mg, fewer, sample = "b"),
        "would change sample 'b''s 'cell' cells \\(0 added, 1 missing\\)")
    # a second set of locations for the same cells is an addition
    mg <- setSpatialLocations(mg, sl, name = "aligned", sample = "b")
    expect_setequal(.list_spatial_locations_names(mg@objects$b,
        spat_unit = "cell"), c("raw", "aligned"))
})

test_that("writes go through after joint results and a subset exist", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg <- setExpression(mg, getExpression(mg), name = "raw", verbose = FALSE)
    mg <- suppressMessages(subset(mg, cells = c("a::c1", "b::c2")))
    # `[[<-` is refused here; a per-sample write is not
    sl <- getSpatialLocations(mg@objects$a)
    mg <- setSpatialLocations(mg, sl, name = "aligned", sample = "a")
    expect_identical(mg@cell_ID$cell, c("a::c1", "b::c2"))
    expect_length(mg@expression$cell$rna, 1L)
})

test_that("a new spatial unit enters the mapping and is not narrowed", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg <- suppressMessages(subset(mg, cells = c("a::c1", "b::c2")))
    nuc <- .mk_polys(c("n1", "n2"))
    mg <- suppressWarnings(setPolygonInfo(mg, nuc, sample = "a"))
    expect_identical(gmultiMapping(mg, "spat_unit")$nucleus,
        c(a = "nucleus", b = NA_character_))
    # the subset narrows only the spatial unit it was given
    expect_identical(mg@cell_ID$cell, c("a::c1", "b::c2"))
    expect_null(mg@cell_ID$nucleus)
    # reads go through the mapping: only the sample carrying it is read
    expect_s4_class(getPolygonInfo(mg, name = "nucleus",
        return_giottoPolygon = TRUE), "giottoPolygon")
    expect_error(getPolygonInfo(mg, name = "nucleus", samples = "b"),
        "'b' hold no polygons \\(name 'nucleus'\\). Held by: a")
    # the registry was rebuilt rather than left stale, with the new handle
    expect_length(mg@id_map$cells$cell$global, 8L)
    expect_identical(mg@id_map$cells$nucleus$global, c("a::n1", "a::n2"))
    # a second sample's write widens the unmaterialized handle
    mg <- suppressWarnings(setPolygonInfo(mg, .mk_polys(c("n9")),
        sample = "b"))
    expect_identical(gmultiMapping(mg, "spat_unit")$nucleus,
        c(a = "nucleus", b = "nucleus"))
})

test_that("a handle with joint content is not widened by a write", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg <- suppressWarnings(setPolygonInfo(mg, .mk_polys(c("n1", "n2")),
        sample = "a"))
    mg@cell_metadata$nucleus$rna <- createCellMetaObj(
        data.table::data.table(cell_ID = c("a::n1", "a::n2")),
        spat_unit = "nucleus")
    expect_message(mg <- suppressWarnings(setPolygonInfo(mg,
        .mk_polys(c("n9")), sample = "b")), "is not federated")
    expect_identical(gmultiMapping(mg, "spat_unit")$nucleus,
        c(a = "nucleus", b = NA_character_))
})

test_that("replaced coordinates warn when the sample has spatial networks", {
    g <- .mk_minimal(3, 4)
    ids <- spatIDs(g)
    g@spatial_network$cell$net <- createSpatNetObj(
        igraph::graph_from_data_frame(data.table::data.table(
            from = ids[1:2], to = ids[2:3], distance = 1, weight = 1),
            directed = FALSE), name = "net")
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = g))
    sl <- getSpatialLocations(mg, samples = "b")
    expect_warning(setSpatialLocations(mg, sl, sample = "b"),
        "may need to be")
    # a new name replaces nothing, so nothing goes stale
    expect_no_warning(setSpatialLocations(mg, sl, name = "aligned",
        sample = "b"))
    # sample a has no networks of its own
    sl_a <- getSpatialLocations(mg, samples = "a")
    expect_no_warning(setSpatialLocations(mg, sl_a, sample = "a"))
})

test_that("points of a new feature type enter the mapping with a join", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    sv <- terra::vect(cbind(x = 1:3, y = 1:3))
    sv$feat_ID <- c("p1", "p2", "p1")
    pts <- createGiottoPoints(sv, feat_type = "protein", verbose = FALSE)
    mg <- setFeatureInfo(mg, pts, sample = "a", verbose = FALSE)
    expect_identical(gmultiMapping(mg, "feat_type")$protein,
        c(a = "protein", b = NA_character_))
    expect_identical(gmultiMapping(mg, "join")[["protein"]], "inner")
})

test_that("joint setters refuse a sample target as an unused argument", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    # a spatial network takes one: a sample's own network is written there
    expect_error(setSpatialNetwork(mg, x = 1, sample = "b"),
        "must be one spatialNetworkObj")
    ex <- getExpression(mg)
    expect_error(setExpression(mg, ex, name = "x", samples = "a"),
        "\\[setExpression\\] unused argument: `samples`")
    expect_error(setCellMetadata(mg, x = 1, object = "a"),
        "unused argument: `object`")
    # a spatial write names its sample with `sample =`
    sl <- getSpatialLocations(mg, samples = "b")
    expect_error(setSpatialLocations(mg, sl, samples = "b"),
        "goes to one sample.*`sample =`, not `samples =`")
})

test_that("setSpatialNetwork writes, and only at the multi level", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    # a cross-sample edge has no per-sample representation, which is why
    # this one has a slot at all
    expect_error(setSpatialNetwork(mg, x = 1, object = "b"),
        "unused argument: `object`")
})

test_that("getFeatureInfo narrows by the feature axis (A6 gap closed)", {
    # needs children with giottoPoints feat_info — synthesize from points
    sv <- terra::vect(
        data.frame(x = c(0, 1, 2), y = c(0, 1, 2),
            feat_ID = c("f1", "f2", "f3")),
        geom = c("x", "y"))
    gp <- createGiottoPoints(sv, feat_type = "rna")
    g1 <- .mk_minimal(5, 4)
    g1 <- setFeatureInfo(g1, gp, feat_type = "rna", verbose = FALSE)
    mg <- createGiottoMulti(list(a = g1))

    mg2 <- subset(mg, features = c("f1", "f3"))
    out <- getFeatureInfo(mg2)
    expect_identical(
        sort(terra::values(out)$feat_ID), c("f1", "f3"))
})

# metadata setters — keyed input only (stage 8) ####

# The key-based merge path in addCellMetadata / addFeatMetadata is upstream
# already; what a giottoMulti adds is the refusal of the positional
# fallback. Joint metadata interleaves every child's rows, so a bare vector
# has no order to be right about.

test_that("addCellMetadata refuses positional input on a giottoMulti", {
    mg <- createGiottoMulti(list(a = .mk_minimal(3, 4), b = .mk_minimal(2, 4)))

    expect_error(addCellMetadata(mg, new_metadata = seq_len(5)),
        "positional input is not safe")
    # the refusal names both ways out, as the spatial ones do
    expect_error(addCellMetadata(mg, new_metadata = seq_len(5)),
        "Name the vector with cell_IDs")

    # a plain giotto keeps the positional path — a warning, not an error
    g <- .mk_minimal(3, 4)
    expect_warning(addCellMetadata(g, new_metadata = seq_len(3)),
        "falling back to positional cbind")
})

test_that("a named vector aligns by cell_ID, not by position", {
    mg <- createGiottoMulti(list(a = .mk_minimal(3, 4), b = .mk_minimal(2, 4)))
    ids <- spatIDs(mg)

    # deliberately reversed: a positional cbind would invert the mapping
    v <- stats::setNames(seq_along(ids), rev(ids))
    mg2 <- addCellMetadata(mg, new_metadata = v, vector_name = "rank")
    cm <- getCellMetadata(mg2, output = "data.table")

    expect_identical(cm$rank[match(rev(ids), cm$cell_ID)], seq_along(ids))
})

test_that("addFeatMetadata refuses positional input on a giottoMulti", {
    mg <- createGiottoMulti(list(a = .mk_minimal(3, 4), b = .mk_minimal(2, 4)))
    # the feature axis is reachable only once a joint expression exists —
    # addFeatMetadata checks the hierarchical slot first, and a multi
    # assembles expression on read without writing it back
    mg <- setExpression(mg, getExpression(mg, output = "exprObj"),
        verbose = FALSE)

    expect_error(addFeatMetadata(mg, new_metadata = seq_len(4)),
        "positional input is not safe")
    expect_error(addFeatMetadata(mg, new_metadata = seq_len(4)),
        "Name the vector with feat_IDs")

    v <- stats::setNames(seq_len(4), rev(featIDs(mg)))
    mg2 <- addFeatMetadata(mg, new_metadata = v, vector_name = "rank")
    fm <- getFeatureMetadata(mg2, output = "data.table")
    expect_identical(fm$rank[match(rev(featIDs(mg)), fm$feat_ID)], seq_len(4))
})

# container surface ####

test_that("as(g, 'giottoMulti') wraps a single giotto with default name", {
    g <- .mk_minimal(5, 4)
    mg <- as(g, "giottoMulti")
    expect_s4_class(mg, "giottoMulti")
    expect_identical(names(mg), "sample1")
    expect_length(spatIDs(mg), 5L)
})

test_that("mg[i] subsets children and prunes mapping + joint slots", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4),
        c = .mk_minimal(2, 4)))
    sub <- mg[c("a", "c")]
    expect_identical(names(sub), c("a", "c"))
    expect_identical(spatIDs(sub),
        c(paste0("a::c", 1:5), paste0("c::c", 1:2)))
    # mapping entries key only survivors
    expect_identical(names(gmultiMapping(sub, "spat_unit")$cell),
        c("a", "c"))
    expect_error(mg["nope"], "unknown child")
})

test_that("names(mg) <- renames children, id_map, and mapping keys", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    names(mg) <- c("x", "y")
    expect_identical(names(mg), c("x", "y"))
    expect_identical(names(mg@id_map$cells$cell$local), c("x", "y"))
    expect_true(all(grepl("^[xy]::", mg@id_map$cells$cell$global)))
    # mapping keys followed the rename — resolution still works
    expect_identical(names(gmultiMapping(mg, "values")$raw), c("x", "y"))
    e <- getExpression(mg)
    expect_identical(ncol(e[]), 8L)
    expect_error(names(mg) <- c("a", "a"), "unique")
    expect_error(names(mg) <- "a", "length")
})

test_that("names(mg) <- rewrites joint shared slot keys", {
    g1 <- .mk_minimal(5, 4)
    mg <- createGiottoMulti(list(a = g1))
    e <- getExpression(mg)
    mg <- setExpression(mg, e, name = "raw", verbose = FALSE)
    names(mg) <- "A"
    new_cn <- colnames(mg@expression$cell$rna$raw[])
    expect_true(all(grepl("^A::", new_cn)))
})

test_that("names(mg) <- keeps the frozen subset, renamed", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    mg <- suppressMessages(subset(mg, cells = c("a::c1", "b::c2")))
    names(mg) <- c("x", "y")
    expect_identical(mg@cell_ID$cell, c("x::c1", "y::c2"))
    expect_identical(spatIDs(mg), c("x::c1", "y::c2"))
})

test_that("names(mg) <- can swap sample names", {
    mg <- createGiottoMulti(list(a = .mk_minimal(2, 4), b = .mk_minimal(3, 4)))
    mg <- setExpression(mg, getExpression(mg), name = "raw", verbose = FALSE)
    names(mg) <- c("b", "a")
    expect_identical(colnames(mg@expression$cell$rna$raw[]),
        c(paste0("b::c", 1:2), paste0("a::c", 1:3)))
})

test_that("show(mg) surfaces children, mapping and joint slots", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    out <- paste(capture.output(show(mg)), collapse = "\n")
    expect_match(out, "2 child object")
    expect_match(out, "spat_unit: cell \\(2, active\\)")
    expect_match(out, "values: raw \\(2\\)")
    e <- getExpression(mg)
    mg <- setExpression(mg, e, name = "raw", verbose = FALSE)
    out2 <- paste(capture.output(show(mg)), collapse = "\n")
    expect_match(out2, "joint slots: expression")
})

# combine_metadata routing (D6 — no injector, access layer only) ####

test_that("combineMetadata(mg, spat_loc_name = NULL) returns one joint DT", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    dt <- combineMetadata(mg, spat_loc_name = NULL, verbose = FALSE)
    expect_s3_class(dt, "data.table")
    expect_identical(nrow(dt), 8L)
})

test_that("combineMetadata(mg) reads through the multi's getters", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    # a joint-only analysis column
    cm <- getCellMetadata(mg)
    dt <- data.table::copy(cm[])
    dt[, leiden := seq_len(.N)]
    cm[] <- dt
    mg <- setCellMetadata(mg, cm, verbose = FALSE)

    # it carries coordinates, so it reads one sample's frame (adr/0014)
    expect_error(combineMetadata(mg, verbose = FALSE), "one sample at a time")
    b <- combineMetadata(mg, samples = "b", verbose = FALSE)
    expect_true("leiden" %in% names(b))
    expect_identical(b$cell_ID, paste0("b::c", 1:3))
    out <- combineMetadata(mg, per_sample = TRUE, verbose = FALSE)
    expect_named(out, c("a", "b"))
    expect_identical(out$b, b)
    # the frozen subset applies, which a child's own read cannot see
    mg2 <- suppressMessages(subset(mg, cells = c("a::c1", "a::c4", "b::c2")))
    expect_identical(combineMetadata(mg2, samples = "a", verbose = FALSE)$cell_ID,
        c("a::c1", "a::c4"))
    # a combinedSpace is one frame, so one table
    giottoSpace(mg, "shared") <- combinedSpace(c("a", "b"))
    expect_identical(nrow(combineMetadata(mg, space = "shared",
        verbose = FALSE)), 8L)
    expect_error(combineMetadata(mg[["a"]], samples = "a"),
        "apply to a giottoMulti only")
})

# @groups — one name for several samples (stage 7) ####

.mk_grouped <- function() {
    mg <- createGiottoMulti(list(
        a = .mk_minimal(5, 4), b = .mk_minimal(3, 4), c = .mk_minimal(2, 4)
    ))
    gmultiGroup(mg, "pair") <- c("a", "b")
    mg
}

test_that("giottoMulti declares @groups, empty by default", {
    expect_true("groups" %in% slotNames("giottoMulti"))
    expect_identical(new("giottoMulti")@groups, list())
    expect_identical(gmultiGroups(new("giottoMulti")), character())
})

test_that("gmultiGroup registers, reads back and drops", {
    mg <- .mk_grouped()
    expect_identical(gmultiGroup(mg, "pair"), c("a", "b"))
    expect_identical(gmultiGroups(mg), "pair")
    expect_null(gmultiGroup(mg, "never_registered"))

    gmultiGroup(mg, "pair") <- NULL
    expect_identical(gmultiGroups(mg), character())
})

test_that("a group is usable anywhere a sample name is", {
    mg <- .mk_grouped()
    expect_identical(
        getCellMetadata(mg, samples = "pair", output = "data.table"),
        getCellMetadata(mg, samples = c("a", "b"), output = "data.table")
    )
    expect_identical(spatIDs(mg, samples = "pair"), spatIDs(mg, samples = c("a", "b")))
})

test_that("groups nest, and expansion is recursive", {
    mg <- .mk_grouped()
    gmultiGroup(mg, "all") <- c("pair", "c")
    expect_identical(.gm_expand_groups(mg, "all"), c("a", "b", "c"))
})

test_that("overlapping groups do not read a child twice", {
    mg <- .mk_grouped()
    # "pair" covers a and b; naming `a` again must not duplicate it
    expect_identical(.gm_expand_groups(mg, c("pair", "a")), c("a", "b"))
    # first-appearance order, not sorted
    gmultiGroup(mg, "rev") <- c("c", "a")
    expect_identical(.gm_expand_groups(mg, c("rev", "pair")), c("c", "a", "b"))
})

test_that("a cycle terminates instead of expanding forever", {
    mg <- .mk_grouped()
    # Registration cannot see a cycle (a group may name one that does not
    # exist yet), so the guard has to hold at resolution.
    mg@groups$A <- "B"
    mg@groups$B <- "A"
    expect_error(.gm_expand_groups(mg, "A"), "expanded to no samples")
})

test_that("a group resolving to nothing is an error, not a silent no-op", {
    mg <- .mk_grouped()
    mg@groups$empty <- character()
    expect_error(.gm_resolve_samples(mg, "empty"), "expanded to no samples")
})

test_that("a group and a child may not share a name, from either side", {
    mg <- .mk_grouped()
    expect_error(gmultiGroup(mg, "a") <- "b", "already a child")
    expect_error(gmultiGroup(mg, "self") <- c("a", "self"), "cannot name itself")

    expect_error(mg[["pair"]] <- .mk_minimal(2, 4), "already a registered group")
    expect_error(names(mg) <- c("pair", "b", "c"), "already registered as group")
})

test_that("@groups survives a population change, and errors at use", {
    mg <- .mk_grouped()
    # Deliberately NOT pruned by `[` — the declaration is user intent, and
    # unlike the derived registries there is no recompute that recovers it.
    sub <- mg["a"]
    expect_identical(gmultiGroups(sub), "pair")
    expect_error(getCellMetadata(sub, samples = "pair"), "'b'")
    # and it names the group holding the departed member
    expect_error(getCellMetadata(sub, samples = "pair"), "'pair'")
})

test_that("renaming a child rewrites group members", {
    mg <- .mk_grouped()
    names(mg) <- c("a2", "b", "c")
    expect_identical(gmultiGroup(mg, "pair"), c("a2", "b"))
    expect_identical(spatIDs(mg, samples = "pair"), spatIDs(mg, samples = c("a2", "b")))
})

test_that("a named group entry keys membership by name", {
    mg <- .mk_grouped()
    # Named form: names are the members, values are per-child content
    # handles — the same shape as a @mapping entry.
    gmultiGroup(mg, "roi") <- c(a = "tumor_roi", b = "epithelium_roi")
    expect_identical(.gm_expand_groups(mg, "roi"), c("a", "b"))
})

test_that("an unknown name still errors, and is not blamed on a group", {
    mg <- .mk_grouped()
    err <- tryCatch(getCellMetadata(mg, samples = "nope"),
        error = function(e) conditionMessage(e))
    expect_match(err, "unknown sample")
    expect_false(grepl("group", err))
})

test_that("a space step expands its group at record time", {
    mg <- .mk_grouped()
    mg <- spatShift(mg, dx = 5, space = "atlas", samples = "pair")
    sp <- giottoSpace(mg, "atlas")
    # The step scopes to the expanded children, not to the group name: a
    # symbolic scope would re-resolve at every read, so a later edit to the
    # group would silently change which children a recorded transform
    # already applies to.
    expect_identical(sort(sp[[1L]]$samples), c("a", "b"))
    expect_false("pair" %in% sp[[1L]]$samples)
    expect_length(sp[["a"]], 1L)
})

# combined defaults (stage 7, fed 12) ####

# A child whose expression sits under a non-default spat_unit, so a
# federation can be genuinely heterogeneous.
.mk_unit <- function(ncell, nfeat, su) {
    g <- .mk_minimal(ncell, nfeat)
    e <- getExpression(g, output = "exprObj")
    spatUnit(e) <- su
    setExpression(createGiottoObject(verbose = FALSE), e, verbose = FALSE)
}

test_that("a shared spat_unit is the combined default, seeded at creation", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    expect_identical(set_default_spat_unit(mg), "cell")
    expect_identical(.gm_resolve_axis(mg, "spat_unit", NULL)$handle, "cell")
    # stored, as on a giotto object
    expect_identical(activeSpatUnit(mg), "cell")
    expect_identical(activeFeatType(mg), "rna")
})

test_that("the multi's instruction wins on every default path", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "spat_unit", "other") <- c(a = "cell", b = "cell")
    activeSpatUnit(mg) <- "other"
    expect_identical(set_default_spat_unit(mg), "other")
    expect_identical(.gm_resolve_axis(mg, "spat_unit", NULL)$handle, "other")
})

# both children carry `cell` and `nuc`; `own` is what each defaults to alone
.mk_two_units <- function(own = "cell") {
    g <- .mk_minimal(5, 4)
    e <- getExpression(g, output = "exprObj")
    spatUnit(e) <- "nuc"
    g <- setExpression(g, e, verbose = FALSE)
    activeSpatUnit(g) <- own
    g
}

test_that("several shared spat_units: the children's own default, then `cell`", {
    mg <- createGiottoMulti(list(a = .mk_two_units("nuc"),
        b = .mk_two_units("nuc")))
    expect_identical(activeSpatUnit(mg), "nuc")
    # children disagree: the suite convention, which both carry
    mg <- createGiottoMulti(list(a = .mk_two_units("nuc"),
        b = .mk_two_units("cell")))
    expect_identical(activeSpatUnit(mg), "cell")
})

test_that("children that disagree on spat_unit have no default, loudly", {
    # @mapping unions child handles, so the axis map is not a set of
    # synonyms. Taking the first declared handle would answer 'cell' here
    # and route sample b -- which has no 'cell' -- to it.
    # Built anyway, with a warning, so samples can still be added.
    expect_warning(mg <- createGiottoMulti(list(
        a = .mk_unit(5, 4, "cell"), b = .mk_unit(3, 4, "nucleus")
    )), "no default spat_unit")
    expect_null(activeSpatUnit(mg))
    expect_output(show(mg), "no default, see activeSpatUnit")
    expect_identical(names(mg@mapping$spat_unit), c("cell", "nucleus"))
    expect_error(set_default_spat_unit(mg), "do not share one")
    expect_error(.gm_resolve_axis(mg, "spat_unit", NULL), "do not share one")
    # the error names the handles and who carries each
    expect_error(set_default_spat_unit(mg), "'cell' \\(a\\)")
    expect_error(set_default_spat_unit(mg), "'nucleus' \\(b\\)")
})

test_that("an explicit handle still resolves on a heterogeneous multi", {
    mg <- suppressWarnings(createGiottoMulti(list(
        a = .mk_unit(5, 4, "cell"), b = .mk_unit(3, 4, "nucleus")
    )))
    # Only the default is ambiguous. Naming one is not.
    expect_identical(set_default_spat_unit(mg, spat_unit = "nucleus"), "nucleus")
    expect_identical(.gm_resolve_axis(mg, "spat_unit", "cell")$map, c(a = "cell"))
})

test_that("a handle every child shares wins over one only some carry", {
    mg <- suppressWarnings(createGiottoMulti(list(
        a = .mk_unit(5, 4, "cell"), b = .mk_unit(3, 4, "nucleus")
    )))
    # Declare a handle both participate in; it outranks 'cell', which is
    # first in discovery order but covers only `a`.
    gmultiMapping(mg, "spat_unit", "shared") <- c(a = "cell", b = "nucleus")
    expect_identical(.gm_resolve_axis(mg, "spat_unit", NULL)$handle, "shared")
    # fixing the mapping is enough: the default is now seeded
    expect_identical(activeSpatUnit(mg), "shared")
})

test_that("a stored default is kept while declared, replaced when not", {
    mg <- createGiottoMulti(list(a = .mk_two_units(), b = .mk_minimal(3, 4)))
    expect_identical(activeSpatUnit(mg), "cell")
    activeSpatUnit(mg) <- "nuc"
    # adding a sample keeps a chosen default that is still declared
    mg[["c"]] <- .mk_minimal(2, 4)
    expect_identical(activeSpatUnit(mg), "nuc")
    expect_output(show(mg), "nuc \\(1, active\\)")
    # dropping the only sample that carries it re-derives one
    mg <- mg[c("b", "c")]
    expect_identical(activeSpatUnit(mg), "cell")
})

test_that("a single declared handle stays the default despite NA skips", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    gmultiMapping(mg, "spat_unit") <- list(cell = c(a = "cell", b = NA_character_))
    # One handle is unambiguous — its NAs are declared skips, not a
    # disagreement about which handle to mean.
    expect_identical(.gm_resolve_axis(mg, "spat_unit", NULL)$handle, "cell")
})


# instructions ####

test_that("instructions read and write on the multi, not its children", {
    mg <- createGiottoMulti(list(a = .mk_minimal(3, 4), b = .mk_minimal(3, 4)))
    expect_s3_class(instructions(mg), "giottoInstructions")

    instructions(mg, "show_plot") <- FALSE
    expect_false(instructions(mg, "show_plot"))
    expect_true(instructions(mg[["a"]], "show_plot"))

    instructions(mg, "dpi", initialize = FALSE) <- 150
    expect_identical(instructions(mg, "dpi"), 150)

    instructions(mg) <- createGiottoInstructions(save_plot = FALSE)
    expect_false(instructions(mg, "save_plot"))
})

test_that("an unset active spat_unit still defaults through the mapping", {
    mg <- createGiottoMulti(list(a = .mk_minimal(3, 4), b = .mk_minimal(3, 4)))
    # a multi built before defaults were seeded has none stored
    mg@instructions[["active_spat_unit"]] <- NULL
    expect_null(activeSpatUnit(mg))
    expect_identical(set_default_spat_unit(mg), "cell")

    activeSpatUnit(mg) <- "cell"
    activeFeatType(mg) <- "rna"
    expect_identical(activeSpatUnit(mg), "cell")
    expect_identical(set_default_feat_type(mg, spat_unit = "cell"), "rna")
})


# setGiotto ####

test_that("setGiotto writes joint subobjects onto the multi", {
    mg <- createGiottoMulti(list(a = .mk_minimal(3, 4), b = .mk_minimal(3, 4)))
    m <- getExpression(mg, output = "matrix")
    x <- createExprObj(m + 1, name = "normalized", spat_unit = "cell",
        feat_type = "rna")

    mg <- setGiotto(mg, x, verbose = FALSE)
    expect_identical(
        getExpression(mg, values = "normalized", output = "matrix")[],
        m + 1)
    expect_null(mg[["a"]]@expression$cell$rna$normalized)
})

test_that("setGiotto sets a list of subobjects onto the multi", {
    mg <- createGiottoMulti(list(a = .mk_minimal(3, 4), b = .mk_minimal(3, 4)))
    m <- getExpression(mg, output = "matrix")
    xs <- list(
        createExprObj(m + 1, name = "n1", spat_unit = "cell", feat_type = "rna"),
        createExprObj(m + 2, name = "n2", spat_unit = "cell", feat_type = "rna"))

    mg <- setGiotto(mg, xs, verbose = FALSE)
    expect_true(all(c("n1", "n2") %in% names(mg@expression$cell$rna)))
})

test_that("setGiotto refuses a per-sample spatial subobject on the multi", {
    mg <- createGiottoMulti(list(a = .mk_minimal(3, 4), b = .mk_minimal(3, 4)))
    sl <- createSpatLocsObj(data.table::data.table(
        sdimx = 1:3, sdimy = 1:3, cell_ID = paste0("c", 1:3)))
    expect_error(setGiotto(mg, sl, verbose = FALSE), "belong to one sample each")
})

# reads that take the sample::name shorthand (adr/0008) ####

test_that("spatValues name params take the sample::name shorthand", {
    g <- GiottoData::loadGiottoMini("vizgen", verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = g))
    feat <- featIDs(mg, feat_type = "rna")[[1L]]
    sv <- spatValues(mg, feats = feat, spat_unit = "aggregate",
        expression_values = "a::raw")
    expect_true(all(startsWith(sv$cell_ID, "a::")))
    expect_error(spatValues(mg, feats = feat, spat_unit = "aggregate",
        expression_values = "a::raw", samples = "b"),
        "conflicting sample selection")
    # an svkey carries it too, and spatValues() reads it as samples =
    expect_identical(spatValues(mg, svkey = svkey(feats = feat,
        spat_unit = "aggregate", expression_values = "a::raw")), sv)

    # polygon attributes fold across samples, like locations
    both <- spatValues(mg, feats = "agg_n", poly_info = "aggregate",
        spat_unit = "aggregate")
    one <- spatValues(mg, feats = "agg_n", poly_info = "b::aggregate",
        spat_unit = "aggregate")
    expect_setequal(unique(sub("::.*", "", both$cell_ID)), c("a", "b"))
    expect_identical(nrow(both), 2L * nrow(one))
    expect_true(all(startsWith(one$cell_ID, "b::")))

    # the deprecated polygon_name alias takes it too
    gp <- suppressWarnings(getPolygonInfo(mg, polygon_name = "b::aggregate",
        return_giottoPolygon = TRUE))
    expect_true(all(startsWith(spatIDs(gp), "b::")))
})

test_that("multiomics results narrow by sample where cells name a dimension", {
    mg <- createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
    ids <- spatIDs(mg)
    m <- matrix(seq_len(2L * length(ids)), ncol = 2L,
        dimnames = list(ids, c("rna", "protein")))
    mg <- setMultiomics(mg, m, spat_unit = "cell", feat_type = "rna",
        result_name = "theta")
    a <- getMultiomics(mg, feat_type = "rna", result_name = "a::theta")
    expect_identical(rownames(a), paste0("a::c", 1:5))
    expect_identical(a, getMultiomics(mg, feat_type = "rna",
        result_name = "theta", samples = "a"))
    # a nearest-neighbour index has positions for rows; narrowing would
    # silently break it
    mg <- setMultiomics(mg, matrix(1:8, 4), spat_unit = "cell",
        feat_type = "rna", result_name = "knn_id")
    expect_error(getMultiomics(mg, feat_type = "rna", result_name = "knn_id",
        samples = "a"), "no dimension named by cell IDs")
    expect_error(setMultiomics(mg, m, spat_unit = "cell", feat_type = "rna",
        result_name = "a::x"), "reserved on a giottoMulti")
})

# object-level verbs on a multi (adr/0013, adr/0014) ####

test_that("createNetwork builds on a multi's joint reduction, not its frames", {
    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = g))
    pca <- getDimReduction(g, output = "dimObj")
    co <- rbind(pca[], pca[])
    rownames(co) <- spatIDs(mg)
    pca[] <- co
    mg <- setDimReduction(mg, pca, verbose = FALSE)
    knn <- createNetwork(mg, kNNNetworkParam(k = 5), output = "data.table")
    expect_setequal(unique(sub("::.*", "", knn$from)), c("a", "b"))
    # written as a joint result
    mg2 <- createNetwork(mg, kNNNetworkParam(k = 5))
    expect_s4_class(getNearestNetwork(mg2, nn_type = "kNN", name = "kNN.pca"),
        "nnNetObj")
    # a frame has no place in a reduction's network
    expect_error(createNetwork(mg, kNNNetworkParam(k = 5), space = "x"),
        "only a network over spatial locations")
})

test_that("a multi's spatial networks cover only the cells the subset keeps", {
    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = g))
    ids <- spatIDs(mg)
    keep <- c(ids[startsWith(ids, "a::")][1:200], ids[startsWith(ids, "b::")][1:150])
    ms <- suppressMessages(subset(mg, cells = keep))
    # per sample: built over the survivors, as on the sample cut to them
    ms2 <- createNetwork(ms, delaunayNetworkParam())
    for (s in c("a", "b")) {
        net <- getSpatialNetwork(ms2, name = "Delaunay_network", samples = s,
            output = "networkDT")
        local <- sub(paste0("^", s, "::"), "", keep[startsWith(keep,
            paste0(s, "::"))])
        want <- createNetwork(subsetGiotto(g, cell_ids = local,
            verbose = FALSE), delaunayNetworkParam(), output = "data.table")
        expect_true(all(c(net$from, net$to) %in% keep))
        expect_identical(nrow(net), nrow(want), info = s)
    }
    # the raw child holds that network
    stored <- getSpatialNetwork(ms2[["b"]], name = "Delaunay_network",
        output = "networkDT")
    expect_identical(length(unique(c(stored$from, stored$to))), 150L)
    # a combinedSpace network obeys it too
    giottoSpace(ms, "shared") <- combinedSpace(c("a", "b"))
    joint <- createNetwork(ms, kNNNetworkParam(k = 5), key = "spatial_locs",
        space = "shared", output = "data.table")
    expect_true(all(c(joint$from, joint$to) %in% keep))
    # a sample the subset emptied gets no network
    only_a <- suppressMessages(subset(mg, cells = keep[startsWith(keep, "a::")]))
    built <- createNetwork(only_a, delaunayNetworkParam(), output = "data.table")
    expect_true(all(startsWith(built$from, "a::")))
})

test_that("createNetwork builds a multi's spatial networks per frame", {
    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = g))
    one <- createNetwork(g, delaunayNetworkParam(), output = "data.table")
    # each sample in its own frame, written into the sample
    mg2 <- createNetwork(mg, delaunayNetworkParam())
    for (s in c("a", "b")) {
        sn <- getSpatialNetwork(mg2, name = "Delaunay_network", samples = s,
            output = "networkDT")
        expect_identical(nrow(sn), nrow(one))
        expect_true(all(startsWith(sn$from, paste0(s, "::"))))
    }
    # returned, the samples' networks merge with no edge between them
    merged <- createNetwork(mg, delaunayNetworkParam(), output = "data.table")
    expect_identical(nrow(merged), 2L * nrow(one))
    expect_identical(sub("::.*", "", merged$from), sub("::.*", "", merged$to))
    # a combinedSpace is one frame: one network, stored on the multi
    giottoSpace(mg, "shared") <- combinedSpace(c("a", "b"))
    mg <- spatShift(mg, dx = 1e5, space = "shared", samples = "b")
    mg3 <- createNetwork(mg, kNNNetworkParam(k = 5), key = "spatial_locs",
        space = "shared")
    joint <- getSpatialNetwork(mg3, name = "shared_kNN_network",
        output = "networkDT")
    expect_setequal(unique(sub("::.*", "", joint$from)), c("a", "b"))
    expect_identical(getSpatialNetwork(mg3, name = "shared_kNN_network")@parameters$space,
        "shared")
})

test_that("spatial smoothing on a multi smooths each cell within its sample", {
    g <- GiottoData::loadGiottoMini("visium", verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = g))
    p <- spatialSmoothParam(smoothing = 0.5)
    sm <- getExpression(processData(mg, p, key = "@expression/rna/raw/"),
        values = "smoothed", output = "matrix")
    one <- getExpression(processData(g, p, key = "@expression/rna/raw/"),
        values = "smoothed", output = "matrix")
    expect_equal(unname(as.matrix(sm[, startsWith(colnames(sm), "a::")])),
        unname(as.matrix(one)))
})

test_that("label proportions run on a multi, polygons per sample", {
    g <- GiottoData::loadGiottoMini("vizgen", verbose = FALSE)
    g <- setGiotto(g, tessellate(extent = ext(g), shape = "hexagon",
        shape_size = 60, name = "hex"), verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = g))
    p <- labelProportionsParam(labels = "leiden_clus",
        group_method = "polygon", spat_info = "hex")
    one <- analyzeData(g, p, spat_unit = "aggregate")
    both <- analyzeData(mg, p, spat_unit = "aggregate")
    expect_identical(nrow(both), 2L * nrow(one))
    a <- both[startsWith(group, "a::")]
    a[, group := sub("^a::", "", group)]
    expect_equal(a[order(group)], one[order(group)], ignore_attr = TRUE)

    net <- labelProportionsParam(labels = "leiden_clus",
        group_method = "spatialnetwork", spatial_network_name = "Delaunay_network")
    res <- analyzeData(mg, net, spat_unit = "aggregate")
    expect_setequal(unique(sub("::.*", "", res$group)), c("a", "b"))
    # the key names where the labels are read from
    expect_identical(analyzeData(mg, net, spat_unit = "aggregate",
        key = gkey(slot = "cell_metadata")), res)
    expect_identical(calculateLabelProportions(mg, labels = "leiden_clus",
        group_method = "spatialnetwork",
        spatial_network_name = "Delaunay_network", spat_unit = "aggregate"),
        res)
})

# per-sample writers (adr/0009) ####

test_that("addSpatialCentroidLocations writes each sample's centroids", {
    g <- GiottoData::loadGiottoMini("vizgen", verbose = FALSE)
    g <- setGiotto(g, tessellate(extent = ext(g), shape = "hexagon",
        shape_size = 60, name = "hex"), verbose = FALSE)
    mg <- createGiottoMulti(list(a = g, b = g))
    n_hex <- length(spatIDs(getPolygonInfo(g, name = "hex",
        return_giottoPolygon = TRUE)))
    mg2 <- addSpatialCentroidLocations(mg, poly_info = "hex", verbose = FALSE)
    for (s in c("a", "b")) {
        sl <- getSpatialLocations(mg2, spat_unit = "hex", samples = s)
        expect_identical(nrow(sl[]), n_hex)
        expect_true(all(startsWith(sl[]$cell_ID, paste0(s, "::"))))
    }
    l <- addSpatialCentroidLocations(mg, poly_info = "hex",
        return_gobject = FALSE, verbose = FALSE)
    expect_named(l$hex, c("a", "b"))
    # a frozen subset narrows reads, not what a sample's write must cover
    ms <- suppressMessages(subset(mg, spat_unit = "aggregate",
        cells = head(spatIDs(mg, spat_unit = "aggregate"), 50)))
    expect_no_error(addSpatialCentroidLocations(ms, poly_info = "aggregate",
        spat_loc_name = "cent", verbose = FALSE))
    # polygon label proportions write through it
    p <- labelProportionsParam(labels = "leiden_clus",
        group_method = "polygon", spat_info = "hex")
    mg3 <- analyzeData(mg, p, spat_unit = "aggregate", output = "gobject")
    enr <- getSpatialEnrichment(mg3, spat_unit = "hex", name = "proportions",
        output = "data.table")
    expect_setequal(unique(sub("::.*", "", enr$cell_ID)), c("a", "b"))
})
