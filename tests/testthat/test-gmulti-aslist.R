# as.list() / setGiotto() on a giottoMulti: the multi's stored content, its
# samples as gmultiSample, and the guarded way samples go in (adr/0022).

.mk_minimal <- function(ncell, nfeat) {
    m <- matrix(0, nrow = nfeat, ncol = ncell)
    rownames(m) <- paste0("f", seq_len(nfeat))
    colnames(m) <- paste0("c", seq_len(ncell))
    createGiottoObject(expression = m, verbose = FALSE)
}
.mk_multi <- function() {
    createGiottoMulti(list(a = .mk_minimal(5, 4), b = .mk_minimal(3, 4)))
}
# a multi holding a joint result built over a frozen subset of its samples
.mk_built <- function() {
    mg <- suppressMessages(subset(.mk_multi(), cells = c("a::c1", "a::c2",
        "b::c1")))
    setExpression(mg, getExpression(mg), name = "joint", verbose = FALSE)
}

describe("as.list(<giottoMulti>)", {
    it("lists each sample as a gmultiSample, then the joint subobjects", {
        mg <- .mk_built()
        l <- as.list(mg)
        expect_s4_class(l[[1L]], "gmultiSample")
        expect_identical(vapply(l[1:2], methods::slot, "", "name"),
            c("a", "b"))
        expect_identical(l[[1L]]@object, mg@objects$a)
        joint <- l[-(1:2)]
        expect_false(any(vapply(joint, methods::is, NA, "gmultiSample")))
        expect_true("joint" %in% objName(joint))
    })

    it("selects samples and joint subobjects", {
        mg <- .mk_built()
        n_joint <- length(as.list(mg)) - 2L
        expect_length(as.list(mg, samples = FALSE), n_joint)
        expect_identical(as.list(mg, samples = "b")[[1L]]@name, "b")
        expect_identical(objName(as.list(mg, name = "joint",
            samples = FALSE)), "joint")
        expect_length(as.list(mg, slots = "dimension_reduction",
            samples = FALSE), 0L)
        expect_error(as.list(mg, samples = "z"))
    })

    it("is put back by setGiotto() into a shell of the multi", {
        mg <- .mk_built()
        rt <- setGiotto(.multi_shell(mg), as.list(mg), verbose = FALSE)
        expect_identical(objUID(rt), objUID(mg))
        expect_identical(names(rt@objects), c("a", "b"))
        expect_identical(rt@cell_ID, mg@cell_ID)
        expect_identical(rt@mapping, mg@mapping)
        expect_false(manifestDiff(objManifest(mg), objManifest(rt))$changed)
        # the samples go in first whatever the list's order
        rt2 <- setGiotto(.multi_shell(mg), rev(as.list(mg)), verbose = FALSE)
        expect_identical(names(rt2@objects), c("a", "b"))
        expect_false(manifestDiff(objManifest(mg), objManifest(rt2))$changed)
    })
})

describe("setGiotto(<giottoMulti>, <giotto>)", {
    it("adds or replaces the sample it is named as", {
        mg <- setGiotto(.mk_multi(), .mk_minimal(2, 4), sample = "c",
            verbose = FALSE)
        expect_identical(names(mg), c("a", "b", "c"))
        expect_true("c::c1" %in% spatIDs(mg))
        mg <- setGiotto(mg, .gm_sample("a", .mk_minimal(4, 4)),
            verbose = FALSE)
        expect_length(spatIDs(mg[["a"]]), 4L)
        expect_error(setGiotto(mg, .mk_minimal(2, 4)), "sample =")
        expect_error(setGiotto(.mk_minimal(2, 4), .gm_sample("a",
            .mk_minimal(2, 4))), "sample of a giottoMulti")
    })

    it("refuses an edit once the multi holds joint results, as `[[<-` does", {
        mg <- setExpression(.mk_multi(), getExpression(.mk_multi()),
            name = "joint", verbose = FALSE)
        expect_error(setGiotto(mg, .mk_minimal(2, 4), sample = "c"),
            "cannot add or replace child 'c'.*expression")
        mg <- .mk_multi()
        gmultiGroup(mg, "pair") <- c("a", "b")
        expect_error(setGiotto(mg, .mk_minimal(2, 4), sample = "pair"),
            "already a registered group")
    })

    it("places samples by their recorded position", {
        mg <- .mk_multi()
        l <- as.list(mg)
        expect_identical(vapply(l[1:2], methods::slot, 1L, "position"), 1:2)
        sh <- .multi_shell(mg)
        expect_identical(names(setGiotto(sh, rev(l), verbose = FALSE)),
            c("a", "b"))
        # without a position: after the others, or in place when it replaces
        mg2 <- setGiotto(mg, .gm_sample("c", .mk_minimal(2, 4)),
            verbose = FALSE)
        expect_identical(names(mg2), c("a", "b", "c"))
        mg3 <- setGiotto(mg2, .gm_sample("c", .mk_minimal(2, 4), position = 1),
            verbose = FALSE)
        expect_identical(names(mg3), c("c", "a", "b"))
        mg4 <- setGiotto(mg3, .gm_sample("a", .mk_minimal(4, 4)),
            verbose = FALSE)
        expect_identical(names(mg4), c("c", "a", "b"))
        expect_error(setGiotto(mg, .gm_sample("c", .mk_minimal(2, 4),
            position = 9)), "between 1 and 3")
    })

    it("puts samples into a shell holding a frozen subset only as they were", {
        mg <- .mk_built()
        l <- as.list(mg)
        l[[1L]] <- .gm_sample("a", .mk_minimal(4, 4))
        expect_error(setGiotto(.multi_shell(mg), l, verbose = FALSE),
            "subset")
    })
})
