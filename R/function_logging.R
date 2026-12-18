#### logging of giotto functions ####


# Functions to find the previous function name or args have been moved to
# GiottoUtils prev_call.R


#' @title Update giotto parameters
#' @name update_giotto_params
#' @description
#' `r lifecycle::badge("deprecated")`
#'
#' Use [recordGiottoStep()], which finds the calling function itself.
#' Records the call that is running in the object history: [recordGiottoStep()]
#' in its call mode, with the stack frame counted by `toplevel`.
#' @param gobject giotto object
#' @param description description of function run
#' @param return_gobject logical. Whether the giotto object should be returned
#' @param toplevel expected relative stackframe where call that is being
#' recorded was made. If negative, param recording is skipped
#' @param attachments see [recordGiottoStep()]
#' @returns giotto object or list of parameters
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' update_giotto_params(g)
#' @export
update_giotto_params <- function(
        gobject,
        description = "_test",
        return_gobject = TRUE,
        toplevel = 2,
        attachments = NULL) {
    deprecate_soft("0.8.10", "update_giotto_params()", "recordGiottoStep()")
    # `toplevel = 2` is this function's caller; 1 named this function itself,
    # which no caller meant, so it is read as the caller too
    frame <- if (toplevel < 0) {
        NA_integer_
    } else {
        sys.nframe() - max(as.integer(toplevel), 2L) + 1L
    }
    out <- .ghistory_record(gobject, frame = frame,
        description = description, attachments = attachments,
        skip = toplevel < 0)
    if (isTRUE(return_gobject)) return(out)
    list(plist = out@parameters, newname = names(tail(out@parameters, 1L)))
}

#' @export
#' @keywords internal
print.ghistory <- function(x, ...) {
    message("Steps and parameters used:")
    for (i in seq_along(x)) {
        cat(GiottoUtils::color_blue(sprintf("<%s>\n", names(x)[[i]])))
        item <- x[[i]]
        # objHistory() records; @parameters itself holds ghistory_items
        if (is.list(item) && !is.null(item$step_id)) {
            .print_ghistory_record(item)
        } else {
            print(item)
        }
    }
}

# a subset of a history is still a history, so head() / tail() print as one
#' @export
#' @keywords internal
`[.ghistory` <- function(x, i) {
    structure(unclass(x)[i], class = class(x))
}

.print_ghistory_record <- function(r) {
    if (length(r$params)) {
        GiottoUtils::print_list(unlist(r$params), pre = "  ")
    }
    if (!identical(r$status, "ok")) {
        cat(GiottoUtils::color_yellow(sprintf("  status: %s\n", r$status)))
        if (!is.null(r$error)) cat(sprintf("  error: %s\n", r$error))
    }
}

#' @export
#' @keywords internal
print.ghistory_item <- function(x, ...) {
    GiottoUtils::print_list(x, pre = "  ")
    atts <- attr(x, "attachments")
    if (!is.null(atts)) {
        for (a in names(atts)) {
            cat(" ", GiottoUtils::color_yellow(sprintf("<%s> :\n", a)))
            cat(str_reformat(atts[[a]], indent = 4))
        }
    }
}

#' @title Giotto object history
#' @name objHistory
#' @description
#' The steps recorded on a giotto object: one record per step, holding the
#' function (`fn`), the parameters it ran with as deparsed expressions
#' (`params`), and `timestamp`, `seed`, `status`, `error` and `diff`. Steps
#' recorded before these records existed are reported with `status = "ok"`
#' and the parameters they recorded.
#'
#' The history can also be read back without loading the object: pass the
#' folder written by [saveGiotto()], or the path to its `history.ndjson`. The
#' result is the same as `objHistory()` on the object at save time.
#'
#' The history is provenance, not state: only functions that opt in are
#' recorded. What the object holds comes from [objManifest()].
#'
#' A [giottoMulti-class]'s history is the steps recorded on the multi itself;
#' each sample keeps its own.
#' @param x giotto or giottoMulti object, a history from `objHistory()`, or the path to a
#' [saveGiotto()] folder or its `history.ndjson`. A disk-backed project directory is read through its
#' source: pass `name` to pick a snapshot (the most recent by default).
#' @param summarized logical. Whether to also print a summary of the steps and
#' the names they used
#' @param output character. `"ghistory"` (default) returns the records as a
#' list; `"ndjson"` returns them as newline-delimited JSON, one step per line.
#' @param file character. Optional path to write the history to as NDJSON.
#' When given, the path is returned invisibly and `output` is ignored.
#' @param ... additional params (none implemented)
#' @returns list of class `ghistory`, an NDJSON string, or the `file` path
#' invisibly
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' objHistory(g)
#' objHistory(g, summarized = TRUE)
#' cat(substr(objHistory(g, output = "ndjson"), 1, 120))
#' @export
setMethod("objHistory", signature("gAny"), function(
        x, summarized = FALSE, output = c("ghistory", "ndjson"), file = NULL,
        ...) {
    output <- match.arg(output)
    .history_output(.history_build(x), summarized = summarized,
        output = output, file = file)
})

setOldClass(c("ghistory", "list"))

# A history already in hand, written or re-encoded without its object.
#' @rdname objHistory
#' @export
setMethod("objHistory", signature("ghistory"), function(
        x, summarized = FALSE, output = c("ghistory", "ndjson"), file = NULL,
        ...) {
    output <- match.arg(output)
    .history_output(.history_records(x), summarized = summarized,
        output = output, file = file)
})

#' @rdname objHistory
#' @export
setMethod("objHistory", signature("character"), function(
        x, summarized = FALSE, output = c("ghistory", "ndjson"), file = NULL,
        ...) {
    output <- match.arg(output)
    # a project directory is read through its source, which finds the snapshot
    src <- .resolve_source(x)
    if (!isFALSE(src)) {
        return(objHistory(src, summarized = summarized, output = output,
            file = file, ...))
    }
    .history_output(.history_read(x), summarized = summarized,
        output = output, file = file)
})

#' @title showProcessingSteps
#' @name showProcessingSteps
#' @description shows the sequential processing steps that were performed
#' on a Giotto object in a summarized format
#' @param gobject giotto object
#' @returns list of processing steps and names
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' showProcessingSteps(g)
#' @export
showProcessingSteps <- function(gobject) {
    deprecate_warn(
        when = "0.4.0",
        what = "showProcessingSteps()",
        with = "objHistory()",
        details = "objHistory with arg `summarized = TRUE` replaces this functionality"
    )

    parameters <- gobject@parameters

    message("Processing steps:")

    for (step in names(parameters)) {
        message(step)

        sub_step <- parameters[[step]]

        if (any(grepl("name", names(sub_step)) == TRUE)) {
            selected_names <- grep("name", names(sub_step), value = TRUE)
            wrap_msg("\t name info: ", sub_step[selected_names])
        }
    }
}


#### structured history records ####

# The op log answers "why does the object look like this". It is provenance,
# not state: coverage is partial (functions must opt in), args are recorded as
# written rather than as resolved, and a failed call historically left no trace
# at all. Object state therefore comes from `objManifest()` and is never
# reconstructed by replaying this log. See [manifestDiff()].

.GHISTORY_STATUS <- c("ok", "error", "unattributed")

# Name, deparsed argument expressions and the legacy flattened entry of the
# call in evaluation frame `frame` (an absolute frame number, so the
# tryCatch below cannot shift it).
.ghistory_call_info <- function(frame) {
    none <- list(fn = NA_character_, params = list(), entry = character(0))
    if (is.na(frame) || frame < 1L || frame >= sys.nframe()) return(none)
    cl <- sys.call(frame)
    f <- sys.function(frame)
    if (is.null(cl)) return(none)
    fn <- .ghistory_call_name(cl)
    args <- tryCatch(
        {
            mc <- match.call(definition = f, call = cl)
            # defaults first, then whatever the call supplied: the record is
            # the parameters the function actually ran with, not only the ones
            # typed out
            args <- formals(f)
            supplied <- as.list(mc)[-1]
            args[names(supplied)] <- supplied
            args[names(args) != "..."]
        },
        error = function(e) list()
    )
    args <- args[!vapply(args, function(a) {
        is.symbol(a) && !nzchar(as.character(a))
    }, logical(1L))]
    params <- lapply(args, function(a) paste(deparse(a), collapse = " "))
    # the flattened character form readers of @parameters have always seen:
    # one string per argument, a `c(...)` reduced to its first element
    entry <- tryCatch({
        e <- unlist(args)
        out <- as.character(e)
        names(out) <- names(e)
        vec <- grepl("c\\(", out)
        out[vec] <- vapply(strsplit(out[vec], split = "\""),
            function(p) p[2L], character(1L))
        out
    }, error = function(e) unlist(params))
    list(fn = fn, params = params, entry = entry)
}

# The function a call names: `pkg::fn(...)` is `fn`; an anonymous function
# has none.
.ghistory_call_name <- function(cl) {
    head <- cl[[1L]]
    if (is.symbol(head)) return(as.character(head))
    if (is.call(head) && as.character(head[[1L]]) %in% c("::", ":::")) {
        return(as.character(head[[3L]]))
    }
    NA_character_
}

# The call a step records when its caller does not say: the nearest frame,
# from `from` up, that a user or a package calls by name. Internal helpers
# (`.name`), the `.local` frame of an S4 method whose formals differ from its
# generic's, apply-style closures and base dispatch frames are passed over,
# so a step lands on the exported function or method that ran.
.ghistory_caller <- function(from) {
    skip <- c("FUN", "do.call", "callNextMethod", "standardGeneric", "eval",
        "lapply", "vapply", "sapply", "Map", "mapply", "Reduce", "Filter",
        "force", "withCallingHandlers", "tryCatch", "gwith_options",
        "recordGiottoStep", "update_giotto_params")
    for (i in rev(seq_len(from))) {
        nm <- .ghistory_call_name(sys.call(i))
        if (is.na(nm) || startsWith(nm, ".") || nm %in% skip) next
        return(i)
    }
    NA_integer_
}

# Cheap RNG state marker: a full .Random.seed is ~626 integers, which has no
# place in a record meant to stay small. A digest of it is enough to tell two
# runs apart.
.ghistory_seed <- function() {
    tryCatch(
        {
            has_seed <- exists(
                ".Random.seed", envir = globalenv(), inherits = FALSE
            )
            if (!has_seed) return(NULL)
            if (!requireNamespace("digest", quietly = TRUE)) return(NULL)
            list(
                kind = RNGkind()[[1]],
                state = digest::digest(
                    get(".Random.seed", envir = globalenv()),
                    algo = "xxhash64"
                )
            )
        },
        error = function(e) NULL
    )
}

.ghistory_step <- function(step_id,
    fn = NA_character_,
    params = list(),
    status = "ok",
    diff = NULL,
    error = NULL) {
    status <- match.arg(status, .GHISTORY_STATUS)
    list(
        step_id = step_id,
        fn = fn,
        params = params,
        timestamp = format(
            as.POSIXlt(Sys.time(), tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ"
        ),
        seed = .ghistory_seed(),
        status = status,
        error = error,
        diff = diff
    )
}

#' @title Record a giotto object history step
#' @name recordGiottoStep
#' @description
#' Append a step to the object history. Called with only the object, it
#' records the call that is running: the nearest calling function a user or a
#' package calls by name, with its arguments as written. Internal helpers
#' (`.name`) and S4 dispatch frames are passed over, so a function, a wrapper
#' or an object-level method records itself without counting stack frames.
#' Given `fn` and `params`, it records those values instead: for an S4 method
#' that records the settings it ran with, a call that failed, or a change made
#' outside a logging function. An execution tool that diffs [objManifest()]
#' before and after a chunk records an unclaimed change here with
#' `status = "unattributed"`.
#'
#' A step is recorded once per operation: a wrapper records its own call and
#' runs what it calls with recording off (`options(giotto.update_param =
#' FALSE)`, which also turns off recording altogether). Steps with status
#' `"error"` or `"unattributed"` are recorded regardless.
#' @param gobject giotto object
#' @param fn character. Name of the function or code that ran. `NULL`
#'   (default), with `params` `NULL`, records the running call
#' @param params list. Parameters; each value is kept as given and shown as
#'   text
#' @param status character. One of "ok", "error", "unattributed"
#' @param diff list. Manifest delta from [manifestDiff()]
#' @param error character. Error message, when `status = "error"`
#' @param description character. Suffix for the step name. `NULL`
#'   (default): `"_<fn>"` for a recorded call, else `"_<status>"`
#' @param attachments named list. Items to attach. These are intended for
#'   lightweight param classes containing settings. No large items should be
#'   added here. A param with a [methodCitation()] (or a `bibentry`) also
#'   records its citation with the step, shown once per session and listed by
#'   [objCitations()]. An item `py_versions` (the versions a Python tool ran
#'   with, from `GiottoUtils::py_run()`) is recorded with the step, so it is
#'   part of [objHistory()] and survives [saveGiotto()].
#' @returns giotto object
#' @examples
#' g <- GiottoData::loadGiottoMini("visium")
#'
#' g <- recordGiottoStep(g, fn = "manual edit", status = "unattributed")
#' tail(names(objHistory(g)), 1)
#' @export
recordGiottoStep <- function(gobject,
    fn = NULL,
    params = NULL,
    status = c("ok", "error", "unattributed"),
    diff = NULL,
    error = NULL,
    description = NULL,
    attachments = NULL) {
    status <- match.arg(status)
    frame <- if (is.null(fn) && is.null(params)) {
        .ghistory_caller(sys.nframe() - 1L)
    }
    .ghistory_record(gobject, frame = frame, fn = fn, params = params,
        status = status, diff = diff, error = error,
        description = description, attachments = attachments)
}

# One step appended to @parameters. With `frame`, the call in that frame is
# recorded; otherwise `fn` and `params`.
.ghistory_record <- function(gobject, frame = NULL, fn = NULL, params = NULL,
    status = "ok", diff = NULL, error = NULL, description = NULL,
    attachments = NULL, skip = FALSE) {
    checkmate::assert_list(attachments, null.ok = TRUE, names = "unique")
    cites <- .attachment_citations(attachments)
    if (skip || (status == "ok" &&
        !isTRUE(getOption("giotto.update_param", TRUE)))) {
        .cite_show(cites)
        return(gobject)
    }
    if (!is.null(frame)) {
        info <- .ghistory_call_info(frame)
        fn <- info$fn
        params <- info$params
        entry <- info$entry
        description <- description %||% paste0("_", fn)
    } else {
        fn <- fn %||% NA_character_
        params <- params %||% list()
        entry <- vapply(params, .ghistory_text, character(1L))
        description <- description %||% paste0("_", status)
    }
    if (length(entry) == 0L) entry <- character(0)

    parameters_list <- gobject@parameters
    update_name <- paste0(length(parameters_list), description)
    class(entry) <- c("ghistory_item", "character")
    if (!is.null(attachments)) attr(entry, "attachments") <- attachments
    step <- .ghistory_step(
        step_id = update_name, fn = fn, params = params,
        status = status, diff = diff, error = error
    )
    # citations of attached params are kept with the step, so they survive
    # saveGiotto() and objCitations() finds them later
    if (length(cites)) {
        step$cite <- cites
        .cite_show(cites, what = paste0(fn, "()"))
    }
    # the Python and package versions a Python tool ran with
    # (GiottoUtils::py_run()) are provenance of the step too
    if (length(attachments$py_versions)) {
        step$py_versions <- as.list(attachments$py_versions)
    }
    attr(entry, "step") <- step

    parameters_list[[update_name]] <- entry
    class(parameters_list) <- "ghistory"
    gobject@parameters <- parameters_list
    gobject
}

# A recorded value as text: as written for atomic values, deparsed otherwise.
.ghistory_text <- function(p) {
    if (is.atomic(p) && !is.null(p)) return(paste(as.character(p),
        collapse = " "))
    paste(deparse(p), collapse = " ")
}

# A param's settings as step params: its class, then each setting that is a
# value, so the step reads as the call that would build it.
.ghistory_param_record <- function(param) {
    vals <- Filter(function(v) is.atomic(v) && !is.null(v), param@param)
    c(list(param = class(param)[[1L]]), vals)
}

# Run `code` with history recording off, so the operation it belongs to
# records one step of its own.
.no_history <- function(code) {
    old <- options(giotto.update_param = FALSE)
    on.exit(options(old), add = TRUE)
    force(code)
}

# Builds the records for one container class. objHistory() on gAny handles
# output, so a container with no method here fails at dispatch.
setGeneric(".history_build", function(x, ...) standardGeneric(".history_build"))

setMethod(".history_build", signature("giotto"), function(x, ...) {
    .history_records(x@parameters)
})

# the multi's own steps; each sample's are in that sample's history
setMethod(".history_build", signature("giottoMulti"), function(x, ...) {
    .history_records(x@parameters)
})

# Records from @parameters, which holds one character vector per step with
# its record attached. A history from objHistory() is records already.
.history_records <- function(p) {
    out <- lapply(names(p), function(nm) {
        item <- p[[nm]]
        if (is.list(item) && !is.null(item$step_id)) return(item)
        step <- attr(item, "step")
        if (!is.null(step)) return(step)
        # legacy entry: no structured record was written at the time
        list(
            step_id = nm,
            fn = sub("^[0-9]+_", "", nm),
            params = as.list(unclass(item)),
            timestamp = NULL,
            seed = NULL,
            status = "ok",
            error = NULL,
            diff = NULL
        )
    })
    .as_ghistory(out)
}

.as_ghistory <- function(records) {
    names(records) <- vapply(records, function(r) r$step_id, character(1L))
    class(records) <- c("ghistory", "list")
    records
}

.history_output <- function(h, summarized = FALSE, output = "ghistory",
        file = NULL) {
    if (isTRUE(summarized)) .history_summary(h)
    if (!is.null(file)) {
        writeLines(.history_ndjson_lines(h), con = file)
        return(invisible(file))
    }
    if (identical(output, "ndjson")) {
        lines <- .history_ndjson_lines(h)
        if (!length(lines)) return("")
        return(paste0(paste(lines, collapse = "\n"), "\n"))
    }
    h
}

# step names, and any parameter naming what the step made
.history_summary <- function(h) {
    message("Processing steps:")
    for (r in h) {
        message(r$step_id)
        nm <- grep("name", names(r$params), value = TRUE)
        if (length(nm)) wrap_msg("\t name info: ", unlist(r$params[nm]))
    }
}

# One step per line, so writing later steps never rewrites earlier lines.
# Same encoding as the manifest JSON.
.history_ndjson_lines <- function(h) {
    GiottoUtils::package_check("jsonlite", repository = "CRAN:jsonlite")
    vapply(unname(unclass(h)), function(r) {
        as.character(jsonlite::toJSON(
            .manifest_json_prep(r),
            auto_unbox = TRUE, null = "null", na = "null",
            digits = I(17L), always_decimal = TRUE
        ))
    }, character(1L))
}

# A saveGiotto() folder, or a history.ndjson directly
.history_read <- function(path) {
    GiottoUtils::package_check("jsonlite", repository = "CRAN:jsonlite")
    checkmate::assert_string(path)
    f <- if (dir.exists(path)) file.path(path, "history.ndjson") else path
    if (!file.exists(f)) {
        stop("[objHistory] no history.ndjson in ", path, ". Objects saved ",
            "before the history was written have to be saved again.",
            call. = FALSE)
    }
    lines <- readLines(f, warn = FALSE)
    lines <- lines[nzchar(lines)]
    .as_ghistory(lapply(lines, function(l) {
        raw <- jsonlite::fromJSON(l, simplifyVector = FALSE)
        r <- .manifest_from_json(raw)
        # params are deparsed expressions, always text: the expression `NA`
        # is the string "NA", not a missing value
        if (length(raw$params)) r$params <- lapply(raw$params, as.character)
        r
    }))
}
