# Giotto instructions ####


#' @rdname giotto_instructions
#' @param python_path path to a python executable, kept in the instructions.
#' Python is not started here: Python tools run in worker R sessions with
#' their own environments (`GiottoUtils::py_run()`); to use an own Python
#' set `options(giotto.py_python =)`
#' @param show_plot print plot to console, default = TRUE
#' @param return_plot return plot as object, default = TRUE
#' @param save_plot automatically save plot, dafault = FALSE
#' @param save_dir path to directory where to save plots
#' @param plot_format format of plots (defaults to png)
#' @param dpi resolution for raster images
#' @param units units of format (defaults to in)
#' @param height height of plots
#' @param width width of  plots
#' @param is_docker using docker implementation of Giotto (defaults to FALSE)
#' @param plot_count (global option) start count for creating automatic unique
#' plots
#' @param fiji_path path to fiji executable
#' @param no_python_warn not used: no python environment is looked for
#' @param um_per_unit microns per unit of the spatial coordinates as they are
#' stored, before any space is applied (default 1). A reader that imports in
#' microns writes 1; one that keeps a platform's own units (such as image
#' pixels) writes that unit's size in microns. Spaces never change it. Read
#' for physical lengths, such as a scalebar or a plot window's margin. On a
#' `giottoMulti` it is read from each sample's own instructions.
#' @export
createGiottoInstructions <- function(python_path = getOption("giotto.py_path"),
    show_plot = NULL,
    return_plot = NULL,
    save_plot = NULL,
    save_dir = NULL,
    plot_format = NULL,
    dpi = NULL,
    units = NULL,
    height = NULL,
    width = NULL,
    is_docker = FALSE,
    plot_count = 0,
    fiji_path = NULL,
    no_python_warn = FALSE,
    um_per_unit = NULL) {
    # Python is not looked up or started here: Python tools run in worker
    # R sessions (GiottoUtils::py_run()). A given python_path is only kept.
    if (isTRUE(is_docker) && is.null(python_path)) {
        python_path <- "/usr/bin/python3"
    }

    # print plot to console
    if (is.null(show_plot)) {
        show_plot <- TRUE
    }

    # print plot to console
    if (is.null(return_plot)) {
        return_plot <- TRUE
    }

    # print plot to console
    if (is.null(save_plot)) {
        save_plot <- FALSE
    }

    # directory to save results to
    if (is.null(save_dir)) {
        save_dir <- getwd()
    }
    save_dir <- .abs_path(as.character(save_dir))

    # plot format
    if (is.null(plot_format)) {
        plot_format <- "png"
    }
    plot_format <- as.character(plot_format)

    # dpi of raster images
    if (is.null(dpi)) {
        dpi <- 300
    }
    dpi <- as.numeric(dpi)

    # units for height and width
    if (is.null(units)) {
        units <- "in"
    }
    units <- as.character(units)

    # height of plot
    if (is.null(height)) {
        height <- 9
    }
    height <- as.numeric(height)

    # width of plot
    if (is.null(width)) {
        width <- 9
    }
    width <- as.numeric(width)

    if (is.null(um_per_unit)) {
        um_per_unit <- 1
    }
    checkmate::assert_number(um_per_unit, lower = 0, finite = TRUE)
    um_per_unit <- as.numeric(um_per_unit)


    ## global options ##
    # ---------------- #

    # plot count
    options("giotto.plot_count" = plot_count)

    # fiji path
    options("giotto.fiji" = fiji_path)


    # return instructions list

    instructions_list <- create_giotto_instructions(
        python_path = python_path,
        show_plot = show_plot,
        return_plot = return_plot,
        save_plot = save_plot,
        save_dir = save_dir,
        plot_format = plot_format,
        dpi = dpi,
        units = units,
        height = height,
        width = width,
        is_docker = is_docker,
        um_per_unit = um_per_unit
    )

    return(instructions_list)
}


#' @keywords internal
create_giotto_instructions <- function(python_path = NULL,
    show_plot = NULL,
    return_plot = NULL,
    save_plot = NULL,
    save_dir = NULL,
    plot_format = NULL,
    dpi = NULL,
    units = NULL,
    height = NULL,
    width = NULL,
    is_docker = NULL,
    um_per_unit = NULL) {
    instructions_list <- list(
        python_path = python_path,
        show_plot = show_plot,
        return_plot = return_plot,
        save_plot = save_plot,
        save_dir = save_dir,
        plot_format = plot_format,
        dpi = dpi,
        units = units,
        height = height,
        width = width,
        is_docker = is_docker,
        um_per_unit = um_per_unit
    )
    class(instructions_list) <- c("giottoInstructions", "list")
    return(instructions_list)
}



# instructions internals ####

# Implementation for `instructions()` / `instructions<-()`. The accessors call
# these directly so that internal access never routes through the deprecated
# exports (and so never emits their deprecation warning).

# save_dir is resolved when it is set, not when a plot is saved, so a later
# setwd() (knitr, workers) cannot move where plots land. It usually does not
# exist yet, which rules out normalizePath(). URIs and NA pass through.
.abs_path <- function(path) {
    is_uri <- grepl("^[A-Za-z][A-Za-z0-9+.-]*://", path)
    local <- !is.na(path) & !is_uri
    p <- path.expand(path[local])
    rel <- !grepl("^(/|[A-Za-z]:[/\\\\]|\\\\\\\\)", p)
    p[rel] <- file.path(getwd(), p[rel])
    path[local] <- p
    path
}


# Instructions added after objects were already saved without them: read as
# this default when absent, and not required when instructions are replaced.
.instr_optional <- list(um_per_unit = 1)

# Mirrors the shape of `instructions()` itself: accepts either a `giotto`
# object or a `giottoInstructions` list, and returns the whole set of
# instructions when no `param` is named, one value when one is.
#' @keywords internal
#' @noRd
.instr_read <- function(giotto_instructions,
    param = NULL,
    default) {
    # get instructions if provided a giotto or giottoMulti
    if (inherits(giotto_instructions, "gAny")) {
        giotto_instructions <- giotto_instructions@instructions
    }

    if (is.null(param)) {
        return(giotto_instructions)
    }

    # stop if parameter is not found
    if (!param %in% names(giotto_instructions)) {
        if (!missing(default)) {
            return(default)
        }
        if (param %in% names(.instr_optional)) {
            return(.instr_optional[[param]])
        }
        stop("\t parameter ", param, " is not in Giotto instructions \t")
    }
    giotto_instructions[[param]]
}


#' @keywords internal
#' @noRd
.instr_change <- function(gobject,
    params = NULL,
    new_values = NULL,
    return_gobject = TRUE,
    init_gobject = TRUE) {
    instrs <- gobject@instructions

    if (is.null(params) | is.null(new_values)) {
        stop("\t params and new_values can not be NULL \t")
    }

    if (length(params) != length(new_values)) {
        stop("\t length of params need to be the same as new values \t")
    }

    ## swap with new values
    instrs[params] <- new_values

    ## make sure that classes remain consistent
    new_instrs <- lapply(seq_len(length(instrs)), function(x) {
        if (names(instrs[x]) %in% c("dpi", "height", "width",
            "um_per_unit")) {
            instrs[[x]] <- as.numeric(instrs[[x]])
        } else if (names(instrs[x]) %in%
            c("show_plot", "return_plot", "save_plot", "is_docker")) {
            instrs[[x]] <- as.logical(instrs[[x]])
        } else if (names(instrs[x]) %in%
            c(
                "active_spat_unit", "active_feat_type", "plot_format",
                "units"
            )) {
            instrs[[x]] <- as.character(instrs[[x]])
        } else if (names(instrs[x]) == "save_dir" && !is.null(instrs[[x]])) {
            instrs[[x]] <- .abs_path(as.character(instrs[[x]]))
        } else {
            instrs[[x]] <- instrs[[x]]
        }
    })

    names(new_instrs) <- names(instrs)
    class(new_instrs) <- "giottoInstructions"


    if (isTRUE(return_gobject)) {
        gobject@instructions <- new_instrs
        if (isTRUE(init_gobject)) gobject <- initialize(gobject)
        return(gobject)
    } else {
        return(new_instrs)
    }
}



#' @keywords internal
#' @noRd
.instr_replace <- function(gobject,
    instructions = NULL,
    init_gobject = TRUE) {
    instrs_needed <- setdiff(names(create_giotto_instructions()),
        names(.instr_optional))

    # validate new instructions
    if (!all(instrs_needed %in% names(instructions)) | is.null(instructions)) {
        stop(wrap_txt("You need to provide a named list for all instructions,",
            "like the outcome of createGiottoInstructions",
            errWidth = TRUE
        ))
    } else {
        if (!is.null(instructions$save_dir)) {
            instructions$save_dir <- .abs_path(
                as.character(instructions$save_dir)
            )
        }
        gobject@instructions <- instructions
        if (isTRUE(init_gobject)) gobject <- initialize(gobject)
        return(gobject)
    }
}


# deprecated ####

# Thin aliases over the internals above, kept only so that direct callers get
# a warning pointing at `instructions()` / `instructions<-()`. They stay
# exported because downstream suite packages still call them; de-exporting is
# a separate breaking change. Nothing inside GiottoClass calls these — the
# accessors use the `.instr_*` internals, so the warning fires for user code
# only and cannot accumulate across internal access.

#' @title Read a giotto instruction
#' @description Deprecated. Use [instructions()] instead.
#' @param giotto_instructions giotto object or a `giottoInstructions` list
#' @param param parameter to retrieve
#' @param default value to return when `param` is absent. When missing, an
#' absent `param` is an error.
#' @returns the value of the requested instruction param
#' @keywords internal
#' @export
readGiottoInstructions <- function(giotto_instructions,
    param = NULL,
    default) {
    deprecate_soft(
        when = "0.3.5",
        what = "readGiottoInstructions()",
        with = "instructions()"
    )

    # unlike `instructions()`, this one has always required a param
    if (is.null(param)) {
        stop("\t readGiottoInstructions needs a parameter to work \t")
    }

    if (missing(default)) {
        .instr_read(giotto_instructions = giotto_instructions, param = param)
    } else {
        .instr_read(
            giotto_instructions = giotto_instructions,
            param = param,
            default = default
        )
    }
}


#' @title Show giotto instructions
#' @description Deprecated. Use [instructions()] instead.
#' @param gobject giotto object
#' @returns named list of giotto instructions
#' @keywords internal
#' @export
showGiottoInstructions <- function(gobject) {
    deprecate_soft(
        when = "0.3.5",
        what = "showGiottoInstructions()",
        with = "instructions()"
    )

    .instr_read(gobject)
}


#' @title Change giotto instructions
#' @description Deprecated. Use `instructions(gobject, param) <- value`
#' instead.
#' @param gobject giotto object
#' @param params parameter(s) to change
#' @param new_values new value(s) for `params`
#' @param return_gobject logical. Return the giotto object (default `TRUE`)
#' rather than the instructions list alone.
#' @param init_gobject logical. Re-initialize the object when returning it
#' (default `TRUE`)
#' @returns giotto object with changed instructions, or the instructions
#' list when `return_gobject = FALSE`
#' @keywords internal
#' @export
changeGiottoInstructions <- function(gobject,
    params = NULL,
    new_values = NULL,
    return_gobject = TRUE,
    init_gobject = TRUE) {
    deprecate_soft(
        when = "0.3.5",
        what = "changeGiottoInstructions()",
        with = "`instructions<-`()"
    )

    .instr_change(
        gobject = gobject,
        params = params,
        new_values = new_values,
        return_gobject = return_gobject,
        init_gobject = init_gobject
    )
}


#' @title Replace giotto instructions
#' @description Deprecated. Use `instructions(gobject) <- value` instead.
#' @param gobject giotto object
#' @param instructions named list of all instructions, as produced by
#' [createGiottoInstructions()]
#' @param init_gobject logical. Re-initialize the object before returning it
#' (default `TRUE`)
#' @returns giotto object with replaced instructions
#' @keywords internal
#' @export
replaceGiottoInstructions <- function(gobject,
    instructions = NULL,
    init_gobject = TRUE) {
    deprecate_soft(
        when = "0.3.5",
        what = "replaceGiottoInstructions()",
        with = "`instructions<-`()"
    )

    .instr_replace(
        gobject = gobject,
        instructions = instructions,
        init_gobject = init_gobject
    )
}


# internals ####

#' @export
print.giottoInstructions <- function(x, ...) {
    cat(sprintf("<%s>\n", class(x)[1]))
    print_list(x)
}
