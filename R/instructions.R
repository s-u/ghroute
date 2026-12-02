## Turn-by-turn instructions
##
## GraphHopper exposes instructions on the Java side only.  The functions
## below turn them into a plain data frame (one row per instruction) and can
## optionally attach per-step geometries.  The extraction is pure R on top of
## the rJava bindings, so no changes to the bundled Java tools are needed.

## Mirror of the com.graphhopper.util.Instruction sign constants.  Names are
## the machine-readable labels returned in the `direction` column.
sign.codes <- c(
    unknown            = -99L,
    u_turn_unknown     = -98L,
    u_turn_left        = -8L,
    keep_left          = -7L,
    leave_roundabout   = -6L,
    turn_sharp_left    = -3L,
    turn_left          = -2L,
    turn_slight_left   = -1L,
    continue           = 0L,
    turn_slight_right  = 1L,
    turn_right         = 2L,
    turn_sharp_right   = 3L,
    arrive             = 4L,
    reached_via        = 5L,
    roundabout         = 6L,
    keep_right         = 7L,
    u_turn_right       = 8L,
    pt_start_trip      = 101L,
    pt_transfer        = 102L,
    pt_end_trip        = 103L
)

.instructions_direction <- function(sign)
    names(sign.codes)[match(sign, sign.codes)]

.instructions_empty <- function(geometry) {
    d <- data.frame(route = integer(), alt = integer(), step = integer(),
                    sign = integer(), direction = character(),
                    street = character(), text = character(),
                    distance = numeric(), time = numeric(),
                    from = integer(), to = integer(),
                    stringsAsFactors = FALSE)
    if (geometry == "list")
        d$points <- list()
    if (geometry == "sf") {
        d$geometry <- sf::st_sfc(crs = 4326)
        d$point <- sf::st_sfc(crs = 4326)
        class(d) <- c("gh_instructions", "sf", "data.frame")
        attr(d, "sf_column") <- "geometry"
    } else
        class(d) <- c("gh_instructions", "data.frame")
    d
}

.instructions_one <- function(path, locale = "en", geometry = "none") {
    if (is.jnull(path$path))
        return(NULL)
    ins <- path$path$getInstructions()
    n <- ins$size()
    if (n == 0L)
        return(NULL)
    ## each `$` call is a JNI call, so fetch every instruction once
    obj <- lapply(0:(n - 1L), function(k) ins$get(k))
    tr <- gh.translation(locale)
    sign <- vapply(obj, function(o) o$getSign(), 0L)
    sizes <- vapply(obj, function(o) o$getPoints()$size(), 0L)
    pts <- ll(path)
    if (nrow(pts) == 0L)
        return(NULL)
    starts <- cumsum(c(1L, sizes))[seq_len(n)]
    to <- c(starts[-1L], nrow(pts))
    if (sum(sizes) != nrow(pts)) {
        warning("Instruction points do not match the path; step geometry may be truncated")
        starts <- pmin(starts, nrow(pts))
        to <- pmax(starts, pmin(to, nrow(pts)))
    }
    d <- data.frame(
        step = seq_len(n),
        sign = sign,
        direction = .instructions_direction(sign),
        street = vapply(obj, function(o) {
            s <- o$getName()
            if (length(s) != 1L || is.na(s)) "" else s
        }, ""),
        text = vapply(obj, function(o) {
            s <- o$getTurnDescription(tr)
            if (length(s) != 1L || is.na(s)) "" else s
        }, ""),
        distance = vapply(obj, function(o) o$getDistance(), 0),
        time = vapply(obj, function(o) o$getTime(), 0) / 1000,
        from = starts,
        to = to,
        stringsAsFactors = FALSE
    )
    if (geometry == "list") {
        d$points <- lapply(seq_len(n), function(k)
            pts[starts[k]:to[k], , drop = FALSE])
    } else if (geometry == "sf") {
        d$geometry <- sf::st_sfc(lapply(seq_len(n), function(k) {
            xy <- pts[starts[k]:to[k], c("lon", "lat"), drop = FALSE]
            if (nrow(xy) < 2L)
                sf::st_linestring(matrix(numeric(0), 0L, 2L))
            else
                sf::st_linestring(xy)
        }), crs = 4326)
        ## maneuver point at the beginning of each step
        d$point <- sf::st_sfc(lapply(seq_len(n), function(k)
            sf::st_point(pts[starts[k], c("lon", "lat")])), crs = 4326)
        class(d) <- c("gh_instructions", "sf", "data.frame")
        attr(d, "sf_column") <- "geometry"
    } else
        class(d) <- c("gh_instructions", "data.frame")
    d
}

gh.instructions <- function(x, locale = "en",
                            geometry = c("none", "sf", "list"), ...)
    UseMethod("gh.instructions")

gh.instructions.GHPath <- function(x, locale = "en",
                                   geometry = c("none", "sf", "list"), ...) {
    geometry <- match.arg(geometry)
    if (geometry == "sf" && !requireNamespace("sf", quietly = TRUE))
        stop("The \"sf\" package is required for geometry = \"sf\"")
    .instructions_one(x, locale, geometry)
}

gh.instructions.GHRoutes <- function(x, locale = "en",
                                     geometry = c("none", "sf", "list"), ...) {
    geometry <- match.arg(geometry)
    if (geometry == "sf" && !requireNamespace("sf", quietly = TRUE))
        stop("The \"sf\" package is required for geometry = \"sf\"")
    parts <- list()
    for (i in seq_along(x$success)) {
        if (!isTRUE(x$success[[i]]))
            next
        p <- x[[i]]
        ## alt = TRUE gives a list of GHPath objects, otherwise a single one
        if (inherits(p, "GHPath"))
            p <- list(p)
        for (k in seq_along(p)) {
            d <- .instructions_one(p[[k]], locale, geometry)
            if (is.null(d))
                next
            d$route <- i
            d$alt <- k
            d <- d[, c("route", "alt", setdiff(names(d), c("route", "alt"))),
                   drop = FALSE]
            parts[[length(parts) + 1L]] <- d
        }
    }
    if (!length(parts))
        return(.instructions_empty(geometry))
    res <- do.call(rbind, parts)
    ## rbind reorders the class for sf objects, so restore it
    if (geometry == "sf") {
        class(res) <- c("gh_instructions", "sf", "data.frame")
        attr(res, "sf_column") <- "geometry"
    } else
        class(res) <- c("gh_instructions", "data.frame")
    res
}

print.gh_instructions <- function(x, ..., n = 10L) {
    if (!is.null(x$route)) {
        nr <- length(unique(x$route))
        cat(sprintf("Turn-by-turn instructions: %d steps across %d route%s\n",
                    nrow(x), nr, if (nr == 1L) "" else "s"))
    } else
        cat(sprintf("Turn-by-turn instructions: %d steps, %.1f m, %.1f s\n",
                    nrow(x), sum(x$distance), sum(x$time)))
    y <- utils::head(x, n)
    ## print.sf / print.data.frame directly, avoid recursing into this method
    class(y) <- if (inherits(y, "sf")) c("sf", "data.frame") else "data.frame"
    print(y, ...)
    if (nrow(x) > n)
        cat(sprintf("... %d more step%s\n", nrow(x) - n,
                    if (nrow(x) - n == 1L) "" else "s"))
    invisible(x)
}
