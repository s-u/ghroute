## Routing around areas via GraphHopper's `block_area` request hint.
##
## GHRouter.routeMatrix() only takes points and a profile, so blocked routes
## are sent from R straight to the GraphHopper engine as GHRequests. Blocked
## edges can't use the contraction hierarchies, so `ch.disable` is set and
## GraphHopper falls back to its flexible (bidirectional A*) solver. That is
## slower than CH and runs one route at a time (`threads` is ignored).

## Convert `avoid` to GraphHopper's block_area string: shapes separated by ";".
## A shape is "lat,lon,radius_m" (circle), "lat1,lon1,lat2,lon2" (box) or
## "lat1,lon1,lat2,lon2,lat3,lon3,..." (polygon). sf/sfc polygons are converted
## to that last form using their outer rings only (block_area has no holes).
.block_area <- function(avoid) {
    if (is.null(avoid)) return(NULL)
    if (is.character(avoid)) {
        avoid <- avoid[!is.na(avoid) & nzchar(avoid)]
        return(if (length(avoid)) paste(avoid, collapse = ";") else NULL)
    }
    if (inherits(avoid, c("sf", "sfc", "sfg"))) {
        if (!requireNamespace("sf", quietly = TRUE))
            stop("the sf package is needed to use sf objects in `avoid`")
        g <- sf::st_geometry(avoid)
        if (inherits(avoid, "sfg")) g <- sf::st_sfc(avoid, crs = 4326)
        if (!is.na(sf::st_crs(g)) && !sf::st_is_longlat(g))
            g <- sf::st_transform(g, 4326)
        g <- g[!sf::st_is_empty(g)]
        if (!length(g)) return(NULL)
        if (!all(sf::st_geometry_type(g) %in% c("POLYGON", "MULTIPOLYGON")))
            stop("`avoid` geometries must be POLYGON or MULTIPOLYGON")
        rings <- unlist(lapply(g, function(s)
            if (inherits(s, "MULTIPOLYGON")) lapply(s, `[[`, 1L) else list(s[[1L]])),
            recursive = FALSE)
        shapes <- vapply(rings, function(r) {
            if (nrow(r) > 1L && all(r[1L, 1:2] == r[nrow(r), 1:2]))
                r <- r[-nrow(r), , drop = FALSE]  # drop the closing vertex
            if (nrow(r) < 3L) return(NA_character_)
            paste(sprintf("%.7f,%.7f", r[, 2], r[, 1]), collapse = ",")
        }, "")
        shapes <- shapes[!is.na(shapes)]
        return(if (length(shapes)) paste(shapes, collapse = ";") else NULL)
    }
    stop("`avoid` must be a character string in GraphHopper block_area format or an sf/sfc polygon object")
}

## Route every row of the 4-column matrix `x` with the block_area hint set.
## Returns the same pieces GHRouter keeps, so the caller can build any output.
.route_blocked <- function(x, profile, alt, router, block) {
    h <- .jcall(router, "Lcom/graphhopper/GraphHopper;", "getGraphHopper")
    n <- nrow(x)
    success <- logical(n)
    paths <- vector("list", n)
    responses <- vector("list", n)
    hint <- function(hints, key, value)
        .jcall(hints, "Lcom/graphhopper/util/PMap;", "putObject", key,
               .jcast(value, "java/lang/Object"))
    for (i in seq_len(n)) {
        req <- .jnew("com.graphhopper.GHRequest", x[i, 1], x[i, 2], x[i, 3], x[i, 4],
                     class.loader = .rJava.class.loader)
        .jcall(req, "Lcom/graphhopper/GHRequest;", "setProfile", profile)
        hints <- .jcall(req, "Lcom/graphhopper/util/PMap;", "getHints")
        hint(hints, "ch.disable", .jnew("java/lang/Boolean", TRUE))
        hint(hints, "block_area", .jnew("java/lang/String", block))
        if (alt)
            .jcall(req, "Lcom/graphhopper/GHRequest;", "setAlgorithm", "alternative_route")
        resp <- tryCatch(.jcall(h, "Lcom/graphhopper/GHResponse;", "route", req),
                         error = function(e) {
                             ## record the failure like GHRouter does
                             r <- .jnew("com.graphhopper.GHResponse",
                                        class.loader = .rJava.class.loader)
                             r$addError(.jnew("java/lang/RuntimeException",
                                              conditionMessage(e)))
                             r
                         })
        ok <- !resp$hasErrors()
        success[i] <- ok
        responses[[i]] <- resp
        paths[[i]] <- if (ok) resp$getBest() else .jnull("com/graphhopper/ResponsePath")
    }
    pts <- lapply(seq_len(n), function(i)
        if (success[i]) cbind(ll(GHPath(paths[[i]])), index = i))
    pts <- do.call(rbind, pts)
    if (is.null(pts))
        pts <- matrix(numeric(), 0L, 3L, dimnames = list(NULL, c("lat", "lon", "index")))
    num <- function(f) vapply(seq_len(n), function(i)
        if (success[i]) f(paths[[i]]) else NA_real_, 0)
    list(success = success,
         paths = if (alt) list() else paths,
         responses = if (alt) responses else list(),
         points = pts,
         times = num(function(p) p$getTime() / 1000),
         dists = num(function(p) p$getDistance()))
}
