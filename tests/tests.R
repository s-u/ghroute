library(ghroute)
options(warn=1)

if (!nzchar(Sys.getenv("RUN_TESTS"))) {
    cat("\nNOTE: tests are not run unless RUN_TESTS is set due to high memory,\n      time and space requirements for real-world routing.\n\n")
    base::quit("no")
}

pbf <- "osm/maldives.pbf"
pbf.url <- "https://download.geofabrik.de/asia/maldives-latest.osm.pbf"
ghcache <- "gh-cache-maldives"

if (!file.exists(pbf)) {
    if (!dir.exists("osm"))
        dir.create("osm")
    cat("Downloading OSM map\n")
    download.file(pbf.url, pbf, mode="wb", quiet=TRUE)
}

if (dir.exists(ghcache)) {
    cat("NOTE: GraphHopper route cache", ghcache, "already exists.\n")
    if (nzchar(Sys.getenv("CLEAR_CACHE"))) {
        cat("Clearing cache.")
        unlink(ghcache, TRUE)
    }
}

cat("--- Creating Router\n")
router(pbf, ghcache)

cat("\n--- Routing\n")
## two-point version
rts = route(4.1731, 73.5050, 4.1760, 73.5175)

## matrix version
m = matrix(c( 4.1731, 73.5050,  4.1760, 73.5175,
              4.1731, 73.5050,  4.2120, 73.5420,
             -0.6930, 73.1560, -0.6050, 73.0880),,4,TRUE)
## matrix, best
rts = route(m)

## sf, best
have.sf <- requireNamespace("sf", quietly=TRUE)
if (have.sf) {
    st <- route(m, output="sf")
    plot(st)
}

## gh, all
rt = route(m, output="gh", alt=TRUE)

## add purposefully wrong locations
me <- rbind(m, c(0,0,34,32), m[1,])

str(rts <- route(me))

table(rts[,3])

(rts = route(me, output="sf"))

rte = route(me, output="gh")

rta = route(me, output="gh", alt=TRUE)

cat("\n--- Unconnected locations\n")
## both points snap to the road network, but the islands are not connected
## ("Connection between locations not found") - this must not lose the batch
mu <- rbind(m, c(4.1731, 73.5050, -0.6930, 73.1560), m[1,])
for (thr in c(1L, 4L)) {
    ok <- suppressWarnings(route(mu, output="gh", threads=thr))
    stopifnot(identical(ok$success, c(TRUE, TRUE, TRUE, FALSE, TRUE)),
              rJava::is.jnull(ok$paths[[4]]),
              !any(ok$points[,3] == 4))
    pts <- suppressWarnings(route(mu, threads=thr))
    stopifnot(setequal(unique(pts[,3]), c(1, 2, 3, 5)))
    if (have.sf) {
        st <- suppressWarnings(route(mu, output="sf", threads=thr))
        stopifnot(nrow(st) == nrow(mu),
                  is.na(st$dist[4]), is.na(st$time[4]),
                  all(!is.na(st$dist[-4])))
    }
}
## alt=TRUE keeps the failed response (and its errors) for inspection
ua <- suppressWarnings(route(mu, output="gh", alt=TRUE))
stopifnot(!ua$success[4], ua$responses[[4]]$hasErrors())
## single unconnected route returns an empty matrix rather than an error
stopifnot(nrow(suppressWarnings(route(mu[4, , drop=FALSE]))) == 0L)

cat("\n--- Instructions\n")
ins = gh.instructions(rte[[1]])
stopifnot(nrow(ins) == 13L,
          identical(ins$step, seq_len(nrow(ins))),
          abs(sum(ins$distance) - rte[[1]]$path$getDistance()) < 1e-6,
          abs(sum(ins$time) - rte[[1]]$path$getTime() / 1000) < 1e-6,
          ins$from[1] == 1L,
          ins$to[nrow(ins)] == nrow(ghroute:::ll(rte[[1]])))

ins_all = gh.instructions(rta)
stopifnot(nrow(ins_all) > 0L,
          all(c("route", "alt", "step") %in% names(ins_all)),
          all(ins_all$route %in% seq_len(nrow(me))))

if (have.sf) {
    ins_sf = gh.instructions(rta, geometry="sf")
    stopifnot(inherits(ins_sf, "sf"),
              nrow(ins_sf) == nrow(ins_all),
              all(as.character(sf::st_geometry_type(ins_sf$geometry)) ==
                  "LINESTRING"),
              all(as.character(sf::st_geometry_type(ins_sf$point)) ==
                  "POINT"),
              sf::st_crs(ins_sf)$epsg == 4326L)
}

cat("\n--- Profiles\n")
pr = gh.profiles()
stopifnot(is.data.frame(pr),
          nrow(pr) == 1L,
          isTRUE(pr$default[1]),
          identical(gh.profiles(rta)$name, pr$name))

## non-default routers must not fall back to the global default profile
rt_nd = router(pbf, ghcache, make.default=FALSE)
r1 = route(m[1, , drop=FALSE], router=rt_nd, output="gh")
stopifnot(identical(gh.profiles(rt_nd)$name, pr$name),
          length(r1$success) == 1L, isTRUE(r1$success))
r2 = route(m[1, , drop=FALSE], router=rt_nd,
           profile=gh.profile("car"), output="gh")
stopifnot(length(r2$success) == 1L, isTRUE(r2$success))
## the legacy default-profile store must not be consulted
ghenv = getFromNamespace("gh", "ghroute")
old.profile = ghenv$default.profile
ghenv$default.profile = "not-a-profile"
r3 = route(m[1, , drop=FALSE], router=rt_nd, output="gh")
ghenv$default.profile = old.profile
stopifnot(length(r3$success) == 1L, isTRUE(r3$success))

cat("Instructions and profiles OK\n")
