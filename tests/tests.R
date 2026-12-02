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
