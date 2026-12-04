## Real-world routing needs a map download plus a lot of memory, time and disk
## space, so these tests run only when RUN_TESTS is set. The OSM extract and the
## GraphHopper cache are kept in GHROUTE_TEST_DIR (default: this directory) and
## reused between runs; set CLEAR_CACHE to rebuild the graph.

skip_if_no_routing <- function() {
    skip_on_cran()
    skip_if_not(nzchar(Sys.getenv("RUN_TESTS")),
                "RUN_TESTS not set (real-world routing tests are opt-in)")
}

.test_env <- new.env(parent = emptyenv())

## Builds (once per session) the Maldives router and makes it the default.
maldives_router <- function() {
    skip_if_no_routing()
    if (!is.null(.test_env$router))
        return(.test_env$router)

    dir <- Sys.getenv("GHROUTE_TEST_DIR", ".")
    pbf <- file.path(dir, "osm", "maldives.pbf")
    ghcache <- file.path(dir, "gh-cache-maldives")

    if (!file.exists(pbf)) {
        dir.create(dirname(pbf), showWarnings = FALSE, recursive = TRUE)
        utils::download.file("https://download.geofabrik.de/asia/maldives-latest.osm.pbf",
                             pbf, mode = "wb", quiet = TRUE)
    }
    if (dir.exists(ghcache) && nzchar(Sys.getenv("CLEAR_CACHE")))
        unlink(ghcache, recursive = TRUE)

    .test_env$pbf <- pbf
    .test_env$ghcache <- ghcache
    .test_env$router <- router(pbf, ghcache)
}

## Routes used across the tests: three good ones (two in Malé, one in Addu).
routes_ok <- function() matrix(c( 4.1731, 73.5050,  4.1760, 73.5175,
                                  4.1731, 73.5050,  4.2120, 73.5420,
                                 -0.6930, 73.1560, -0.6050, 73.0880), , 4, TRUE)

## Row 4 can't be routed (0,0 is in the ocean, so no point snaps to a road).
routes_bad_point <- function() rbind(routes_ok(), c(0, 0, 34, 32), routes_ok()[1, ])

## Row 4 snaps fine but Malé and Addu are not connected by road
## ("Connection between locations not found").
routes_unconnected <- function()
    rbind(routes_ok(), c(4.1731, 73.5050, -0.6930, 73.1560), routes_ok()[1, ])

have_sf <- function() requireNamespace("sf", quietly = TRUE)
