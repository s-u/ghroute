test_that("two-point and matrix routing return points", {
    maldives_router()

    rt <- route(4.1731, 73.5050, 4.1760, 73.5175)
    expect_true(is.matrix(rt))
    expect_identical(colnames(rt), c("lat", "lon"))
    expect_gt(nrow(rt), 1L)

    rts <- route(routes_ok())
    expect_identical(colnames(rts), c("lat", "lon", "index"))
    expect_setequal(unique(rts[, 3]), 1:3)
})

test_that("sf output has one row per route with time and distance", {
    maldives_router()
    skip_if_not(have_sf(), "sf not installed")

    st <- route(routes_ok(), output = "sf")
    expect_s3_class(st, "sf")
    expect_equal(nrow(st), 3L)
    expect_false(anyNA(st$time))
    expect_false(anyNA(st$dist))
})

test_that("gh output works for best and alternative routes", {
    maldives_router()

    rt <- route(routes_ok(), output = "gh")
    expect_s3_class(rt, "GHRoutes")
    expect_true(all(rt$success))

    ra <- route(routes_ok(), output = "gh", alt = TRUE)
    expect_s3_class(ra, "GHRoutes")
    expect_length(ra$responses, 3L)
})

test_that("locations that don't snap to the network fail only their own route", {
    maldives_router()
    me <- routes_bad_point()

    expect_warning(rts <- route(me), "1 routes were not successful")
    expect_setequal(unique(rts[, 3]), c(1, 2, 3, 5))

    if (have_sf()) {
        expect_warning(st <- route(me, output = "sf"), "not successful")
        expect_equal(nrow(st), nrow(me))
        expect_true(is.na(st$dist[4]))
    }

    expect_warning(rte <- route(me, output = "gh"), "not successful")
    expect_identical(rte$success, c(TRUE, TRUE, TRUE, FALSE, TRUE))
    expect_warning(route(me, output = "gh", alt = TRUE), "not successful")
})

for (thr in c(1L, 4L)) {
    test_that(paste0("unconnected locations don't lose the batch (threads = ", thr, ")"), {
        maldives_router()
        mu <- routes_unconnected()

        expect_warning(ok <- route(mu, output = "gh", threads = thr), "not successful")
        expect_identical(ok$success, c(TRUE, TRUE, TRUE, FALSE, TRUE))
        expect_true(rJava::is.jnull(ok$paths[[4]]))
        expect_false(any(ok$points[, 3] == 4))

        expect_warning(pts <- route(mu, threads = thr), "not successful")
        expect_setequal(unique(pts[, 3]), c(1, 2, 3, 5))

        skip_if_not(have_sf(), "sf not installed")
        expect_warning(st <- route(mu, output = "sf", threads = thr), "not successful")
        expect_equal(nrow(st), nrow(mu))
        expect_true(is.na(st$dist[4]))
        expect_true(is.na(st$time[4]))
        expect_false(anyNA(st$dist[-4]))
    })
}

test_that("alt = TRUE keeps the failed response and its errors", {
    maldives_router()
    expect_warning(ua <- route(routes_unconnected(), output = "gh", alt = TRUE),
                   "not successful")
    expect_false(ua$success[4])
    expect_true(ua$responses[[4]]$hasErrors())
})

test_that("a single unconnected route returns an empty matrix", {
    maldives_router()
    expect_warning(rt <- route(routes_unconnected()[4, , drop = FALSE]), "not successful")
    expect_equal(nrow(rt), 0L)
})

test_that("avoid routes around blocked areas", {
    maldives_router()
    p <- routes_ok()[1, ]
    usual <- route(p[1], p[2], p[3], p[4])
    mid <- usual[nrow(usual) %/% 2, ]
    blk <- sprintf("%f,%f,60", mid[1], mid[2])

    rt <- route(p[1], p[2], p[3], p[4], avoid = blk)
    expect_identical(colnames(rt), c("lat", "lon"))
    expect_false(isTRUE(all.equal(rt, usual)))

    gh <- route(routes_ok(), avoid = blk, output = "gh")
    expect_s3_class(gh, "GHRoutes")
    expect_true(all(gh$success))
    expect_gt(nrow(gh.instructions(gh[[1]])), 0L)

    ## a start point inside the blocked area fails only its own route
    me <- rbind(routes_ok(), c(mid, p[3:4]))
    expect_warning(bad <- route(me, avoid = blk, output = "gh"), "1 routes were not successful")
    expect_identical(bad$success, c(TRUE, TRUE, TRUE, FALSE))

    skip_if_not(have_sf(), "sf not installed")
    poly <- sf::st_buffer(sf::st_sfc(sf::st_point(mid[2:1]), crs = 4326), 60)
    st <- route(routes_ok(), avoid = poly, output = "sf")
    expect_s3_class(st, "sf")
    expect_equal(nrow(st), 3L)
    expect_false(anyNA(st$dist))
})
