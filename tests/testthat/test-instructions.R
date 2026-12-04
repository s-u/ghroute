test_that("instructions for a single path add up to the path", {
    maldives_router()
    expect_warning(rte <- route(routes_bad_point(), output = "gh"), "not successful")
    p <- rte[[1]]

    ins <- gh.instructions(p)
    expect_equal(nrow(ins), 13L)
    expect_identical(ins$step, seq_len(nrow(ins)))
    expect_equal(sum(ins$distance), p$path$getDistance(), tolerance = 1e-6)
    expect_equal(sum(ins$time), p$path$getTime() / 1000, tolerance = 1e-6)
    expect_equal(ins$from[1], 1L)
    expect_equal(ins$to[nrow(ins)], nrow(ghroute:::ll(p)))
})

test_that("instructions for alternative routes are stacked by route", {
    maldives_router()
    me <- routes_bad_point()
    expect_warning(rta <- route(me, output = "gh", alt = TRUE), "not successful")

    ins_all <- gh.instructions(rta)
    expect_gt(nrow(ins_all), 0L)
    expect_true(all(c("route", "alt", "step") %in% names(ins_all)))
    expect_true(all(ins_all$route %in% seq_len(nrow(me))))

    skip_if_not(have_sf(), "sf not installed")
    ins_sf <- gh.instructions(rta, geometry = "sf")
    expect_s3_class(ins_sf, "sf")
    expect_equal(nrow(ins_sf), nrow(ins_all))
    expect_true(all(as.character(sf::st_geometry_type(ins_sf$geometry)) == "LINESTRING"))
    expect_true(all(as.character(sf::st_geometry_type(ins_sf$point)) == "POINT"))
    expect_equal(sf::st_crs(ins_sf)$epsg, 4326L)
})
