test_that("gh.profiles lists the router's profiles", {
    maldives_router()
    pr <- gh.profiles()
    expect_s3_class(pr, "data.frame")
    expect_equal(nrow(pr), 1L)
    expect_true(pr$default[1])

    expect_warning(rta <- route(routes_bad_point(), output = "gh", alt = TRUE),
                   "not successful")
    expect_identical(gh.profiles(rta)$name, pr$name)
})

test_that("non-default routers don't fall back to the global default profile", {
    maldives_router()
    pr <- gh.profiles()
    m1 <- routes_ok()[1, , drop = FALSE]

    rt_nd <- router(.test_env$pbf, .test_env$ghcache, make.default = FALSE)
    expect_identical(gh.profiles(rt_nd)$name, pr$name)

    r1 <- route(m1, router = rt_nd, output = "gh")
    expect_length(r1$success, 1L)
    expect_true(r1$success)

    r2 <- route(m1, router = rt_nd, profile = gh.profile("car"), output = "gh")
    expect_length(r2$success, 1L)
    expect_true(r2$success)

    ## the legacy default-profile store must not be consulted
    ghenv <- getFromNamespace("gh", "ghroute")
    old.profile <- ghenv$default.profile
    ghenv$default.profile <- "not-a-profile"
    withr::defer(ghenv$default.profile <- old.profile)
    r3 <- route(m1, router = rt_nd, output = "gh")
    expect_length(r3$success, 1L)
    expect_true(r3$success)
})
