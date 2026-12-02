
<!-- README.md is generated from README.Rmd. Please edit that file -->

# ghroute

<!-- badges: start -->

<!-- badges: end -->

**ghroute** provides fast street routing and navigation in R using
[OpenStreetMap](https://www.openstreetmap.org) data. It embeds the
[GraphHopper](https://www.graphhopper.com/) routing engine directly into
R via [rJava](https://cran.r-project.org/package=rJava), so it is
completely self-contained: no API keys, no web service and no separate
server process. It can compute many routes in a single batch, optionally
in parallel threads.

## Installation

ghroute needs **Java 8 or newer** and the **rJava** package.

1.  Install a Java Development Kit (JDK), for example from
    [Adoptium](https://adoptium.net/) or your system package manager
    (`brew install openjdk`, `apt install default-jdk`, …).

2.  Make sure R can find Java. On macOS and Linux you may need to run
    `R CMD javareconf` (with `sudo` on Linux) after installing Java.

3.  Install rJava and check that it works:

    ``` r
    install.packages("rJava")
    rJava::.jinit()
    ```

4.  Install ghroute from GitHub:

    ``` r
    # install.packages("remotes")
    remotes::install_github("janithwanni/ghroute")
    ```

    The upstream version is available from
    [s-u/ghroute](https://github.com/s-u/ghroute).

Optionally, install [sf](https://r-spatial.github.io/sf/) to get routes
as simple features:

``` r
install.packages("sf")
```

## Usage

### 1. Get an OpenStreetMap extract

Routing works on an OSM extract in `.osm.pbf` format. Regional extracts
can be downloaded from [Geofabrik](https://download.geofabrik.de/). Here
we use the Maldives (about 4 MB):

``` r
options(timeout = 600)  # the default 60 s timeout is often too short
pbf <- "maldives-latest.osm.pbf"
download.file("https://download.geofabrik.de/asia/maldives-latest.osm.pbf",
              pbf, mode = "wb")
```

### 2. Create a router

``` r
library(ghroute)

router(pbf, "gh-cache-maldives")
```

The first call imports the map and builds a routing graph in the cache
directory, which can take a while for large maps. Later calls with the
same cache directory load it almost instantly. The router becomes the
default for subsequent `route()` calls.

### 3. Compute routes

A single route takes start latitude/longitude and end
latitude/longitude:

``` r
rt <- route(4.1731, 73.5050, 4.1760, 73.5175)
str(rt)
#>  num [1:23, 1:2] 4.17 4.17 4.17 4.17 4.17 ...
#>  - attr(*, "dimnames")=List of 2
#>   ..$ : NULL
#>   ..$ : chr [1:2] "lat" "lon"
```

Many routes are computed in one batch from a four-column matrix
(`lat1, lon1, lat2, lon2`). Use `threads` to route in parallel:

``` r
m <- matrix(c( 4.1731, 73.5050,  4.1760, 73.5175,
               4.1731, 73.5050,  4.2120, 73.5420,
              -0.6930, 73.1560, -0.6050, 73.0880), ncol = 4, byrow = TRUE)

rts <- route(m, threads = 2)       # matrix with lat, lon, index columns
paths <- rts2list(rts, nrow(m))    # one matrix per input row
```

### 4. Choose an output format

| `output=` | Result |
|----|----|
| `"matrix"` (default) | Matrix of `lat`, `lon` (and `index` for several routes) |
| `"sf"` | Data frame with travel `time` (s), `dist` (m) and a line-string `geometry` column (needs **sf**) |
| `"gh"` | `GHRoutes` object exposing the GraphHopper Java results, including alternative routes (`alt = TRUE`) and turn-by-turn instructions |

``` r
route(m, output = "sf")
#> Simple feature collection with 3 features and 2 fields
#>      time      dist                       geometry
#> 1 179.923  2225.555 LINESTRING (73.50491 4.1730...
#> 2 686.416  7919.656 LINESTRING (73.50491 4.1730...
#> 3 828.414 13303.847 LINESTRING (73.15535 -0.690...
```

### Memory

GraphHopper can need a lot of memory for large maps. Raise Java’s memory
limit **before** Java is started, i.e. before calling `router()` or
loading any other Java-based package:

``` r
options(java.parameters = "-Xmx8g")
library(ghroute)
```

## Learn more

- `vignette("ghroute")` walks through routing profiles, output formats,
  alternative routes and turn-by-turn instructions.
- `?router` documents all arguments.

## License

Apache License 2.0. GraphHopper is also licensed under the Apache
License 2.0.
