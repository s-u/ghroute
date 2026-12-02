\name{gh.instructions}
\alias{gh.instructions}
\alias{gh.instructions.GHPath}
\alias{gh.instructions.GHRoutes}
\alias{print.gh_instructions}
\title{
  Turn-by-Turn Instructions
}
\description{
  Extracts the turn-by-turn instructions of a route as a data frame, one row
  per instruction. Instructions are available for \code{GHPath} objects and
  for complete \code{\link{GHRoutes}} results.
}
\usage{
gh.instructions(x, locale = "en", geometry = c("none", "sf", "list"), ...)

\method{gh.instructions}{GHPath}(x, locale = "en",
    geometry = c("none", "sf", "list"), ...)

\method{gh.instructions}{GHRoutes}(x, locale = "en",
    geometry = c("none", "sf", "list"), ...)

\method{print}{gh_instructions}(x, ..., n = 10L)
}
\arguments{
  \item{x}{a \code{GHPath} or \code{GHRoutes} object as returned by
    \code{route(..., output = "gh")}.}
  \item{locale}{string, name of the language locale used for the
    human-readable instruction text. See \code{\link{gh.translation}}.}
  \item{geometry}{geometry representation to add to the result:
    \code{"none"} for no geometry, \code{"sf"} for \code{sf} line and point
    columns (requires the \pkg{sf} package), or \code{"list"} for a
    list-column of latitude/longitude matrices.}
  \item{n}{maximum number of rows printed.}
  \item{...}{parameters passed to methods.}
}
\details{
  The instructions are read from the GraphHopper \code{ResponsePath} Java
  object. The returned data frame has one row per instruction with the
  columns \code{step}, \code{sign}, \code{direction}, \code{street},
  \code{text}, \code{distance} (metres), \code{time} (seconds), and
  \code{from}/\code{to} indices.

  \code{from} and \code{to} are inclusive, 1-based row indices into the
  point matrix returned by \code{as.matrix()} on the path (columns
  \code{lat} and \code{lon}). The geometry of a step is
  \code{path[from:to, ]}. Consecutive steps share their boundary point, so
  \code{to} of a step is the \code{from} of the next step. The final step
  starts at the last path point; its \code{sf} line geometry is therefore an
  empty line string.

  \code{sign} is the raw GraphHopper sign constant, which is convenient for
  filtering. \code{direction} is a fixed snake-case label derived from it,
  such as \code{"continue"}, \code{"turn_left"}, \code{"roundabout"} or
  \code{"arrive"}; it is \code{NA} for unknown constants. \code{street} is
  the street name reported by GraphHopper and \code{text} is the localized
  turn description.

  With \code{geometry = "sf"}, two \code{sfc} columns are added:
  \code{geometry} contains the \code{LINESTRING} of each step and
  \code{point} contains the maneuver point (\code{POINT}) at the beginning
  of the step. Both use WGS 84 (EPSG:4326). With
  \code{geometry = "list"}, a \code{points} list-column with
  latitude/longitude matrices is added instead.

  For a \code{GHRoutes} object all successful routes are combined and the
  columns \code{route} (input row) and \code{alt} (alternative index, 1 for
  the best route) are prepended. Failed routes are omitted. If the routes
  were computed with \code{alt = TRUE}, every alternative is included.
}
\value{
  A data frame of class \code{"gh_instructions"} with one row per
  instruction, or \code{NULL} for a path without instructions.
}
\note{
  Instruction extraction is implemented in R on top of the Java bindings.
  Each instruction is a Java object, so extracting very large numbers of
  routes is slower than plain matrix routing.
}
\seealso{
  \code{\link{router}}, \code{\link{GHRoutes}}, \code{\link{gh.profiles}}
}
\examples{
\dontrun{
## see ?router for how to create a router and routes
rts <- route(m, output = "gh")

## instructions of a single route
gh.instructions(rts[[1]])

## localized descriptions
gh.instructions(rts[[1]], locale = "de")

## all routes at once, with sf geometries
gh.instructions(rts, geometry = "sf")
}
}
\keyword{manip}
