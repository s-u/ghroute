\name{gh.profiles}
\alias{gh.profiles}
\title{
  Routing Profiles
}
\description{
  Lists the profiles configured for a GraphHopper router.
}
\usage{
gh.profiles(router = .default())
}
\arguments{
  \item{router}{a router object returned by \code{\link{router}}, or a
    \code{\link{GHRoutes}} object. Defaults to the current default router.}
}
\details{
  Profiles are fixed when the routing cache is built; changing the profiles
  requires a new cache directory (or deleting the old one). The result lists
  the profiles configured for the router in the order in which they were
  supplied to \code{router()}.

  The first profile is marked as \code{default = TRUE}. It is the profile
  used by \code{route()} when \code{profile} is omitted.

  Calling \code{gh.profiles()} on a router created with \code{open = FALSE}
  works as well, even though such a router cannot compute routes in the
  current session.
}
\value{
  A data frame with one row per profile and the columns \code{name},
  \code{vehicle}, \code{weighting}, \code{turn.costs} and \code{default}
  (logical, \code{TRUE} for the first profile). A router without profiles
  yields a zero-row data frame with the same columns.
}
\seealso{
  \code{\link{router}}, \code{\link{gh.profile}},
  \code{\link{gh.instructions}}
}
\examples{
\dontrun{
## see ?router for how to create a router
gh.profiles()

## profiles of a specific router or a routing result
gh.profiles(router_obj)
gh.profiles(rts)
}
}
\keyword{manip}
