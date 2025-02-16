## Consumers of the package should set the game, and if the API has changed
## versions they should set this too. Setting the userAgent is only necessary
## for applications that use this package as a library. Interactive usage of
## this package should not change the user agent string, so that Nexus Mods
## knows when people are using this package interactively to query the API.
##
## This `.onLoad` structure was copied from Advanced R 2nd Ed. (Thanks, Hadley!
## and dplyr authors).
.onLoad <- function(libname, pkgname) {
  op <- options()
  op.nexusmods <- list(
    nexusmods.game = "morrowind",
    nexusmods.version = "v1",
    nexusmods.userAgent =
      sprintf(r"[`nexusmods` package for R ("%s" on %s)]",
              version$nickname,
              version$platform)
  )
  toset <- !(names(op.nexusmods) %in% names(op))
  if (any(toset)) options(op.nexusmods[toset])

  invisible()
}
