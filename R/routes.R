#' Construct an API request for a given route.
route <- function(route, ..., .api_key = get_api_key()) {
  if (missing(route))
    simpleError("No argument supplied for `route`!")
  if (missing(...))
    simpleError("No arguments supplied in dots (...)!")

  req <- httr2::request(r"[https://api.nexusmods.com]") |>
    httr2::req_url_path_append(getOption("nexusmods.version")) |>
    httr2::req_user_agent(getOption("nexusmods.userAgent")) |>
    httr2::req_headers_redacted(apikey = .api_key)

  dots <- as.character(rlang::list2(...))
  last <- dots[length(dots)]
  dots <- dots[-length(dots)]

  purrr::reduce(.f = httr2::req_url_path_append,
                .x = c(route, dots),
                .init = req) |>
    httr2::req_url_path_append(sprintf("%s.json", last))
}

mods <- \(...) route("games", getOption("nexusmods.game"), "mods", ...)

## Plural
#' @export
mods_updated <- function(p = c("d", "w", "m")) {
  mods("updated") |> httr2::req_url_query(mods("updated"), period = p)
}
#' @export
mods_latest_added <- \() mods("latest_added")
#' @export
mods_latest_updated <- \() mods("latest_updated")
#' @export
mods_trending <- \() mods("trending")

## Singular
#' @export
mod_changelogs <- \(modID) mods(modID, "changelogs")
#' @export
mod_specific <- \(modID) mods(modID)
#' @export
mod_md5 <- \(md5_hash) mods("md5_search", md5_hash)

#' Endorse the mod with ID modID (optionally a specific version thereof).
#' @export
mod_endorse <- function(modID, version) {
  if (missing(modID)) simpleError("modID was missing!")
  if (!missing(version))
    httr2::req_body_form(mods(modID, "endorse"), version = version)
  else
    mods(modID, "endorse")
}

#' Abstain from endorsing the mod with ID modID (optionally a specific version
#' thereof).
#' @export
mod_abstain <- function(modID, version) {
  if (missing(modID)) simpleError("modID was missing!")
  if (!missing(version))
    httr2::req_body_form(mods(modID, "abstain"), version = version)
  else
    mods(modID, "abstain")
}

#' @export
mod_files <- function(modID,
                      category = c("main",
                                   "update",
                                   "optional",
                                   "old_version",
                                   "miscellaneous")) {
  if (!missing(category) && category %in% c("main",
                                            "update",
                                            "optional",
                                            "old_version",
                                            "miscellaneous")) {
    httr2::req_url_query(mods(modID, "files"),
                         category = category,
                         .multi = "comma")
  } else {
    mods(modID, "files")
  }
}

#' @export
mod_file <- \(modID, fileID) mods("modID", "files", fileID)

## Mod tracking
#' @export
mods_tracked <- \() route("user", "tracked_mods")# GET

#' @export
mods_tracked_add <- function(modID) {
  mods_tracked() |>
    httr2::req_url_query(domain_name = getOption("nexusmods.game")) |>
    httr2::req_body_form(mod_id = modID)
  ## Automatically a POST request because it has a body.
}

#' @export
mods_tracked_delete <- function(modID) {
  mods_tracked_add(modID) |> httr2::req_method("DELETE")
}

## Querying Nexus Mods about what they know of games they support.
#' @export
game_info <- \() route("games", getOption("nexusmods.game"))
#' @export
games <- function(include_unapproved = c(TRUE, FALSE)) {
  if (!missing(include_unapproved) && include_unapproved) {
    httr2::req_url_query(route("games.json"), include_unaproved = TRUE)
  } else {
    route("games.json")
  }
}

## User validation and querying all endorsements given.
#' @export
user_validate <- \() route("users", "validate")
#' @export
user_endorsements <- \() route("user", "endorsements")

## Even the colour scheme route is supported here! Yay completeness!
#' @export
colour_scheme <- \() route("colourschemes")


## TODO ########################
## Nexus Mods SSO Integration ##
## #############################
##
## NOTE ######################################################################
## The single-sign on integration is an alternative to requiring the user's ##
## API key.                                                                 ##
## ###########################################################################
#' @export
mod_file_download <- function(modID, fileID, api_key, expiry) {
  if (!missing(api_key) || !missing(expiry)) {
    if (!rlang::is_installed("websocket")) {
      stop("The `websocket` package is required to be installed.")
    }

    ## TODO: when implementing this functionality an error must be thrown if
    ## either argument is missing when the other is provided. Both are necessary
    ## for premium users.
    .NotYetUsed(api_key)

    ws <- websocket::WebSocket$new("wss://sso.nexusmods.com/",
                                   autoConnect = FALSE)
    ## Set up callbacks here...
    ws$connect()
  } else {
    mods("modID", "files", fileID, "download_link")
  }
}
