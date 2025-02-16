#' Modified from the function of the same name exampled in the httr2
#' "Wrapping APIs" vignette.
get_api_key <- function() {
  key <- Sys.getenv("NEXUSMODS_API_KEY")
  if (identical(key, "")) {
    stop("No API key found in the user environment. Please supply a key with the `api_key` argument or by setting the NEXUSMODS_API_KEY environment variable.")
  }
  key
}
