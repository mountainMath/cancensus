# Internal functions that do useful things frequently required in other functions

# In-memory session cache for metadata (vector and region lists). Sits in
# front of the tempdir() file cache so repeated calls within a session don't
# pay the disk read + deserialization cost on every access.
.cancensus_session_cache <- new.env(parent = emptyenv())

session_cache_get <- function(key){
  if (exists(key, envir = .cancensus_session_cache, inherits = FALSE)) {
    get(key, envir = .cancensus_session_cache, inherits = FALSE)
  } else {
    NULL
  }
}

session_cache_set <- function(key, value){
  assign(key, value, envir = .cancensus_session_cache)
  value
}

# Whether this is the first time in the session this gets called for `key`, for things that should
# only happen once per session
once_per_session <- function(key){
  if (isTRUE(session_cache_get(key))) return(FALSE)
  session_cache_set(key, TRUE)
  TRUE
}

# Metadata from the CensusMapper API gets kept for the session. `fetch` is a function that gets it
# from the API, and is called if there is nothing cached yet or if not to `use_cache`. Unless `quiet`
# says so when reading from the cache with the message `reading_id`, and warns with `outdated_id`
# if what is cached is more than a day old.
session_cached <- function(key, use_cache, fetch, quiet = TRUE, reading_id = NULL, outdated_id = NULL){
  cached <- if (use_cache) session_cache_get(key)
  if (is.null(cached)) {
    result <- fetch()
    attr(result, "last_updated") <- Sys.time()
    return(session_cache_set(key, result))
  }
  if (!quiet) {
    if (!is.null(reading_id)) cc_inform(reading_id)
    last_updated <- attr(cached, "last_updated")
    if (!is.null(outdated_id) &&
        (is.null(last_updated) || difftime(Sys.time(), last_updated, units = "days") > 1)) {
      cc_warn(outdated_id)
    }
  }
  cached
}

cancensus_base_url <- function(){
  url <- getOption("cancensus.base_url")
  if (is.null(url)) url <- "https://censusmapper.ca"
  url
}

#' User agent sent with CensusMapper API requests
#'
#' @description
#' Identifies the package and its version to the CensusMapper API, in the form
#' `cancensus/<version> httr/<version> R/<version>`. Packages or tools building on
#' **cancensus** can identify themselves by setting the `cancensus.user_agent_prefix`
#' option, e.g. `options(cancensus.user_agent_prefix = "mypackage/1.2.3")`, which gets
#' prepended to the user agent string.
#'
#' @return A character string
#' @keywords internal
cancensus_user_agent <- function(){
  ua <- paste0("cancensus/", utils::packageVersion("cancensus"),
               " httr/", utils::packageVersion("httr"),
               " R/", getRversion())
  prefix <- getOption("cancensus.user_agent_prefix")
  if (is.character(prefix) && length(prefix) == 1 && !is.na(prefix)) {
    # Header values must be a single line without control characters
    prefix <- trimws(gsub("[[:cntrl:]]+", " ", prefix))
    if (nchar(prefix) > 0) ua <- paste(prefix, ua)
  }
  ua
}

# Request configuration shared by all CensusMapper API requests
cm_request_config <- function(quiet = TRUE){
  config <- httr::user_agent(cancensus_user_agent())
  if (!quiet) config <- c(config, httr::progress())
  config
}

# All requests to the CensusMapper API should go through these wrappers so that
# they carry the package user agent. Shows a progress bar unless `quiet`.
cm_GET <- function(url, ..., quiet = TRUE){
  httr::GET(url, cm_request_config(quiet), ...)
}

cm_POST <- function(url, body = NULL, ..., quiet = TRUE){
  httr::POST(url, cm_request_config(quiet), body = body, ...)
}

# GET `url` from the CensusMapper API, retrying as `retry_api_call()` does. Unlike `cm_GET()`
# this always retries when the server is busy, and `retry` sets the number of further attempts on
# other transient failures. `quiet` suppresses messages about retries, `progress` shows a progress bar.
cm_GET_retry <- function(url, ..., retry = 0, quiet = TRUE, progress = !quiet, language = NULL){
  retry_api_call(function() cm_GET(url, ..., quiet = !progress), retries = retry, quiet = quiet,
                 language = language)
}

# Query the CensusMapper API at `endpoint`, with `retry` further attempts on transient failures.
# Stops if the request fails. Unless `quiet` says how much got downloaded, with the message `size_id`.
cm_api_request <- function(endpoint, body, ..., retry = 0, quiet = FALSE, size_id = NULL, language = NULL){
  url <- paste0(cancensus_base_url(), "/api/v1/", endpoint)
  response <- retry_api_call(function() cm_POST(url, body = body, ..., quiet = quiet),
                             retries = retry, quiet = quiet, language = language)
  handle_cm_status_code(response, NULL, language = language)
  content_length <- as.numeric(response$headers$`content-length`)
  if (!quiet && !is.null(size_id) && length(content_length) > 0 && !is.na(content_length) && content_length > 0) {
    cc_inform(size_id, size = format_bytes(content_length, language), .language = language)
  }
  response
}

# The csv data of a response from the CensusMapper API, with all columns as text
cm_read_csv <- function(response, ...){
  readr::read_csv(I(httr::content(response, type = "text", encoding = "UTF-8")),
                  col_types = readr::cols(.default = "c"), ...)
}

# Description of why a download failed, or NULL if it did not. `response` is the response or the
# error raised by the request.
download_failure <- function(response, language = NULL){
  if (inherits(response, "error")) {
    conditionMessage(response)
  } else if (httr::http_error(response)) {
    cc_msg("hosted_http_status", status = httr::status_code(response), .language = language)
  }
}

valid_api_key <- function(api_key){
  !is.null(api_key) && is.character(api_key) && substr(api_key,1,13)=="CensusMapper_"
}

robust_api_key <- function(api_key){
  api_key <- if (!valid_api_key(api_key) && nchar(Sys.getenv("CM_API_KEY")) > 1) { Sys.getenv("CM_API_KEY") } else { api_key }
  api_key <- if (!valid_api_key(api_key) && !is.null(getOption("cancensus.api_key"))) { getOption("cancensus.api_key") } else { api_key }
  api_key
}

# Append arguments to the path of the local cache directory.
cache_path <- function(...) {
  cache_dir <- Sys.getenv("CM_CACHE_PATH")
  if (nchar(cache_dir)==0) {
    if (!is.null(getOption("cancensus.cache_path"))) {
      cache_dir <- getOption("cancensus.cache_path")
    } else {
      cache_dir <- tempdir()
    }
  }
  if (!is.character(cache_dir)) {
    cc_abort("cache_path_invalid")
  }
  if (!file.exists(cache_dir)) {
    dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
    if (!dir.exists(cache_dir)) {
      cc_abort("cache_dir_create_failed", path = cache_dir)
    }
  }
  cache_key <- paste0(...)
  if (!identical(cache_key, character(0)))
    cache_dir <- file.path(cache_dir, paste0(...))
  cache_dir
}

# Whether downloaded data outlives the R session. `base_path` is an explicit cache location
# overriding the cancensus cache path, for functions with a `cache_path` argument.
cache_is_persistent <- function(base_path = NULL){
  !is.null(base_path) ||
    nchar(Sys.getenv("CM_CACHE_PATH")) > 0 ||
    !is.null(getOption("cancensus.cache_path"))
}

# Warn that downloaded data won't be kept across sessions. Called after data has been downloaded
# and saved, so failed requests don't use up the warning and handlers that turn it into an error
# don't lose the download. Warns once per session, per call would flood users querying in a loop.
warn_if_cache_not_persistent <- function(base_path = NULL, quiet = FALSE, language = NULL){
  if (!quiet && !cache_is_persistent(base_path) && once_per_session("cache_warning_shown")) {
    cc_warn("cache_not_persistent", .language = language)
  }
  invisible(NULL)
}


# Escape regex metacharacters so user input can be matched literally
regex_escape <- function(x) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)
}

# Translate plain census years to canonical dataset identifiers, leaving anything else unchanged.
# The CensusMapper API accepts plain years too, but translating on the client keeps a single
# cache key per dataset and lets local metadata lookups (e.g. dataset_attribution()) match.
# Identifiers are case sensitive (some xtab datasets have lowercase letters), so no case folding.
translate_dataset <- function(dataset) {
  dataset <- as.character(dataset)
  translations <- c("1981"="CA1981",
                    "1986"="CA1986",
                    "1991"="CA1991",
                    "1996"="CA1996",
                    "2001"="CA01",
                    "2006"="CA06",
                    "2011"="CA11",
                    "2016"="CA16",
                    "2021"="CA21",
                    "2026"="CA26")
  is_year <- dataset %in% names(translations)
  dataset[is_year] <- unname(translations[dataset[is_year]])
  dataset
}

# Validate a language parameter, valid choices are "en" and "fr"
validate_language <- function(language){
  valid_languages <- c("en","fr")
  language <- if (is.character(language) && length(language)==1) tolower(language) else NA_character_
  if (!(language %in% valid_languages)) {
    cc_abort("invalid_language", choices = valid_languages)
  }
  language
}

# Language of a list of vectors: the explicitly requested language if there is one, otherwise
# the language the vector list was retrieved in, otherwise the session default.
vector_list_language <- function(vector_list, language = NULL){
  if (is.null(language)) language <- attr(vector_list, "language")
  if (is.null(language)) language <- getOption("cancensus.language", "en")
  validate_language(language)
}

is_blank <- function(x){
  is.na(x) | !nzchar(trimws(x))
}

# Warn once per session and dataset, per call would flood users querying in a loop
warn_language_fallback <- function(dataset, n_missing, n_total, language = NULL){
  if (!once_per_session(paste0("language_fallback_warning_", dataset))) return(invisible(NULL))
  if (n_missing == n_total) {
    cc_warn("french_labels_unavailable_dataset", dataset = dataset, .language = language)
  } else {
    cc_warn("french_labels_unavailable_vectors", n = format_number(n_missing, language),
            total = format_number(n_total, language), dataset = dataset, .language = language)
  }
  invisible(NULL)
}

clean_vector_list <- function(vector_list,dataset=NULL,language=getOption("cancensus.language", "en")){
  if (!inherits(vector_list,"data.frame")) {
    if (inherits(vector_list,"character")) {
      if (is.null(dataset))  dataset <- dataset_from_vector_list(vector_list)
      vector_list = list_census_vectors(dataset, language = language) %>%
        dplyr::filter(vector %in% vector_list)
    } else
      cc_abort("vector_list_unparseable", vector_list = vector_list, .language = language)
  }
  vector_list
}

dataset_from_vector_list <- function(vector_list){
  dataset <- attr(vector_list,'dataset')
  if (is.null(dataset)) {
    vectors = if (inherits(vector_list,"character")) vector_list else vector_list$vector
    dataset <- unique(sub("^[^_]+_([^_]+).*$", "\\1", as.character(vectors)))
    if (length(dataset)!=1) cc_abort("dataset_undetermined")
  }
  dataset
}

cancensus_na_strings <- c("x", "X", "F", "...", "..", "-","N","*","**")

# HTTP status codes of transient failures. The CensusMapper API answers 503 with a Retry-After
# header when it is busy, 429 means too many requests. Both always get retried a few times.
busy_status_codes <- c(429, 503)
transient_status_codes <- c(408, 502, 504)

# Wrapper so that tests can skip the waiting
cc_sleep <- function(seconds) Sys.sleep(seconds)

#' Make an API call, retrying on transient failures
#'
#' Retries with exponential backoff, honouring a `Retry-After` header of up to 60 seconds.
#' Responses saying the server is busy (HTTP 503 or 429) get retried up to
#' `max(retries, busy_retries)` times, other transient HTTP errors (408, 502, 504) and network
#' errors up to `retries` times. Other responses, including other server errors, are returned
#' as they are.
#'
#' @param call_fn Function making the request and returning an httr response
#' @param retries Number of further attempts on transient failures
#' @param busy_retries Minimum number of further attempts when the server is busy
#' @param quiet Whether to suppress messages about retries. Waits of more than 2 seconds for a
#'   busy server are always reported.
#' @param language Language of the messages, see \code{message_language}
#' @return The last httr response
#' @keywords internal
retry_api_call <- function(call_fn, retries = 0, busy_retries = 2, quiet = FALSE, language = NULL) {
  done <- 0
  repeat {
    response <- tryCatch(call_fn(), error = function(e) e)
    if (inherits(response, "error")) {
      if (done >= retries) stop(response)
      wait_time <- 2 ^ done
      if (!quiet) {
        cc_inform("retry_network", error = conditionMessage(response), wait = wait_time,
                  attempt = done + 2, max = retries + 1, .language = language)
      }
    } else {
      status <- httr::status_code(response)
      busy <- status %in% busy_status_codes
      allowed <- if (busy) max(retries, busy_retries) else if (status %in% transient_status_codes) retries else 0
      if (done >= allowed) return(response)
      wait_time <- 2 ^ done
      retry_after <- suppressWarnings(as.numeric(httr::headers(response)$`retry-after`))
      if (length(retry_after) == 1 && !is.na(retry_after) && retry_after > 0) {
        wait_time <- max(wait_time, min(ceiling(retry_after), 60))
      }
      if (!quiet || (busy && wait_time > 2)) {
        cc_inform(if (busy) "retry_busy" else "retry_http", status = status, wait = wait_time,
                  attempt = done + 2, max = allowed + 1, .language = language)
      }
    }
    cc_sleep(wait_time)
    done <- done + 1
  }
}

#' Format bytes to human-readable size
#' @param bytes Number of bytes
#' @param language Language for units and decimal mark, see \code{message_language}
#' @keywords internal
format_bytes <- function(bytes, language = NULL) {
 language <- message_language(language)
 units <- if (language == "fr") c("o", "Ko", "Mo", "Go") else c("B", "KB", "MB", "GB")
 if (bytes < 1024) return(paste0(bytes, " ", units[1]))
 exponent <- if (bytes < 1024^2) 1 else if (bytes < 1024^3) 2 else 3
 size <- sprintf("%.1f", bytes / 1024^exponent)
 if (language == "fr") size <- sub(".", ",", size, fixed = TRUE)
 paste0(size, " ", units[exponent + 1])
}

as.num = function(x, na.strings = cancensus_na_strings) {
  stopifnot(is.character(x))
  na = x %in% na.strings
  x[na] = 0
  x = as.numeric(x)
  x[na] = NA_real_
  x
}

as.int = function(x, na.strings = cancensus_na_strings) {
  stopifnot(is.character(x))
  na = x %in% na.strings
  x[na] = 0
  x = as.integer(x)
  x[na] = NA_integer_
  x
}

check_recalled_data_and_warn <- function(meta_file,params,language=NULL){
  cached_data<-generate_metadata(meta_file,params)
  recalled_data <- list_recalled_cached_data(cached_data,warn_only_once=TRUE)
  if (!is.null(recalled_data) && nrow(recalled_data)>0) {
    cc_warn("recalled_loaded_data", .language = language)
  }
  invisible(NULL)
}

check_for_recalled_data_and_warn <- function(){
  recalled_data <- list_recalled_cached_data(warn_only_once=TRUE)
  if (!is.null(recalled_data) && nrow(recalled_data)>0) {
    cc_warn("recalled_cached_data")
  }
  invisible(NULL)
}

# Check the cache for recalled data, the first time data gets requested in a session
first_run_checks <- function(){
  if (once_per_session("first_run_checks")) check_for_recalled_data_and_warn()
  invisible(NULL)
}

#' A dataset with code table summaries for census data
#'
#' The census division and census subdivision types (the \code{municipal_status}
#' of regions) of the 1981 to 2026 censuses, with the most recent description
#' of each code.
#' @name CODES_TABLE
#' @docType data
#' @author derived from StatCan definitions
#' @references \url{https://www12.statcan.gc.ca/census-recensement/2026/geo/ref/domain-domaine/index2026-eng.cfm?lang=e&id=CSDTYPE}, \url{https://www12.statcan.gc.ca/census-recensement/2026/geo/ref/domain-domaine/index2026-eng.cfm?lang=e&id=CDTYPE}, \url{https://www12.statcan.gc.ca/census-recensement/2021/geo/ref/domain-domaine/index2021-eng.cfm?lang=e&id=CSDTYPE}, \url{https://www150.statcan.gc.ca/n1/pub/92-151-g/2011001/tech-eng.htm}, \url{https://www12.statcan.gc.ca/census-recensement/2006/ref/dict/tables-tableaux-eng.cfm}, \url{https://www12.statcan.gc.ca/english/census01/Products/Reference/dict/geo012.htm}, \url{https://www.statcan.gc.ca/en/subjects/standard/sgc/1996/1996-info-rens}, \url{https://www12.statcan.gc.ca/access_acces/push_pdf.cfm?FILE_REQUESTED=\%5CEnglish\%5Ccensus86\%5Creference&File_Name=CS99-101-1987-eng.pdf}
#' @keywords data
NULL

#' A dataset City of Vancouver skytrain station locations
#' @name COV_SKYTRAIN_STATIONS
#' @docType data
#' @author City of Vancouver Open Data
#' @references \url{https://opendata.vancouver.ca/explore/dataset/rapid-transit-stations/information/}
#' @keywords data
NULL


