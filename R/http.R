# Shared HTTP layer.
#
# Every network request in the package goes through `.mp_http_request()`, so
# that all providers send the same honest User-Agent, are throttled per host,
# and retry transient failures in the same way. Nothing here shells out to
# curl or uses utils::download.file().

.mp_user_agent <- function() {
  version <- tryCatch(
    as.character(utils::packageVersion("militaRy")),
    error = function(e) "dev"
  )
  ua <- paste0(
    "militaRy/", version,
    " (R package for research; +https://github.com/tamirlibel/militaRy_public"
  )
  contact <- getOption("militaRy.contact")
  if (is.character(contact) && length(contact) == 1L && !is.na(contact) && nzchar(contact)) {
    ua <- paste0(ua, "; mailto:", contact)
  }
  paste0(ua, ")")
}

.mp_url_host <- function(url) {
  host <- sub("^[a-zA-Z][a-zA-Z0-9+.-]*://([^/:?#]+).*$", "\\1", as.character(url))
  host[identical(host, as.character(url))] <- "unknown-host"
  tolower(host)
}

.mp_http_is_transient <- function(resp) {
  httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)
}

.mp_http_request <- function(url,
                             accept = "*/*",
                             timeout = 120,
                             cookie_file = NULL,
                             max_tries = getOption("militaRy.max_tries", 3L),
                             rate = getOption("militaRy.max_rate", 2)) {
  req <- httr2::request(url)
  req <- httr2::req_user_agent(req, .mp_user_agent())
  req <- httr2::req_headers(req, Accept = accept)
  req <- httr2::req_timeout(req, timeout)
  req <- httr2::req_throttle(req, rate = rate, realm = .mp_url_host(url))
  req <- httr2::req_retry(
    req,
    max_tries = max_tries,
    retry_on_failure = TRUE,
    is_transient = .mp_http_is_transient,
    backoff = function(attempt) min(30, 2^attempt)
  )
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  if (!is.null(cookie_file)) req <- httr2::req_cookie_preserve(req, cookie_file)
  req
}

# Perform a request and return status, headers and the raw body. HTTP error
# statuses are returned, not thrown; network failures are thrown.
.mp_http_fetch <- function(url, accept = "*/*", timeout = 120, cookie_file = NULL) {
  req <- .mp_http_request(url, accept = accept, timeout = timeout, cookie_file = cookie_file)
  resp <- httr2::req_perform(req)
  list(
    http_status = httr2::resp_status(resp),
    content_type = httr2::resp_header(resp, "content-type") %||% NA_character_,
    final_url = tryCatch(httr2::resp_url(resp), error = function(e) url),
    body = if (httr2::resp_has_body(resp)) httr2::resp_body_raw(resp) else raw()
  )
}

.mp_http_get_text <- function(url, accept = "*/*", timeout = 120) {
  res <- .mp_http_fetch(url, accept = accept, timeout = timeout)
  if (res$http_status < 200L || res$http_status >= 300L) {
    stop("HTTP ", res$http_status, " from ", url, call. = FALSE)
  }
  txt <- rawToChar(res$body)
  Encoding(txt) <- "UTF-8"
  txt
}

.mp_http_get_json <- function(url, accept = "application/json", timeout = 120) {
  jsonlite::fromJSON(
    .mp_http_get_text(url, accept = accept, timeout = timeout),
    simplifyVector = FALSE
  )
}

# Stream a response body to `path`. Returns a list with `ok`, `http_status`,
# `content_type`, `final_url` and `error`; never throws. On failure the
# partial file is removed.
.mp_http_download <- function(url, path, accept = "*/*", timeout = 120) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(path)) unlink(path)
  req <- .mp_http_request(url, accept = accept, timeout = timeout)
  resp <- tryCatch(httr2::req_perform(req, path = path), error = function(e) e)
  if (inherits(resp, "error")) {
    if (file.exists(path)) unlink(path)
    msg <- conditionMessage(resp)
    parent <- resp$parent
    if (!is.null(parent)) msg <- paste(msg, conditionMessage(parent))
    return(list(ok = FALSE, http_status = NA_integer_, content_type = NA_character_,
                final_url = url, error = msg))
  }
  status <- httr2::resp_status(resp)
  out <- list(
    ok = status >= 200L && status < 300L,
    http_status = status,
    content_type = httr2::resp_header(resp, "content-type") %||% NA_character_,
    final_url = tryCatch(httr2::resp_url(resp), error = function(e) url),
    error = NA_character_
  )
  if (!out$ok) {
    if (file.exists(path)) unlink(path)
    out$error <- paste("HTTP", status)
  }
  out
}

# httr2 and jsonlite are loaded the first time a request is made, not when
# militaRy is attached. If the installation is broken -- typically an httr2
# that needs a newer rlang than the one installed -- every provider would fail
# with the same cryptic message, which looks like the providers are down. The
# public functions that go online call this first, so the user gets one error
# that names the real problem and how to fix it.
.mp_load_namespace <- function(pkg) loadNamespace(pkg)

.mp_check_web_packages <- function(pkgs = c("httr2", "jsonlite")) {
  for (pkg in pkgs) {
    err <- tryCatch({
      .mp_load_namespace(pkg)
      NULL
    }, error = function(e) e)
    if (is.null(err)) next
    msg <- conditionMessage(err)
    # The package at fault is often a dependency, e.g. "namespace 'rlang'
    # 1.2.0 is already loaded, but >= 1.3.0 is required". The quotes may be
    # straight or curly depending on the locale.
    hit <- regmatches(msg, regexec(
      "(namespace|package called) [^[:alnum:][:space:]]([[:alpha:]][[:alnum:].]*)[^[:alnum:].]",
      msg
    ))[[1L]]
    update <- unique(c(if (length(hit) == 3L) hit[3L], pkg))
    stop(
      "militaRy could not load the ", pkg, " package, which it needs for web requests:\n  ",
      msg, "\n",
      "This is a problem with the R packages installed on this computer, not with the providers. ",
      "To fix it, restart R, run install.packages(", paste(deparse(update), collapse = ""), ") ",
      "before loading any other package, then restart R again and try once more.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}
