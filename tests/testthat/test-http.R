test_that("user agent identifies the package honestly", {
  ua <- .mp_user_agent()
  expect_match(ua, "^militaRy/")
  expect_match(ua, "github.com/tamirlibel/militaRy_public", fixed = TRUE)
  expect_false(grepl("Mozilla|Chrome|Safari", ua))
})

test_that("user agent can carry a contact address", {
  withr::local_options(militaRy.contact = "someone@example.org")
  expect_match(.mp_user_agent(), "mailto:someone@example.org", fixed = TRUE)
})

test_that("request builder sets the package user agent and accept header", {
  req <- .mp_http_request("https://example.org/a.pdf", accept = "application/pdf")
  expect_equal(req$options$useragent, .mp_user_agent())
  expect_equal(req$headers$Accept, "application/pdf")
})

test_that("hosts are parsed for per-host throttling", {
  expect_equal(.mp_url_host("https://WWW.Doria.fi/oai/request?verb=X"), "www.doria.fi")
  expect_equal(.mp_url_host("http://api.nva.unit.no:443/search"), "api.nva.unit.no")
})

test_that("only rate limits and server errors are retried", {
  expect_true(.mp_http_is_transient(httr2::response(status_code = 429)))
  expect_true(.mp_http_is_transient(httr2::response(status_code = 503)))
  expect_false(.mp_http_is_transient(httr2::response(status_code = 404)))
  expect_false(.mp_http_is_transient(httr2::response(status_code = 403)))
})

test_that("fetch returns HTTP errors instead of throwing", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 404, headers = list(`content-type` = "text/html"), body = charToRaw("nope"))
  })
  res <- .mp_http_fetch("https://example.org/missing")
  expect_equal(res$http_status, 404L)
  expect_equal(rawToChar(res$body), "nope")
})

test_that("get_text and get_json stop on HTTP errors and parse success", {
  httr2::local_mocked_responses(function(req) {
    if (grepl("bad", req$url)) {
      return(httr2::response(status_code = 500))
    }
    httr2::response(
      status_code = 200,
      headers = list(`content-type` = "application/json"),
      body = charToRaw('{"hits": [1, 2]}')
    )
  })
  withr::local_options(militaRy.max_tries = 1L)
  expect_error(.mp_http_get_text("https://example.org/bad"), "HTTP 500")
  expect_equal(length(.mp_http_get_json("https://example.org/good")$hits), 2L)
})

test_that("a broken web-package installation gives one error that names the fix", {
  local_mocked_bindings(.mp_load_namespace = function(pkg) {
    if (identical(pkg, "httr2")) {
      stop("namespace 'rlang' 1.2.0 is already loaded, but >= 1.3.0 is required", call. = FALSE)
    }
    invisible(NULL)
  })
  expect_error(.mp_check_web_packages(), "could not load the httr2 package")
  expect_error(.mp_check_web_packages(), "1.2.0 is already loaded", fixed = TRUE)
  expect_error(.mp_check_web_packages(), 'install.packages(c("rlang", "httr2"))', fixed = TRUE)
})

test_that("the fix names only the failing package when no dependency is named", {
  local_mocked_bindings(.mp_load_namespace = function(pkg) {
    stop("package or namespace load failed for 'httr2'", call. = FALSE)
  })
  expect_error(.mp_check_web_packages(), 'install.packages("httr2")', fixed = TRUE)
  local_mocked_bindings(.mp_load_namespace = function(pkg) {
    stop("there is no package called 'curl'", call. = FALSE)
  })
  expect_error(.mp_check_web_packages(), 'install.packages(c("curl", "httr2"))', fixed = TRUE)
})

test_that("a working installation passes the check", {
  expect_true(.mp_check_web_packages())
})

test_that("functions that go online check the packages before doing anything", {
  local_mocked_bindings(
    .mp_load_namespace = function(pkg) stop("there is no package called 'curl'", call. = FALSE),
    .mp_update_catalogue_one = function(...) stop("a provider was contacted"),
    .mp_lookup_documents = function(...) stop("the catalogue was read")
  )
  dir <- withr::local_tempdir()
  expect_error(update_catalogue("NDUC", verbose = FALSE), "could not load the httr2 package")
  expect_error(download_documents("doc-1", dir = dir), "could not load the httr2 package")
  expect_error(bulk_download("doc-1", dir = dir), "could not load the httr2 package")
  expect_false(file.exists(file.path(dir, "militaRy_manifest.csv")))
})

test_that("default directories never use the working directory", {
  withr::local_envvar(MILITARY_EXPORT_DIR = NA, MILITARY_PDF_CACHE_DIR = NA)
  wd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  for (path in c(.mp_default_export_dir(), .mp_default_cache_dir())) {
    expect_false(startsWith(normalizePath(path, winslash = "/", mustWork = FALSE), wd))
    expect_match(path, "militaRy", fixed = TRUE)
  }
})
