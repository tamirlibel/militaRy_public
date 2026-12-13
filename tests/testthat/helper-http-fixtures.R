# Replay recorded HTTP responses.
#
# Every request in the package goes through .mp_http_fetch() or
# .mp_http_download() (R/http.R). These helpers replace both with versions
# that answer from tests/testthat/fixtures/http/<name>/, so adapter code runs
# end to end without network access. Fixtures were recorded from the live
# services with a 3-record harvest and one download, then trimmed (OAI pages
# cut to 3 records, downloaded files replaced by a tiny PDF stub).

fixture_index <- function(name) {
  dir <- test_path("fixtures", "http", name)
  index <- utils::read.csv(file.path(dir, "index.txt"), stringsAsFactors = FALSE)
  index$path <- file.path(dir, index$file)
  index
}

read_fixture_body <- function(path) {
  if (grepl("[.]gz$", path)) {
    con <- gzfile(path, "rb")
    on.exit(close(con))
    out <- raw()
    repeat {
      chunk <- readBin(con, "raw", 1e6)
      if (!length(chunk)) break
      out <- c(out, chunk)
    }
    return(out)
  }
  readBin(path, "raw", file.size(path))
}

local_http_fixtures <- function(name, env = parent.frame()) {
  index <- fixture_index(name)
  lookup <- function(url) {
    i <- match(url, index$url)
    if (is.na(i)) stop("No recorded response for ", url, call. = FALSE)
    index[i, , drop = FALSE]
  }
  local_mocked_bindings(
    .mp_http_fetch = function(url, accept = "*/*", timeout = 120, cookie_file = NULL) {
      r <- lookup(url)
      list(http_status = r$status, content_type = r$content_type, final_url = url,
           body = read_fixture_body(r$path))
    },
    .mp_http_download = function(url, path, accept = "*/*", timeout = 120) {
      r <- lookup(url)
      ok <- r$status >= 200 && r$status < 300
      if (ok) {
        dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
        writeBin(read_fixture_body(r$path), path)
      }
      list(ok = ok, http_status = r$status, content_type = r$content_type, final_url = url,
           error = if (ok) NA_character_ else paste("HTTP", r$status))
    },
    .env = env
  )
  invisible(index)
}
