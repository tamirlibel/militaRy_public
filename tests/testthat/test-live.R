# Live smoke tests against the real provider services.
#
# These never run on CRAN and are off by default so that routine test runs do
# not put load on the organisations' servers. Run them before a release with:
#   Sys.setenv(MILITARY_LIVE_TESTS = "true"); devtools::test(filter = "live")
# They check that each provider still answers in the shape the adapters
# expect; the recorded-response tests cover the parsing in detail.

skip_unless_live <- function() {
  skip_on_cran()
  skip_if_not(identical(tolower(Sys.getenv("MILITARY_LIVE_TESTS")), "true"),
              "Set MILITARY_LIVE_TESTS=true to run live provider tests.")
  skip_if_offline()
}

for (provider in .mp_adapter_ids()) {
  local({
    p <- provider
    test_that(paste("live:", p, "harvests and normalises a small sample"), {
      skip_unless_live()
      a <- .mp_adapter(p)
      recs <- a$harvest(max_records = 2)
      expect_gte(nrow(recs), 1L)
      docs <- a$normalise(recs)
      expect_silent(.mp_validate_documents(docs))
      expect_false(anyNA(docs$title))
    })
  })
}

test_that("live: the catalogue, search and download workflow runs end to end", {
  skip_unless_live()
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  res <- update_catalogue("NDUC", max_records = 20, verbose = FALSE)
  expect_equal(res$status, "updated")
  hits <- suppressMessages(search_documents(providers = "NDUC", has_file = TRUE))
  skip_if(nrow(hits) == 0L, "No NDUC documents with files in this sample.")
  got <- download_documents(hits[1, ], dir = withr::local_tempdir(), sleep = 0, verbose = FALSE)
  expect_equal(got$status, "downloaded")
  expect_true(file.exists(got$files))
})
