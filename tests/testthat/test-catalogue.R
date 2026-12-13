fake_records <- function(n = 3) {
  data.frame(
    military_id = paste0("mil_fhs_diva_diva2_", seq_len(n)),
    provider_id = "fhs_diva",
    title = paste("Thesis", seq_len(n)),
    creator = "Author, A",
    year = "2020",
    language = "swe",
    thesis_level = "Självständigt arbete på avancerad nivå (masterexamen)",
    url_fulltext = "https://fhs.diva-portal.org/smash/get/x.pdf",
    stringsAsFactors = FALSE
  )
}

fake_adapter <- function(records = fake_records(), fail = FALSE, incremental = FALSE, seen = NULL) {
  force(records)
  function(provider) {
    a <- .mp_new_adapter(provider, incremental = incremental,
                         harvest = function(max_records = Inf, verbose = FALSE, since = NULL) {
      if (!is.null(seen)) seen$since <- c(seen$since, if (is.null(since)) NA_character_ else as.character(since))
      if (fail) stop("provider offline")
      .mp_head_records(records, max_records)
    })
    a$normalise <- function(r) .mp_as_documents(r, provider = "fhs_diva")
    a
  }
}

test_that("provider names resolve from IDs, short codes and organisations", {
  expect_equal(.mp_resolve_providers("all"), .mp_adapter_ids())
  expect_equal(.mp_resolve_providers("FHS"), "fhs_diva")
  expect_equal(.mp_resolve_providers("swedish defence university"), "fhs_diva")
  expect_equal(.mp_resolve_providers(c("nduc_nva", "NDUC")), "nduc_nva")
  expect_error(.mp_resolve_providers("not_a_provider"), "Unknown provider: not_a_provider")
})

test_that("the catalogue lives in the user cache dir by default", {
  withr::local_options(militaRy.catalogue_dir = NULL)
  withr::local_envvar(MILITARY_CATALOGUE_DIR = NA)
  expect_equal(.mp_catalogue_dir(), file.path(tools::R_user_dir("militaRy", "cache"), "catalogue"))
})

test_that("update_catalogue stores documents, records and metadata", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  local_mocked_bindings(.mp_adapter = fake_adapter())
  res <- update_catalogue("FHS", verbose = FALSE)
  expect_equal(res$status, "updated")
  expect_equal(res$n_documents, 3L)

  entry <- .mp_read_catalogue_entry("fhs_diva", records = TRUE)
  expect_identical(names(entry$documents), .mp_document_columns)
  expect_equal(nrow(entry$records), 3L)
  expect_true(entry$meta$complete)
  expect_equal(entry$meta$schema_version, .mp_schema_version)
  expect_match(entry$meta$fetched_at, "^\\d{4}-\\d{2}-\\d{2}T")
})

test_that("a limited harvest is marked incomplete", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  local_mocked_bindings(.mp_adapter = fake_adapter())
  update_catalogue("fhs_diva", max_records = 2, verbose = FALSE)
  info <- catalogue_info("fhs_diva")
  expect_false(info$complete)
  expect_equal(info$n_documents, 2L)
})

test_that("a failed harvest keeps the previous catalogue", {
  dir <- withr::local_tempdir()
  withr::local_options(militaRy.catalogue_dir = dir)
  local_mocked_bindings(.mp_adapter = fake_adapter())
  update_catalogue("fhs_diva", verbose = FALSE)
  local_mocked_bindings(.mp_adapter = fake_adapter(fail = TRUE))
  res <- update_catalogue("fhs_diva", verbose = FALSE)
  expect_equal(res$status, "failed")
  expect_match(res$message, "provider offline")
  expect_equal(catalogue_info("fhs_diva")$n_documents, 3L)
})

test_that("catalogue_info reports cached and uncached providers", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  local_mocked_bindings(.mp_adapter = fake_adapter())
  update_catalogue("fhs_diva", verbose = FALSE)
  info <- catalogue_info()
  expect_equal(nrow(info), length(.mp_adapter_ids()))
  expect_true(info$cached[info$provider == "fhs_diva"])
  expect_false(any(info$cached[info$provider != "fhs_diva"]))
  expect_s3_class(info$fetched_at, "POSIXct")
  expect_true(info$age_days[info$provider == "fhs_diva"] < 1)
  expect_equal(info$organisation[info$provider == "fhs_diva"], "Swedish Defence University")
})

test_that("an older schema version is flagged", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  local_mocked_bindings(.mp_adapter = fake_adapter())
  update_catalogue("fhs_diva", verbose = FALSE)
  mpath <- .mp_catalogue_meta_path(.mp_catalogue_path("fhs_diva"))
  meta <- readRDS(mpath)
  meta$schema_version <- "0.1"
  saveRDS(meta, mpath)
  expect_true(catalogue_info("fhs_diva")$outdated_schema)
})

test_that("clear_catalogue removes only the chosen providers", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  local_mocked_bindings(.mp_adapter = fake_adapter())
  update_catalogue("fhs_diva", verbose = FALSE)
  expect_equal(clear_catalogue("nduc_nva"), character())
  expect_true(catalogue_info("fhs_diva")$cached)
  expect_equal(clear_catalogue("fhs_diva"), "fhs_diva")
  expect_false(catalogue_info("fhs_diva")$cached)
})

test_that("reading the catalogue combines providers and carries its provenance", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  local_mocked_bindings(.mp_adapter = fake_adapter())
  update_catalogue("fhs_diva", verbose = FALSE)
  docs <- .mp_read_catalogue("all")
  expect_equal(nrow(docs), 3L)
  expect_s3_class(attr(docs, "catalogue"), "data.frame")
  empty <- .mp_read_catalogue("nduc_nva")
  expect_equal(nrow(empty), 0L)
  expect_false(attr(empty, "catalogue")$cached)
})

test_that("OAI URLs carry a from date only for selective harvests", {
  expect_false(grepl("from=", .mp_fhs_diva_oai_url()))
  expect_match(.mp_fhs_diva_oai_url(from = as.Date("2026-11-01")), "&from=2026-11-01$")
  expect_match(.mp_fndu_doria_oai_url("col_1", from = "2026-01-31"), "&set=col_1&from=2026-01-31$")
  expect_false(grepl("from=", .mp_fhs_diva_oai_url(resumption_token = "abc", from = "2026-11-01")))
})

test_that("only OAI adapters are incremental", {
  flags <- vapply(.mp_adapter_ids(), function(id) isTRUE(.mp_adapter(id)$incremental), logical(1))
  expect_equal(names(flags)[flags], c("fhs_diva", "fndu_doria"))
})

test_that("an incremental update merges changed and new records", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  seen <- new.env()
  local_mocked_bindings(.mp_adapter = fake_adapter(incremental = TRUE, seen = seen))
  update_catalogue("fhs_diva", verbose = FALSE)
  first <- .mp_read_catalogue_entry("fhs_diva")$meta

  changed <- fake_records(4)[c(2, 4), ]
  changed$title <- c("Thesis 2 (revised)", "Thesis 4")
  local_mocked_bindings(.mp_adapter = fake_adapter(changed, incremental = TRUE, seen = seen))
  res <- update_catalogue("fhs_diva", verbose = FALSE)

  expect_equal(res$mode, "incremental")
  expect_equal(res$n_changed, 2L)
  expect_equal(res$n_documents, 4L)
  expect_true(is.na(seen$since[1]))
  expect_equal(seen$since[2], as.character(as.Date(substr(first$fetched_at, 1, 10)) - 1))

  entry <- .mp_read_catalogue_entry("fhs_diva", records = TRUE)
  docs <- entry$documents
  expect_equal(sort(docs$doc_id), paste0("mil_fhs_diva_diva2_", 1:4))
  expect_equal(docs$title[docs$doc_id == "mil_fhs_diva_diva2_2"], "Thesis 2 (revised)")
  expect_equal(nrow(entry$records), 4L)
  expect_equal(entry$meta$last_full_at, first$fetched_at)
  expect_equal(catalogue_info("fhs_diva")$last_update, "incremental")
})

test_that("full = TRUE and non-incremental providers always re-harvest everything", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  seen <- new.env()
  local_mocked_bindings(.mp_adapter = fake_adapter(incremental = TRUE, seen = seen))
  update_catalogue("fhs_diva", verbose = FALSE)
  res <- update_catalogue("fhs_diva", full = TRUE, verbose = FALSE)
  expect_equal(res$mode, "full")
  expect_true(all(is.na(seen$since)))

  local_mocked_bindings(.mp_adapter = fake_adapter(incremental = FALSE, seen = seen))
  expect_equal(update_catalogue("fhs_diva", verbose = FALSE)$mode, "full")
})

test_that("an incomplete cache is not updated incrementally", {
  withr::local_options(militaRy.catalogue_dir = withr::local_tempdir())
  local_mocked_bindings(.mp_adapter = fake_adapter(incremental = TRUE))
  update_catalogue("fhs_diva", max_records = 2, verbose = FALSE)
  expect_equal(update_catalogue("fhs_diva", verbose = FALSE)$mode, "full")
})

test_that("documents and records are stored in separate files", {
  dir <- withr::local_tempdir()
  withr::local_options(militaRy.catalogue_dir = dir)
  local_mocked_bindings(.mp_adapter = fake_adapter())
  update_catalogue("fhs_diva", verbose = FALSE)
  expect_setequal(list.files(dir), c("fhs_diva.rds", "fhs_diva.records.rds", "fhs_diva.meta.rds"))
  expect_null(.mp_read_catalogue_entry("fhs_diva")$records)
  expect_equal(nrow(.mp_read_catalogue_entry("fhs_diva", records = TRUE)$records), 3L)
  clear_catalogue("fhs_diva")
  expect_length(list.files(dir), 0L)
})

test_that("catalogue_info reads catalogues written before the meta file existed", {
  dir <- withr::local_tempdir()
  withr::local_options(militaRy.catalogue_dir = dir)
  local_mocked_bindings(.mp_adapter = fake_adapter())
  update_catalogue("fhs_diva", verbose = FALSE)
  unlink(.mp_catalogue_meta_path(.mp_catalogue_path("fhs_diva")))
  info <- catalogue_info("fhs_diva")
  expect_true(info$cached)
  expect_equal(info$n_documents, 3L)
})
